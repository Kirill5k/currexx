package currexx.backtest.services

import cats.effect.{Async, Temporal}
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.backtest.{DataWindow, MarketMarks, OrderStats, RiskSettings, TestSettings, TestStrategy}
import currexx.core.signal.{SignalDetector, WindowSeries}
import currexx.domain.market.{CurrencyPair, MarketTimeSeriesData}
import fs2.{Pull, Stream}

/** Executes one already prepared pair series without resetting at physical CSV boundaries. */
object PeriodSimulation:

  /** Printed in every report. Raise it whenever a change to signal detection, market state, order execution or accounting makes the same
    * strategy produce different results on the same data, so figures from either side of the change are not compared by mistake.
    *
    * Reports without a version are version 1. Version 2 reports the volatility regime and the momentum zone on every candle, where version
    * 1 reported them only when they changed inside the candle window. Version 3 adds trend-level reporting, requires a known prior reading
    * before trend/momentum change conditions fire, skips volume indicators on zero-volume windows, blocks unreadable event conditions,
    * returns NaN for Kijun-Sen warm-up bars, computes partial SMA averages during warm-up, and uses execution fill prices consistently in
    * trade accounting.
    */
  val simulationVersion: Int = 3

  /** Runs one strategy on one pair, starting from a fresh account and reading one window at a time. */
  def runStrategy[F[_]: Async](
      strategy: TestStrategy,
      currencyPair: CurrencyPair,
      windows: Stream[F, MarketTimeSeriesData],
      riskSettings: RiskSettings = RiskSettings()
  ): F[OrderStats] =
    TestServices
      .make[F](TestSettings.make(currencyPair, strategy.rules, List(strategy.indicator)))
      .flatMap(runStream(_, windows, SignalDetector.pure, riskSettings))

  def run[F[_]: Temporal](
      services: TestServices[F],
      data: List[MarketTimeSeriesData],
      signalDetector: SignalDetector = SignalDetector.pure,
      riskSettings: RiskSettings = RiskSettings()
  ): F[OrderStats] =
    data match
      case first :: (rest @ _ :: _) =>
        Temporal[F].tailRecM[(MarketTimeSeriesData, List[MarketTimeSeriesData]), OrderStats]((first, rest)) {
          case (previous, current :: rest) =>
            services.processBar(previous, ExecutionInput.from(previous, current), signalDetector).map(_ => Left((current, rest)))
          case (_, Nil) => services.getOrderStats(riskSettings).map(Right(_))
        }
      case _ => Temporal[F].raiseError(new IllegalArgumentException("Insufficient market-data windows for priming and execution"))

  final class Prepared private[PeriodSimulation] (
      val currencyPair: CurrencyPair,
      private[services] val steps: List[(MarketTimeSeriesData, ExecutionInput)],
      // What the account is valued with and over which period: the same for every strategy that runs on this data
      private[services] val marks: MarketMarks,
      private[services] val window: DataWindow,
      // The windows that signals are detected on, in the order of the steps
      private[backtest] val series: WindowSeries
  )

  private[backtest] def prepare(data: List[MarketTimeSeriesData]): Either[IllegalArgumentException, Prepared] =
    data match
      case first :: (rest @ _ :: _) =>
        val steps = data.lazyZip(rest).map((signal, current) => signal -> ExecutionInput.from(signal, current))
        for
          marks  <- MarketMarks.from(steps.map(_._2.mark))
          series <- WindowSeries.from(data.init).toRight(new IllegalArgumentException("Market-data windows are not consecutive"))
        yield new Prepared(first.currencyPair, steps, marks, steps.map(_._2.window).reduce(_.union(_)), series)
      case _ => Left(new IllegalArgumentException("Insufficient market-data windows for priming and execution"))

  private[backtest] def runPrepared[F[_]: Temporal](
      services: TestServices[F],
      period: Prepared,
      signalDetector: Int => SignalDetector
  ): F[OrderStats] =
    Temporal[F].tailRecM((period.steps, 0)) {
      case ((signal, current) :: rest, window) =>
        services.processPreparedBar(signal, current, signalDetector(window)).map(_ => Left((rest, window + 1)))
      case (Nil, _) => services.getOrderStats(period.marks, period.window).map(Right(_))
    }

  private[backtest] def runStream[F[_]: Temporal](
      services: TestServices[F],
      data: Stream[F, MarketTimeSeriesData],
      signalDetector: SignalDetector,
      riskSettings: RiskSettings
  ): F[OrderStats] =
    data.pull
      .unconsN(2, allowFewer = true)
      .flatMap {
        case Some((initial, remaining)) if initial.size == 2 => Pull.output(initial) >> remaining.pull.echo
        case _ => Pull.raiseError[F](new IllegalArgumentException("Insufficient market-data windows for priming and execution"))
      }
      .stream
      .through(services.processMarketData(signalDetector))
      .compile
      .drain
      .flatMap(_ => services.getOrderStats(riskSettings))
