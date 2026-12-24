package currexx.backtest.services

import cats.data.NonEmptyList
import cats.effect.IO
import currexx.backtest.{DataWindow, MarketDataProvider, MarketMark, OrderStats, RiskSettings, TestSettings, TransactionCosts}
import currexx.backtest.types.given
import currexx.calculations.{MomentumOscillators, MovingAverages, Volatility}
import currexx.core.market.{MarketState, MomentumZone, Reading}
import currexx.core.signal.{Signal, SignalDetector}
import currexx.core.trade.{Rule, TradeAction, TradeOrderPlacement, TradeStrategy}
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange, TradeOrder}
import currexx.domain.signal.{Indicator, ValueRole, ValueSource, ValueTransformation, VolatilityRegime}
import currexx.domain.user.UserId
import fs2.{Chunk, Stream}
import kirill5k.common.cats.test.IOWordSpec

import java.time.{Instant, ZoneOffset}

class TestServicesSpec extends IOWordSpec {

  private val pair      = CurrencyPair.fromUnsafe("EURUSD")
  private val indicator = Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.SMA(1))
  private val strategy  = TradeStrategy(List(Rule(TradeAction.OpenLong, Rule.Condition.NoPosition)), Nil)
  private val settings  = TestSettings.make(pair, strategy, List(indicator))
  private val risk      = RiskSettings(transactionCosts = TransactionCosts(spreadPips = BigDecimal(0), slippagePipsPerSide = BigDecimal(0)))

  private val noSignals = new SignalDetector {
    override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] = Nil
  }

  // Rules on the tracked close, so that the close of each bar decides what is sent at the open of the next one
  private val longAbove  = Rule(TradeAction.OpenLong, Rule.Condition.ValueIs(ValueRole.Price, Rule.Operator.GreaterThan, 1.05))
  private val shortBelow = Rule(TradeAction.OpenShort, Rule.Condition.ValueIs(ValueRole.Price, Rule.Operator.LessThan, 0.95))
  private val closeBelow = Rule(TradeAction.ClosePosition, Rule.Condition.ValueIs(ValueRole.Price, Rule.Operator.LessThan, 0.95))

  private def settingsWith(openRules: List[Rule], closeRules: List[Rule] = Nil): TestSettings =
    TestSettings.make(pair, TradeStrategy(openRules, closeRules), List(indicator))

  // The market closes when the Friday bar ends at 22:00 and reopens with the Sunday bar
  private val fridayEnd                                                       = "2026-01-02T22:00:00Z"
  private def friday(open: Double = 1.0, close: Double): MarketTimeSeriesData = bar("2026-01-02T21:00:00Z", open, close, Interval.H1)
  private def sunday(open: Double, close: Double): MarketTimeSeriesData       = bar("2026-01-04T22:00:00Z", open, close, Interval.H1)

  private def describe(orders: List[TradeOrderPlacement]): List[(String, BigDecimal, Instant)] =
    orders.map { placement =>
      val side = placement.order match
        case enter: TradeOrder.Enter => enter.position.toString
        case _: TradeOrder.Exit      => "Exit"
      val price = placement.executions.headOption.map(_.price).orElse(placement.order.referencePrice).get
      (side, price, placement.time)
    }

  private def bar(time: String, open: Double = 1.0, close: Double = 1.0, interval: Interval = Interval.M1): MarketTimeSeriesData =
    MarketTimeSeriesData(
      pair,
      interval,
      NonEmptyList.one(PriceRange(open, open.max(close), open.min(close), close, 100, Instant.parse(time))),
      "test"
    )

  private def closeTime(data: MarketTimeSeriesData): Instant = data.latestTime.plusSeconds(data.interval.toDuration.toSeconds).minusNanos(1)

  // The same bar with everything that is not yet known when it opens replaced
  private def duringBar(data: MarketTimeSeriesData, high: Double, low: Double, close: Double, volume: Double): MarketTimeSeriesData =
    data.copy(prices = NonEmptyList(data.prices.head.copy(high = high, low = low, close = close, volume = volume), data.prices.tail))

  private def run(services: TestServices[IO], data: List[MarketTimeSeriesData], detector: SignalDetector): IO[Unit] =
    Stream.emits(data).covary[IO].through(services.processMarketData(detector)).compile.drain

  private def simulate(settings: TestSettings, data: List[MarketTimeSeriesData]): IO[(List[TradeOrderPlacement], OrderStats)] =
    for
      services <- TestServices.make[IO](settings)
      _        <- run(services, data, SignalDetector.pure)
      orders   <- services.getAllOrders
      stats    <- services.getOrderStats(risk)
    yield (orders, stats)

  "TestServices equity accounting" should {

    "preserve output cardinality for empty and priming-only input without recording accounting data" in {
      val prime  = bar("2026-01-01T00:00:00Z")
      val result = for
        services      <- TestServices.make[IO](settings)
        emptyOutput   <- Stream.empty.covary[IO].through(services.processMarketData(noSignals)).compile.toList
        primingOutput <- Stream.emit(prime).covary[IO].through(services.processMarketData(SignalDetector.pure)).compile.toList
        stats         <- services.getOrderStats(risk)
      yield (emptyOutput, primingOutput, stats)

      result.asserting { case (emptyOutput, primingOutput, stats) =>
        emptyOutput mustBe Nil
        primingOutput mustBe List(())
        stats.dataWindow mustBe None
        stats.equityCurve mustBe empty
        stats.total mustBe 0
        stats.profitByMonth mustBe empty
      }
    }

    "account only for execution bars consumed before a downstream take stops the stream" in {
      val prime  = bar("2026-01-31T23:58:00Z")
      val first  = bar("2026-01-31T23:59:00Z", close = 0.8)
      val future = bar("2026-02-01T00:00:00Z", close = 1.2)

      val result = for
        services <- TestServices.make[IO](settings)
        outputs  <- Stream
          .emits(List(prime, first, future))
          .covary[IO]
          .through(services.processMarketData(noSignals))
          .take(2)
          .compile
          .toList
        stats <- services.getOrderStats(risk)
      yield (outputs, stats)

      result.asserting { case (outputs, stats) =>
        outputs mustBe List((), ())
        stats.dataWindow mustBe Some(DataWindow(first.latestTime, closeTime(first)))
        stats.profitByMonth mustBe Map("2026-01" -> BigDecimal(0))
        stats.equityCurve.map(_.time) must contain(closeTime(first))
        stats.equityCurve.exists(_.time.isAfter(closeTime(first))) mustBe false
        stats.total mustBe 0
      }
    }

    "value open positions at real closes even when subsequent bars emit no signals" in {
      val prime    = bar("2026-01-15T10:00:00Z", interval = Interval.H1)
      val losing   = bar("2026-01-15T11:00:00Z", close = 0.9, interval = Interval.H1)
      val recovery = bar("2026-01-15T12:00:00Z", close = 1.1, interval = Interval.H1)
      val detector = new SignalDetector {
        override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] =
          if (data.latestTime == prime.latestTime) SignalDetector.pure.detect(uid, data)(indicator) else Nil
      }

      val result = for
        services <- TestServices.make[IO](settings)
        _        <- run(services, List(prime, losing, recovery), detector)
        orders   <- services.getAllOrders
        stats    <- services.getOrderStats(risk)
        reread   <- services.getAllOrders
      yield (orders, stats, reread)

      result.asserting { case (orders, stats, reread) =>
        orders must have size 1
        orders.head.order.referencePrice mustBe Some(BigDecimal(1))
        // Accounting removes the fetch delay while the externally visible order history keeps its simulator timestamps.
        orders.head.time mustBe losing.latestTime.plusSeconds(100)
        reread mustBe orders
        stats.completedTrades.head.openedAt mustBe losing.latestTime
        stats.completedTrades.head.closedAt mustBe closeTime(recovery)
        stats.completedTrades.head.exitPrice mustBe BigDecimal("1.1")
        stats.equityCurve.find(_.time == closeTime(losing)).map(_.equity) mustBe Some(BigDecimal(9000))
        stats.equityCurve.find(_.time == closeTime(recovery)).map(_.equity) mustBe Some(BigDecimal(11000))
        stats.maxDrawdown mustBe BigDecimal(1000)
        stats.totalProfit mustBe BigDecimal(1000)
        stats.forcedClosureCount mustBe 1
        stats.dataWindow mustBe Some(DataWindow(losing.latestTime, closeTime(recovery)))
      }
    }

    "record every execution bar in an idle run and exclude the priming candle" in {
      val prime  = bar("2026-01-31T23:59:00Z")
      val first  = bar("2026-02-01T00:00:00Z", close = 0.8)
      val second = bar("2026-02-01T00:01:00Z", close = 1.2)

      val result = for
        services <- TestServices.make[IO](settings)
        _        <- run(services, List(prime, first, second), noSignals)
        stats    <- services.getOrderStats(risk)
      yield stats

      result.asserting { stats =>
        stats.total mustBe 0
        stats.dataWindow mustBe Some(DataWindow(first.latestTime, closeTime(second)))
        stats.profitByMonth mustBe Map("2026-02" -> BigDecimal(0))
        (stats.equityCurve.map(_.time) must contain).allOf(closeTime(first), closeTime(second))
        stats.equityCurve.map(_.equity).distinct mustBe List(BigDecimal(10000))
        stats.equityCurve.exists(_.time.isBefore(first.latestTime)) mustBe false
      }
    }

    "keep the last candle's profit in its month despite the simulator fetch delay" in {
      val prime = bar("2026-01-31T22:00:00Z", interval = Interval.H1)
      val last  = bar("2026-01-31T23:00:00Z", close = 1.1, interval = Interval.H1)

      val result = for
        services <- TestServices.make[IO](settings)
        _        <- run(services, List(prime, last), SignalDetector.pure)
        orders   <- services.getAllOrders
        stats    <- services.getOrderStats(risk)
      yield (orders, stats)

      result.asserting { case (orders, stats) =>
        orders.head.time mustBe Instant.parse("2026-01-31T23:01:40Z")
        stats.completedTrades.head.openedAt mustBe last.latestTime
        stats.completedTrades.head.closedAt mustBe Instant.parse("2026-01-31T23:59:59.999999999Z")
        stats.profitByMonth mustBe Map("2026-01" -> BigDecimal(1000))
        stats.invalidOrderCount mustBe 0
        stats.dataWindow mustBe Some(DataWindow(last.latestTime, closeTime(last)))
      }
    }

    "clear prior marks and orders when a services instance is reused" in {
      val priorPrime = bar("2026-01-01T00:00:00Z", interval = Interval.H1)
      val priorBar   = bar("2026-01-01T01:00:00Z", close = 0.9, interval = Interval.H1)
      val nextPrime  = bar("2026-03-01T00:00:00Z")
      val nextBar    = bar("2026-03-01T00:01:00Z", close = 1.2)

      val result = for
        services   <- TestServices.make[IO](settings)
        _          <- run(services, List(priorPrime, priorBar), SignalDetector.pure)
        _          <- services.reset(settings)
        resetStats <- services.getOrderStats(risk)
        _          <- run(services, List(nextPrime, nextBar), noSignals)
        stats      <- services.getOrderStats(risk)
      yield (resetStats, stats)

      result.asserting { case (resetStats, stats) =>
        resetStats.dataWindow mustBe None
        resetStats.completedTrades mustBe empty
        resetStats.equityCurve mustBe empty
        stats.completedTrades mustBe empty
        stats.totalProfit mustBe BigDecimal(0)
        stats.maxDrawdown mustBe BigDecimal(0)
        stats.profitByMonth mustBe Map("2026-03" -> BigDecimal(0))
        stats.dataWindow mustBe Some(DataWindow(nextBar.latestTime, closeTime(nextBar)))
        stats.equityCurve.exists(_.time.isBefore(nextBar.latestTime)) mustBe false
      }
    }

    "reproduce the same trade IDs when replaying an entry and a flip after reset" in {
      val flipping = settingsWith(List(longAbove, shortBelow))
      val data     = List(
        bar("2026-01-02T10:00:00Z", close = 1.1, interval = Interval.H1),
        bar("2026-01-02T11:00:00Z", close = 0.9, interval = Interval.H1),
        bar("2026-01-02T12:00:00Z", interval = Interval.H1)
      )

      def replay(services: TestServices[IO]): IO[List[String]] =
        run(services, data, SignalDetector.pure) >> services.getAllOrders.map(_.flatMap(_.executions).flatMap(_.tradeIds))

      (for
        services <- TestServices.make[IO](flipping)
        original <- replay(services)
        _        <- services.reset(flipping)
        repeated <- replay(services)
      yield {
        original mustBe List("1", "1", "2")
        repeated mustBe original
      }).asserting(identity)
    }

    "raise conflicting closes for a repeated candle through the stats effect" in {
      val prime   = bar("2026-02-01T00:00:00Z")
      val first   = bar("2026-02-01T00:01:00Z", close = 0.8)
      val revised = bar("2026-02-01T00:01:00Z", close = 1.2)

      val result = for
        services <- TestServices.make[IO](settings)
        _        <- run(services, List(prime, first, revised), noSignals)
        effect   <- IO(services.getOrderStats(risk))
        outcome  <- effect.attempt
      yield outcome

      result.asserting {
        case Left(error: IllegalArgumentException) =>
          error.getMessage.toLowerCase must include("conflict")
        case other => fail(s"Expected conflicting market marks to fail accounting, got $other")
      }
    }
  }

  "TestServices across a market closure" should {

    "evaluate the last candle before the closure and fill its entry at the open of the first bar after it" in {
      val prime = bar("2026-01-02T20:00:00Z", interval = Interval.H1)
      val last  = friday(close = 1.1)
      val first = sunday(open = 1.2, close = 1.3)

      simulate(settingsWith(List(longAbove)), List(prime, last, first)).asserting { case (orders, stats) =>
        // The entry signalled by the Friday close of 1.1 is refused there and waits for the reopen
        describe(orders) mustBe List(("Buy", BigDecimal("1.2"), first.latestTime.plusSeconds(100)))
        stats.completedTrades.map(t => (t.openedAt, t.entryPrice, t.closedAt, t.exitPrice)) mustBe List(
          (first.latestTime, BigDecimal("1.2"), closeTime(first), BigDecimal("1.3"))
        )
        stats.totalProfit mustBe BigDecimal(1000)
        stats.invalidOrderCount mustBe 0
        stats.dataWindow mustBe Some(DataWindow(last.latestTime, closeTime(first)))
      }
    }

    "fill an exit signalled at the close of the last candle at the open of the first bar after the closure" in {
      val prime = bar("2026-01-02T19:00:00Z", close = 1.1, interval = Interval.H1)
      val entry = bar("2026-01-02T20:00:00Z", interval = Interval.H1)
      val last  = friday(close = 0.9)
      val first = sunday(open = 0.8, close = 0.7)

      simulate(settingsWith(List(longAbove), List(closeBelow)), List(prime, entry, last, first)).asserting { case (orders, stats) =>
        describe(orders) mustBe List(
          ("Buy", BigDecimal(1), entry.latestTime.plusSeconds(100)),
          ("Exit", BigDecimal("0.8"), first.latestTime.plusSeconds(100))
        )
        stats.completedTrades.map(t => (t.openedAt, t.entryPrice, t.closedAt, t.exitPrice, t.forcedClosure)) mustBe List(
          (entry.latestTime, BigDecimal(1), first.latestTime, BigDecimal("0.8"), false)
        )
        // The position is carried over the weekend at the Friday close and leaves at the Sunday open, not at either close
        stats.equityCurve.find(_.time == closeTime(last)).map(_.equity) mustBe Some(BigDecimal(9000))
        stats.equityCurve.last.equity mustBe BigDecimal(8000)
        stats.totalProfit mustBe BigDecimal(-2000)
        stats.invalidOrderCount mustBe 0
      }
    }

    "open the new side of a flip at the same open that confirms its close after the closure" in {
      val prime = bar("2026-01-02T19:00:00Z", close = 1.1, interval = Interval.H1)
      val entry = bar("2026-01-02T20:00:00Z", interval = Interval.H1)
      val last  = friday(close = 0.9)
      val first = sunday(open = 0.8, close = 0.7)

      simulate(settingsWith(List(longAbove, shortBelow)), List(prime, entry, last, first)).asserting { case (orders, stats) =>
        describe(orders) mustBe List(
          ("Buy", BigDecimal(1), entry.latestTime.plusSeconds(100)),
          ("Exit", BigDecimal("0.8"), first.latestTime.plusSeconds(100)),
          ("Sell", BigDecimal("0.8"), first.latestTime.plusSeconds(100).plusMillis(1))
        )
        stats.completedTrades.map(t => (t.position, t.entryPrice, t.exitPrice, t.forcedClosure)) mustBe List(
          (TradeOrder.Position.Buy, BigDecimal(1), BigDecimal("0.8"), false),
          (TradeOrder.Position.Sell, BigDecimal("0.8"), BigDecimal("0.7"), true)
        )
        stats.totalProfit mustBe BigDecimal(-1000)
        stats.invalidOrderCount mustBe 0
      }
    }

    "evaluate rules again once the order held over the closure is settled" in {
      val prime   = bar("2026-01-02T19:00:00Z", close = 1.1, interval = Interval.H1)
      val entry   = bar("2026-01-02T20:00:00Z", interval = Interval.H1)
      val last    = friday(close = 0.9)
      val first   = sunday(open = 0.8, close = 1.1)
      val reentry = bar("2026-01-04T23:00:00Z", open = 1.2, close = 1.3, interval = Interval.H1)

      simulate(settingsWith(List(longAbove), List(closeBelow)), List(prime, entry, last, first, reentry)).asserting {
        case (orders, stats) =>
          // Rules are not evaluated while an exit is pending, so the last entry shows that the exit no longer is
          describe(orders) mustBe List(
            ("Buy", BigDecimal(1), entry.latestTime.plusSeconds(100)),
            ("Exit", BigDecimal("0.8"), first.latestTime.plusSeconds(100)),
            ("Buy", BigDecimal("1.2"), reentry.latestTime.plusSeconds(100))
          )
          stats.totalProfit mustBe BigDecimal(-1000)
          stats.invalidOrderCount mustBe 0
      }
    }

    "send nothing at the reopen when the last candle before the closure signals no order" in {
      val prime = bar("2026-01-02T19:00:00Z", close = 1.1, interval = Interval.H1)
      val entry = bar("2026-01-02T20:00:00Z", interval = Interval.H1)
      val last  = friday(close = 1.0)
      val first = sunday(open = 0.8, close = 0.7)

      simulate(settingsWith(List(longAbove), List(closeBelow)), List(prime, entry, last, first)).asserting { case (orders, stats) =>
        describe(orders) mustBe List(("Buy", BigDecimal(1), entry.latestTime.plusSeconds(100)))
        stats.completedTrades.map(t => (t.closedAt, t.exitPrice, t.forcedClosure)) mustBe List((closeTime(first), BigDecimal("0.7"), true))
        stats.dataWindow mustBe Some(DataWindow(entry.latestTime, closeTime(first)))
      }
    }

    "fill at the open of the next bar, at that bar's time, when the market stays open" in {
      val prime = bar("2026-01-02T19:00:00Z", close = 1.1, interval = Interval.H1)
      val entry = bar("2026-01-02T20:00:00Z", interval = Interval.H1)
      val last  = friday(close = 0.9)
      val next  = bar(fridayEnd, open = 0.8, close = 0.7, interval = Interval.H1)

      simulate(settingsWith(List(longAbove), List(closeBelow)), List(prime, entry, last, next)).asserting { case (orders, stats) =>
        describe(orders) mustBe List(
          ("Buy", BigDecimal(1), entry.latestTime.plusSeconds(100)),
          ("Exit", BigDecimal("0.8"), next.latestTime.plusSeconds(100))
        )
        stats.totalProfit mustBe BigDecimal(-2000)
        stats.invalidOrderCount mustBe 0
      }
    }
  }

  "TestServices replaying a volatility regime" should {
    val fixture  = MarketDataProvider.Dataset("eur-usd-1h-walk-forward-full.csv")
    val regime   = Indicator.VolatilityRegimeDetection(5, ValueTransformation.SMA(10))
    val regimeId = regime.resolvedId.get
    // The price tracker changes on every bar, so the rules are evaluated on every bar whatever the regime does
    val indicators = List(regime, indicator)
    val longInCalm = TradeStrategy(
      List(Rule(TradeAction.OpenLong, Rule.Condition.Not(Rule.Condition.VolatilityIs(VolatilityRegime.High)))),
      Nil
    )

    // Every bar of the fixture has the same range. Even days are widened here so that the regime really changes.
    def withVolatileDays(data: MarketTimeSeriesData): MarketTimeSeriesData =
      data.copy(prices = data.prices.map { price =>
        val volatile = price.time.atOffset(ZoneOffset.UTC).getDayOfMonth % 2 == 0
        if volatile then price.copy(high = price.high + 0.001, low = price.low - 0.001) else price
      })

    // The regime of the window's latest candle, straight from the kernels: ATR(5) against the average of its latest 10 values
    def regimeOf(data: MarketTimeSeriesData): VolatilityRegime =
      val prices = data.prices.toList
      val atr    = Volatility.averageTrueRange(prices.map(_.close), prices.map(_.high), prices.map(_.low), 5).dropRight(4)
      if atr.head > MovingAverages.simple(atr, 10).head then VolatilityRegime.High else VolatilityRegime.Low

    // The windows read, the state stored after each of them went through the pipe, and the orders placed
    def replay(candles: Int): IO[(List[MarketTimeSeriesData], List[MarketState], List[TradeOrderPlacement])] =
      for
        windows  <- MarketDataProvider.read[IO](fixture, CandleCount.fromUnsafe(candles)).map(withVolatileDays).compile.toList
        services <- TestServices.make[IO](TestSettings.make(pair, longInCalm, indicators))
        states   <- Stream
          .emits(windows)
          .covary[IO]
          .through(services.processMarketData(SignalDetector.pure))
          .evalMap(_ => services.marketState)
          .compile
          .toList
        orders <- services.getAllOrders
      yield (windows, states, orders)

    "store after every bar the regime that the bar's own window gives, since the candle it last changed on" in
      replay(20).asserting { (windows, states, orders) =>
        // The first window only primes the simulator; each later one evaluates the window before it.
        val signalWindows = windows.init
        signalWindows must have size 200
        val expected = signalWindows
          .foldLeft(List.empty[Reading.Regime]) { (seen, window) =>
            val current = regimeOf(window)
            seen.headOption.filter(_.regime == current).getOrElse(Reading.Regime(current, window.latestTime)) :: seen
          }
          .reverse

        states.head.profile.volatility() mustBe None
        states.tail.map(_.profile.volatility()) mustBe expected.map(Some(_))
        states.tail.foreach(state => (state.invalidated must not).contain(regimeId))

        expected.map(_.confirmedAt).distinct.size must be >= 6
        expected.map(_.regime).toSet mustBe VolatilityRegime.values.toSet
        // The first window is read on a volatile day, where no change is seen: only the level makes the regime known.
        expected.head mustBe Reading.Regime(VolatilityRegime.High, signalWindows.head.latestTime)
        describe(orders).map(_._1) mustBe List("Buy")
      }

    "store no regime and leave its rules silent when the window is one candle short" in {
      regime.requiredCandles mustBe 15
      replay(14).asserting { (windows, states, orders) =>
        windows must have size 207
        states.foreach(_.profile.volatility() mustBe None)
        states.tail.foreach(_.invalidated mustBe Set(regimeId))
        states.last.profile.number(indicator.resolvedId.get) mustBe Some(BigDecimal(windows.init.last.prices.head.close))
        orders mustBe Nil
      }
    }
  }

  "TestServices replaying a momentum zone" should {
    val fixture = MarketDataProvider.Dataset("eur-usd-1h-walk-forward-full.csv")
    val rsi     = Indicator.ThresholdCrossing(ValueSource.Close, ValueTransformation.RSI(5), 70, 30)
    // Long on entering the oversold zone, out on entering the overbought one
    val swings = TradeStrategy(
      List(Rule(TradeAction.OpenLong, Rule.Condition.MomentumEntered(MomentumZone.Oversold))),
      List(Rule(TradeAction.ClosePosition, Rule.Condition.MomentumEntered(MomentumZone.Overbought)))
    )

    // The fixture only ever rises, which pins RSI at its top. A 30-hour wave is laid over it so that RSI visits every zone.
    def withSwings(data: MarketTimeSeriesData): MarketTimeSeriesData =
      data.copy(prices = data.prices.map { price =>
        val swing = 0.004 * math.sin(price.time.getEpochSecond / 3600.0 * 2 * math.Pi / 30)
        price.copy(open = price.open + swing, high = price.high + swing, low = price.low + swing, close = price.close + swing)
      })

    // The zone of the window's latest candle, straight from the kernel
    def zoneOf(data: MarketTimeSeriesData): MomentumZone =
      val value = MomentumOscillators.relativeStrengthIndex(data.prices.toList.map(_.close), 5).head
      if value >= 70 then MomentumZone.Overbought else if value <= 30 then MomentumZone.Oversold else MomentumZone.Neutral

    "store after every bar the zone that the bar's own window gives, since the candle it last changed on" in {
      val result = for
        windows  <- MarketDataProvider.read[IO](fixture, CandleCount.fromUnsafe(20)).map(withSwings).compile.toList
        services <- TestServices.make[IO](TestSettings.make(pair, swings, List(rsi)))
        states   <- Stream
          .emits(windows)
          .covary[IO]
          .through(services.processMarketData(SignalDetector.pure))
          .evalMap(_ => services.marketState)
          .compile
          .toList
        orders <- services.getAllOrders
      yield (windows, states, orders)

      result.asserting { (windows, states, orders) =>
        val signalWindows = windows.init
        val expected      = signalWindows
          .foldLeft(List.empty[Reading.Zone]) { (seen, window) =>
            val current = zoneOf(window)
            seen.headOption.filter(_.zone == current).getOrElse(Reading.Zone(current, window.latestTime)) :: seen
          }
          .reverse

        states.head.profile.momentum() mustBe None
        states.tail.map(_.profile.momentum()) mustBe expected.map(Some(_))
        expected.map(_.zone).toSet mustBe MomentumZone.values.toSet
        expected.map(_.confirmedAt).distinct.size must be >= 12

        // The zone the replay starts in is read from a level and is not an entry; every later visit to a zone is one.
        val visits = expected.distinctBy(_.confirmedAt).map(_.zone)
        val longs  = visits.tail.count(_ == MomentumZone.Oversold)
        longs must be >= 3
        describe(orders).map(_._1).count(_ == "Buy") mustBe longs
        describe(orders).map(_._1).take(2) mustBe List("Buy", "Exit")
      }
    }
  }

  "PeriodSimulation" should {
    "handle a closure in the data the same way in both list loops as in the stream" in {
      val data = List(
        bar("2026-01-02T19:00:00Z", close = 1.1, interval = Interval.H1),
        bar("2026-01-02T20:00:00Z", interval = Interval.H1),
        friday(close = 0.9),
        sunday(open = 0.8, close = 0.7),
        bar("2026-01-04T23:00:00Z", open = 0.7, close = 0.6, interval = Interval.H1)
      )
      val flipping = settingsWith(List(longAbove, shortBelow))
      val detector = SignalDetector.pure
      (for
        services <- TestServices.make[IO](flipping)
        expected <- PeriodSimulation.runStream(services, Stream.emits(data).covary[IO], detector, RiskSettings())
        _        <- services.reset(flipping)
        direct   <- PeriodSimulation.run(services, data, detector)
        _        <- services.reset(flipping)
        period   <- IO.fromEither(PeriodSimulation.prepare(data))
        prepared <- PeriodSimulation.runPrepared(services, period, _ => detector)
      yield (expected, direct, prepared)).asserting { case (expected, direct, prepared) =>
        expected.completedTrades.map(t => (t.position, t.openedAt, t.closedAt, t.forcedClosure)) mustBe List(
          (TradeOrder.Position.Buy, data(1).latestTime, data(3).latestTime, false),
          (TradeOrder.Position.Sell, data(3).latestTime, closeTime(data(4)), true)
        )
        direct mustBe expected
        prepared mustBe expected
      }
    }

    "produce the same trades and equity in both list loops as in the stream" in {
      val data = List(
        bar("2026-01-31T22:00:00Z", interval = Interval.H1),
        bar("2026-01-31T23:00:00Z", close = 0.9, interval = Interval.H1),
        bar("2026-02-01T00:00:00Z", open = 1.05, close = 1.1, interval = Interval.H1)
      )
      val detector = SignalDetector.pure
      (for
        services <- TestServices.make[IO](settings)
        expected <- PeriodSimulation.runStream(services, Stream.emits(data).covary[IO], detector, RiskSettings())
        _        <- services.reset(settings)
        direct   <- PeriodSimulation.run(services, data, detector)
        _        <- services.reset(settings)
        period   <- IO.fromEither(PeriodSimulation.prepare(data))
        prepared <- PeriodSimulation.runPrepared(services, period, _ => detector)
      yield (expected, direct, prepared)).asserting { case (expected, direct, prepared) =>
        expected.total mustBe 1
        direct mustBe expected
        prepared mustBe expected
      }
    }

    "go through years of candles in a pooled account without using up the stack" in {
      val start = Instant.parse("2000-01-01T00:00:00Z")
      val data  = (0 until 150000).toList.map(hour => bar(start.plusSeconds(hour * 3600L).toString, interval = Interval.H1))
      (for
        pool     <- TestServicesPool.make[IO](settings, poolSize = 1)
        direct   <- pool.use(settings)(PeriodSimulation.run(_, data))
        period   <- IO.fromEither(PeriodSimulation.prepare(data))
        prepared <- pool.use(settings)(PeriodSimulation.runPrepared(_, period, _ => SignalDetector.pure))
      yield (direct, prepared)).asserting { case (direct, prepared) =>
        direct.total mustBe 1
        prepared mustBe direct
      }
    }

    "fill and account the same whatever the bar an order fills in goes on to do" in {
      // The first close opens a long at the second bar's open, and the second close exits at the third bar's open
      val entering = bar("2026-01-15T10:00:00Z", close = 1.1, interval = Interval.H1)
      val exiting  = bar("2026-01-15T11:00:00Z", open = 1.1, close = 0.9, interval = Interval.H1)
      val last     = bar("2026-01-15T12:00:00Z", open = 0.9, close = 0.9, interval = Interval.H1)
      val strategy = settingsWith(List(longAbove), List(closeBelow))

      (for
        expected <- simulate(strategy, List(entering, exiting, last))
        actual   <- simulate(strategy, List(entering, exiting, duringBar(last, high = 1.5, low = 0.2, close = 1.3, volume = 7)))
      yield (expected, actual)).asserting { case ((orders, stats), (laterOrders, laterStats)) =>
        describe(orders) mustBe List(
          ("Buy", BigDecimal("1.1"), exiting.latestTime.plusSeconds(100)),
          ("Exit", BigDecimal("0.9"), last.latestTime.plusSeconds(100))
        )
        describe(laterOrders) mustBe describe(orders)
        laterStats mustBe stats
      }
    }

    "fill and account the same whatever range and volume the bars of an open position have" in {
      // The first close opens a long that is held to the end, so every later close is needed to value it
      val entering = bar("2026-01-15T10:00:00Z", close = 1.1, interval = Interval.H1)
      val held     = bar("2026-01-15T11:00:00Z", open = 1.1, close = 1.2, interval = Interval.H1)
      val last     = bar("2026-01-15T12:00:00Z", open = 1.2, close = 1.3, interval = Interval.H1)
      val strategy = settingsWith(List(longAbove))

      (for
        expected <- simulate(strategy, List(entering, held, last))
        actual   <- simulate(
          strategy,
          List(
            entering,
            duringBar(held, high = 1.9, low = 0.3, close = 1.2, volume = 7),
            duringBar(last, high = 1.8, low = 0.2, close = 1.3, volume = 9)
          )
        )
      yield (expected, actual)).asserting { case ((orders, stats), (laterOrders, laterStats)) =>
        describe(orders) mustBe List(("Buy", BigDecimal("1.1"), held.latestTime.plusSeconds(100)))
        stats.forcedClosureCount mustBe 1
        describe(laterOrders) mustBe describe(orders)
        laterStats mustBe stats
      }
    }

    "reject data with no execution window after priming" in {
      val prime = bar("2026-01-31T22:00:00Z", interval = Interval.H1)
      (for
        services    <- TestServices.make[IO](settings)
        empty       <- PeriodSimulation.run(services, Nil).attempt
        primingOnly <- PeriodSimulation.run(services, List(prime)).attempt
      yield List(empty, primingOnly)).asserting { outcomes =>
        outcomes.foreach {
          case Left(error: IllegalArgumentException) => error.getMessage must include("Insufficient market-data windows")
          case other                                 => fail(s"Expected insufficient data, got $other")
        }
        succeed
      }
    }

    "preserve priming and open positions across source chunks" in {
      val prime  = bar("2026-01-31T22:00:00Z", interval = Interval.H1)
      val first  = bar("2026-01-31T23:00:00Z", close = 0.9, interval = Interval.H1)
      val last   = bar("2026-02-01T00:00:00Z", close = 1.1, interval = Interval.H1)
      val source = Stream.chunk(Chunk.from(List(prime, first))).covary[IO] ++ Stream.chunk(Chunk.singleton(last)).covary[IO]

      val result = for
        services <- TestServices.make[IO](settings)
        stats    <- PeriodSimulation.runStream(services, source, SignalDetector.pure, risk)
      yield stats

      result.asserting { stats =>
        stats.total mustBe 1
        stats.forcedClosureCount mustBe 1
        stats.invalidOrderCount mustBe 0
        stats.completedTrades.head.openedAt mustBe first.latestTime
        stats.completedTrades.head.closedAt mustBe closeTime(last)
        stats.completedTrades.head.entryPrice mustBe BigDecimal(1)
        stats.completedTrades.head.exitPrice mustBe BigDecimal("1.1")
        stats.dataWindow mustBe Some(DataWindow(first.latestTime, closeTime(last)))
        stats.equityCurve.find(_.time == closeTime(first)).map(_.equity) mustBe Some(BigDecimal(9000))
        stats.equityCurve.last.equity mustBe BigDecimal(11000)
        stats.profitByMonth mustBe Map("2026-01" -> BigDecimal(-1000), "2026-02" -> BigDecimal(2000))
      }
    }

    "propagate a source failure after processing preceding input" in {
      val prime   = bar("2026-01-31T22:00:00Z", interval = Interval.H1)
      val first   = bar("2026-01-31T23:00:00Z", close = 0.9, interval = Interval.H1)
      val failure = new RuntimeException("source failed")
      val source  = Stream.chunk(Chunk.from(List(prime, first))).covary[IO] ++ Stream.raiseError[IO](failure)

      val result = for
        services <- TestServices.make[IO](settings)
        outcome  <- PeriodSimulation.runStream(services, source, SignalDetector.pure, risk).attempt
        orders   <- services.getAllOrders
      yield (outcome, orders)

      result.asserting { case (outcome, orders) =>
        outcome mustBe Left(failure)
        orders must have size 1
        orders.head.order.referencePrice mustBe Some(BigDecimal(1))
        orders.head.time mustBe first.latestTime.plusSeconds(100)
      }
    }
  }

  "ApplicationState execution accounting" should {

    "separate fill and close times from a fetch delay longer than the candle" in {
      val data   = bar("2026-01-31T23:59:00Z", close = 0.9)
      val result = for
        state     <- ApplicationState.make[IO](settings)
        _         <- state.prepareExecution(data)
        execution <- state.dataRef.get
        clock     <- state.clockRef.get
        marks     <- state.marketMarksRef.get
        window    <- state.dataWindowRef.get
      yield (execution, clock, marks, window, clock.map(state.accountingTime))

      result.asserting { case (execution, clock, marks, window, fillTime) =>
        execution.map(_.prices.head.close) mustBe Some(1.0)
        clock mustBe Some(Instant.parse("2026-02-01T00:00:40Z"))
        fillTime mustBe Some(data.latestTime)
        marks mustBe List(MarketMark(BigDecimal("0.9"), closeTime(data)))
        window mustBe Some(DataWindow(data.latestTime, closeTime(data)))
      }
    }

    "stage the signal bar with the market closed, without marking it again, until the next bar is staged" in {
      val last    = friday(close = 0.9)
      val first   = sunday(open = 0.8, close = 0.7)
      val closure = ClosureInput(last, Instant.parse("2026-01-02T22:01:40Z"))
      val result  = for
        state   <- ApplicationState.make[IO](settings)
        _       <- state.prepareExecution(last)
        _       <- state.prepareClosure(closure)
        staged  <- state.dataRef.get
        clock   <- state.clockRef.get
        marks   <- state.marketMarksRef.get
        window  <- state.dataWindowRef.get
        closed  <- state.marketOpenRef.get
        _       <- state.prepareExecution(first)
        reopen  <- state.marketOpenRef.get
        resumed <- state.marketMarksRef.get
      yield (staged, clock, marks, window, closed, reopen, resumed)

      result.asserting { case (staged, clock, marks, window, closed, reopen, resumed) =>
        // Orders sent while the market is closed are priced at the real close of the bar that signalled them
        staged mustBe Some(last)
        clock mustBe Some(closure.time)
        marks mustBe List(MarketMark(BigDecimal("0.9"), closeTime(last)))
        window mustBe Some(DataWindow(last.latestTime, closeTime(last)))
        closed mustBe false
        reopen mustBe true
        resumed mustBe List(MarketMark(BigDecimal("0.7"), closeTime(first)), MarketMark(BigDecimal("0.9"), closeTime(last)))
      }
    }

    "reopen the market on reset" in {
      val result = for
        state  <- ApplicationState.make[IO](settings)
        _      <- state.prepareClosure(ClosureInput(friday(close = 0.9), Instant.parse("2026-01-02T22:01:40Z")))
        closed <- state.marketOpenRef.get
        _      <- state.reset(settings)
        reopen <- state.marketOpenRef.get
      yield (closed, reopen)

      result.asserting(_ mustBe (false, true))
    }
  }

  "ExecutionInput" should {

    "give the execution bar nothing but its open and leave earlier bars as they were" in {
      val earlier = PriceRange(0.9, 1.0, 0.8, 0.85, 100, Instant.parse("2026-01-02T20:00:00Z"))
      val current = bar("2026-01-02T21:00:00Z", open = 0.8, close = 0.7, interval = Interval.H1)
      val window  = current.copy(prices = NonEmptyList.of(current.prices.head, earlier))
      val staged  = ExecutionInput.from(window)

      staged.data.prices mustBe NonEmptyList.of(PriceRange(0.8, 0.8, 0.8, 0.8, 0, current.latestTime), earlier)
      // The real close is kept only to value the account once the bar has ended
      staged.mark mustBe MarketMark(BigDecimal("0.7"), closeTime(current))
    }

    "stage the same execution data whatever the bar goes on to do" in {
      val current = bar("2026-01-02T21:00:00Z", open = 0.8, close = 0.7, interval = Interval.H1)
      val later   = duringBar(current, high = 1.5, low = 0.2, close = 1.3, volume = 7)
      val staged  = ExecutionInput.from(current)

      ExecutionInput.from(later).copy(mark = staged.mark) mustBe staged
    }

    "have no closure when the execution bar opens as the signal bar ends" in {
      val signal  = friday(close = 0.9)
      val current = bar(fridayEnd, open = 0.8, close = 0.7, interval = Interval.H1)

      ExecutionInput.from(signal, current) mustBe ExecutionInput.from(current)
      ExecutionInput.from(current).closure mustBe None
    }

    "have no closure when the execution bar repeats the signal bar" in {
      val signal = friday(close = 0.9)

      ExecutionInput.from(signal, friday(close = 0.8)).closure mustBe None
    }

    "stage the signal bar at the end of its own interval when the execution bar opens later" in {
      val signal  = friday(close = 0.9)
      val current = sunday(open = 0.8, close = 0.7)

      // The fetch delay is the same as for an execution bar, so the signal bar is as fresh as it is without the closure
      ExecutionInput.from(signal, current) mustBe
        ExecutionInput.from(current).copy(closure = Some(ClosureInput(signal, Instant.parse("2026-01-02T22:01:40Z"))))
    }

    "treat a single missing bar as a closure" in {
      val signal  = friday(close = 0.9)
      val current = bar("2026-01-02T23:00:00Z", open = 0.8, close = 0.7, interval = Interval.H1)

      ExecutionInput.from(signal, current).closure.map(_.time) mustBe Some(Instant.parse("2026-01-02T22:01:40Z"))
    }
  }
}
