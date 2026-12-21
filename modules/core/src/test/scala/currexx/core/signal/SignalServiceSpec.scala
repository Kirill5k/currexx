package currexx.core.signal

import cats.data.NonEmptyList
import cats.effect.IO
import currexx.core.MockActionDispatcher
import currexx.core.common.action.Action
import currexx.core.common.http.SearchParams
import currexx.core.fixtures.{Indicators, Markets, Processing, Settings, Signals, Users}
import currexx.core.market.{MarketProfile, MarketState, ProfileTransition, Reading}
import currexx.core.settings.{GlobalSettings, SignalSettings, StrategyConfiguration}
import currexx.core.signal.db.SignalRepository
import currexx.core.trade.Rule
import currexx.domain.errors.AppError
import currexx.domain.market.MarketTimeSeriesData
import currexx.domain.signal.{Condition, Direction, Indicator, IndicatorId, ValueRole, ValueSource, ValueTransformation, VolatilityRegime}
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock
import kirill5k.common.cats.test.IOWordSpec
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger

import java.time.Instant
import java.time.temporal.ChronoUnit

class SignalServiceSpec extends IOWordSpec {
  given Logger[IO] = Slf4jLogger.getLogger[IO]

  "A SignalService" when {
    "getAll" should {
      "return all signals from the signalRepository" in {
        val signal                     = Signals.trend(Direction.Upward)
        val (signRepo, settRepo, disp) = mocks
        when(signRepo.getAll(any[UserId], any[SearchParams]))
          .thenReturnIO(List(signal))

        val result = for
          svc <- SignalService
            .make[IO](signRepo, Processing.signals(settRepo), disp)
          res <- svc.getAll(Users.uid, SearchParams(Some(Signals.ts), None, Some(Markets.gbpeur)))
        yield res

        result.asserting { res =>
          verifyNoInteractions(settRepo)
          verify(signRepo).getAll(Users.uid, SearchParams(Some(Signals.ts), None, Some(Markets.gbpeur)))
          disp.submittedActions must be(empty)
          res mustBe List(signal)
        }
      }
    }

    "processMarketData" should {
      "raise NotSetup when signal settings are missing without dispatching a batch" in {
        given Clock[IO] = Clock.mock(Markets.timeSeriesData.latestTime)
        val signalRepo  = mock[SignalRepository[IO]]
        val dispatcher  = MockActionDispatcher[IO]
        val settings    = GlobalSettings(Users.uid, None, None, None)
        val runtime     = Processing.runtime(_ => IO.fromEither(StrategyConfiguration.from(settings)))

        val result = for
          svc <- SignalService.make[IO](signalRepo, runtime, dispatcher)
          res <- svc.processMarketData(Users.uid, Markets.timeSeriesData).attempt
        yield res

        result.asserting { res =>
          res mustBe Left(AppError.NotSetup("Signal"))
          verifyNoInteractions(signalRepo)
          dispatcher.submittedActions mustBe empty
        }
      }

      "dispatch an empty batch when signal settings explicitly contain no indicators" in {
        val data                       = Markets.timeSeriesData
        given Clock[IO]                = Clock.mock(data.latestTime)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(SignalSettings(Nil))

        val result = for
          svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
          _   <- svc.processMarketData(Users.uid, data)
        yield ()

        result.asserting { _ =>
          verify(settRepo).apply(Users.uid)
          verifyNoInteractions(signRepo)
          disp.submittedActions mustBe List(
            Action.ProcessSignals(
              Users.uid,
              data.currencyPair,
              expectedBatch(data.latestTime).copy(sources = Map.empty, closureGap = SignalBatch.closureGap(data))
            )
          )
        }
      }

      "dispatch an empty batch when no indicator fires" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(4))
        val linesCrossing  = Indicator.LinesCrossing(ValueSource.Close, ValueTransformation.SMA(5), ValueTransformation.SMA(2))

        given Clock[IO]                = Clock.mock(timeSeriesData.prices.head.time)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(SignalSettings(List(linesCrossing)))

        val result = for
          svc <- SignalService
            .make[IO](signRepo, Processing.signals(settRepo), disp)
          res <- svc.processMarketData(Users.uid, timeSeriesData)
        yield res

        result.asserting { res =>
          verify(settRepo).apply(Users.uid)
          verifyNoInteractions(signRepo)
          disp.submittedActions mustBe List(
            Action.ProcessSignals(
              Users.uid,
              Markets.gbpeur,
              expectedBatch(timeSeriesData.latestTime, indicators = List(linesCrossing))
                .copy(closureGap = SignalBatch.closureGap(timeSeriesData))
            )
          )
          res mustBe ()
        }
      }

      "create signal when trend direction changes" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)

        given Clock[IO]                = Clock.mock(timeSeriesData.prices.head.time)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(Settings.signal)
        when(signRepo.saveAll(anyList[Signal], any[SignalOrigin])).thenReturnUnit

        val result = for
          svc <- SignalService
            .make[IO](signRepo, Processing.signals(settRepo), disp)
          res <- svc.processMarketData(Users.uid, timeSeriesData)
        yield res

        result.asserting { res =>
          val expectedSignal = Signal(
            userId = Users.uid,
            interval = Markets.timeSeriesData.interval,
            currencyPair = Markets.gbpeur,
            condition = Condition.TrendDirectionChange(Direction.Downward, Direction.Upward, Some(13)),
            triggeredBy = Indicators.trendChangeDetection,
            time = timeSeriesData.prices.head.time
          )

          verify(settRepo).apply(Users.uid)
          // The signal is stored with what it was read from; the batch carries the signal alone
          verify(signRepo).saveAll(List(expectedSignal), originOf(timeSeriesData))
          verifyNoMoreInteractions(signRepo)
          disp.submittedActions mustBe List(
            Action.ProcessSignals(
              Users.uid,
              Markets.gbpeur,
              expectedBatch(expectedSignal.time, List(expectedSignal)).copy(closureGap = SignalBatch.closureGap(timeSeriesData))
            )
          )
          res mustBe ()
        }
      }

      "dispatch a trend level without saving when trend is unchanged" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(2))

        given Clock[IO]                = Clock.mock(timeSeriesData.prices.head.time)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(Settings.signal)

        val result = for
          svc <- SignalService
            .make[IO](signRepo, Processing.signals(settRepo), disp)
          res <- svc.processMarketData(Users.uid, timeSeriesData)
        yield res

        result.asserting { res =>
          val expectedLevel = Signal(
            userId = Users.uid,
            interval = Markets.timeSeriesData.interval,
            currencyPair = Markets.gbpeur,
            condition = Condition.TrendLevel(Direction.Downward),
            triggeredBy = Indicators.trendChangeDetection,
            time = timeSeriesData.latestTime
          )
          verify(settRepo).apply(Users.uid)
          verifyNoInteractions(signRepo)
          disp.submittedActions mustBe List(
            Action.ProcessSignals(
              Users.uid,
              Markets.gbpeur,
              expectedBatch(timeSeriesData.latestTime, List(expectedLevel)).copy(closureGap = SignalBatch.closureGap(timeSeriesData))
            )
          )
          res mustBe ()
        }
      }

      "dispatch a level with the batch but save only what happened on the candle" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges)
        val settings       = SignalSettings(List(Indicators.trendChangeDetection, regime))

        given Clock[IO]                = Clock.mock(timeSeriesData.latestTime)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(settings)
        when(signRepo.saveAll(anyList[Signal], any[SignalOrigin])).thenReturnUnit

        val result = for
          svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
          _   <- svc.processMarketData(Users.uid, timeSeriesData)
        yield ()

        result.asserting { _ =>
          val trendChange = Signal(
            userId = Users.uid,
            interval = timeSeriesData.interval,
            currencyPair = Markets.gbpeur,
            condition = Condition.TrendDirectionChange(Direction.Downward, Direction.Upward, Some(13)),
            triggeredBy = Indicators.trendChangeDetection,
            time = timeSeriesData.latestTime
          )
          val level = trendChange.copy(condition = Condition.VolatilityLevel(VolatilityRegime.High), triggeredBy = regime)

          verify(signRepo).saveAll(List(trendChange), originOf(timeSeriesData))
          verifyNoMoreInteractions(signRepo)
          disp.submittedActions mustBe List(
            Action.ProcessSignals(
              Users.uid,
              Markets.gbpeur,
              expectedBatch(timeSeriesData.latestTime, List(trendChange, level), settings.indicators)
                .copy(closureGap = SignalBatch.closureGap(timeSeriesData))
            )
          )
        }
      }

      "save nothing when the candle brings only a level" in {
        val timeSeriesData = Markets.timeSeriesData.copy(prices = Markets.priceRanges.drop(3))
        val settings       = SignalSettings(List(Indicators.trendChangeDetection, regime))

        given Clock[IO]                = Clock.mock(timeSeriesData.latestTime)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
          _   <- svc.processMarketData(Users.uid, timeSeriesData)
        yield ()

        result.asserting { _ =>
          verifyNoInteractions(signRepo)
          disp.submittedActions.collect { case Action.ProcessSignals(_, _, batch) =>
            batch.signals.map(_.condition) -> batch.unavailable
          } mustBe
            List(List(Condition.TrendLevel(Direction.Downward), Condition.VolatilityLevel(VolatilityRegime.High)) -> Set.empty)
        }
      }

      "skip volume-dependent indicators and mark them unavailable when feed returns zero volume" in {
        val cmf            = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.CMF(20))
        val cmfId          = cmf.resolvedId.get
        val zeroVolumeData = Markets.timeSeriesData.copy(
          prices = Markets.priceRanges.map(_.copy(volume = 0d)),
          source = "twelve-data"
        )
        val settings = SignalSettings(List(Indicators.trendChangeDetection, cmf))

        given Clock[IO]                = Clock.mock(zeroVolumeData.latestTime)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(settings)
        when(signRepo.saveAll(anyList[Signal], any[SignalOrigin])).thenReturnUnit

        val result = for
          svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
          _   <- svc.processMarketData(Users.uid, zeroVolumeData)
        yield ()

        result.asserting { _ =>
          disp.submittedActions.collect { case Action.ProcessSignals(_, _, batch) =>
            (batch.signals.map(_.triggeredBy), batch.unavailable, batch.missingVolume)
          } mustBe List((List(Indicators.trendChangeDetection), Set.empty, Set(cmfId)))
        }
      }

      "mark all siblings of a dropped All composite as missingVolume when a child requires volume on zero-volume data" in {
        val cmf            = Indicator.ValueTracking(ValueRole.Momentum, ValueSource.Close, ValueTransformation.CMF(20))
        val gated          = Indicator.compositeAllOf(Indicators.trendChangeDetection, cmf)
        val zeroVolumeData = Markets.timeSeriesData.copy(
          prices = Markets.priceRanges.map(_.copy(volume = 0d)),
          source = "twelve-data"
        )
        val settings = SignalSettings(List(gated))

        given Clock[IO]                = Clock.mock(zeroVolumeData.latestTime)
        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(settings)

        val result = for
          svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
          _   <- svc.processMarketData(Users.uid, zeroVolumeData)
        yield ()

        result.asserting { _ =>
          verifyNoInteractions(signRepo)
          disp.submittedActions.collect { case Action.ProcessSignals(_, _, batch) =>
            (batch.signals, batch.unavailable, batch.missingVolume)
          } mustBe List((Nil, Set.empty, Set(Indicators.trendChangeDetection.resolvedId.get, cmf.resolvedId.get)))
        }
      }

      "report a regime the candle window is too short for as unavailable, unless the candle is stale" in {
        val regimeId       = regime.resolvedId.get
        val settings       = SignalSettings(List(Indicators.trendChangeDetection, regime))
        val timeSeriesData = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(Markets.priceRanges.toList.take(42)))
        regime.requiredCandles mustBe 43

        // What each dispatched batch says about the regime: the conditions it reports for it and whether it is unavailable
        def regimeAt(now: Instant, data: MarketTimeSeriesData): IO[List[(List[Condition], Set[IndicatorId])]] =
          given Clock[IO]                = Clock.mock(now)
          val (signRepo, settRepo, disp) = mocks
          when(settRepo.apply(any[UserId])).thenReturnIO(settings)
          when(signRepo.saveAll(anyList[Signal], any[SignalOrigin])).thenReturnUnit
          for
            svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
            _   <- svc.processMarketData(Users.uid, data)
          yield disp.submittedActions.toList.collect { case Action.ProcessSignals(_, _, batch) =>
            batch.signals.filter(_.triggeredBy == regime).map(_.condition) -> batch.unavailable
          }

        val result = for
          short   <- regimeAt(timeSeriesData.latestTime, timeSeriesData)
          stale   <- regimeAt(timeSeriesData.latestTime.plus(2, ChronoUnit.DAYS), timeSeriesData)
          covered <- regimeAt(Markets.priceRanges.head.time, Markets.timeSeriesData.copy(prices = Markets.priceRanges))
        yield (short, stale, covered)

        result.asserting { (short, stale, covered) =>
          short mustBe List(Nil -> Set(regimeId))
          stale mustBe List(Nil -> Set.empty)
          covered mustBe List(List(Condition.VolatilityLevel(VolatilityRegime.High)) -> Set.empty)
        }
      }

      "report IchimokuKijunSen indicators as unavailable when the candle window is shorter than their warm-up" in {
        val kijunTrack = Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.IchimokuKijunSen(4))
        val kijunEma   = Indicator.Named(
          IndicatorId("kijun-ema"),
          Indicator.ValueTracking(
            ValueRole.Price,
            ValueSource.Close,
            ValueTransformation.sequenced(ValueTransformation.IchimokuKijunSen(4), ValueTransformation.EMA(3))
          )
        )
        val settings  = SignalSettings(List(kijunTrack, kijunEma))
        val shortData = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(Markets.priceRanges.toList.take(3)))
        val fullData  = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(Markets.priceRanges.toList.take(4)))

        def batchFor(data: MarketTimeSeriesData): IO[List[SignalBatch]] =
          given Clock[IO]                = Clock.mock(data.latestTime)
          val (signRepo, settRepo, disp) = mocks
          when(settRepo.apply(any[UserId])).thenReturnIO(settings)
          when(signRepo.saveAll(anyList[Signal], any[SignalOrigin])).thenReturnUnit
          for
            svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
            _   <- svc.processMarketData(Users.uid, data)
          yield disp.submittedActions.toList.collect { case Action.ProcessSignals(_, _, batch) => batch }

        val result = for
          shortBatches <- batchFor(shortData)
          fullBatches  <- batchFor(fullData)
        yield (shortBatches, fullBatches)

        result.asserting { (shortBatches, fullBatches) =>
          shortBatches.map(b => (b.signals, b.unavailable)) mustBe List(
            Nil -> Set(kijunTrack.resolvedId.get, kijunEma.resolvedId.get)
          )
          fullBatches.map(b => (b.signals.map(_.triggeredBy), b.unavailable)) mustBe List(
            List(kijunTrack, kijunEma) -> Set.empty
          )
          // Applying the short-window batch withdraws any stale Kijun-Sen reading so rules reading it cannot fire.
          val shortBatch = shortBatches.head
          val prior      = MarketState
            .initial(Users.uid, Markets.gbpeur, shortBatch.candleTime.minusSeconds(3600))
            .copy(
              profile = MarketProfile().updated(kijunTrack.resolvedId.get, Reading.Value(BigDecimal(10))),
              configRevision = Some(shortBatch.revision),
              interval = Some(shortBatch.interval),
              lastCandleTime = Some(shortBatch.candleTime.minusSeconds(3600)),
              sources = shortBatch.sources
            )
          val transitioned = ProfileTransition(prior, shortBatch)
          transitioned.withdrawn mustBe Set(kijunTrack.resolvedId.get, kijunEma.resolvedId.get)
          transitioned.state.profile.number(kijunTrack.resolvedId.get) mustBe None
          val triggered = Rule.findTriggeredAction(
            List(Rule(currexx.core.trade.TradeAction.OpenLong, Rule.Condition.ValueIs(ValueRole.Price, Rule.Operator.GreaterThan, 5.0))),
            transitioned.state,
            transitioned.state.previousProfile.getOrElse(MarketProfile())
          )
          triggered mustBe None
        }
      }

      "report IchimokuKijunSen(1) trend detection as unavailable on a single candle so stale trends cannot fire" in {
        val kijunTrend = Indicator.TrendChangeDetection(ValueSource.Close, ValueTransformation.IchimokuKijunSen(1))
        val settings   = SignalSettings(List(kijunTrend))
        val oneCandle  = Markets.timeSeriesData.copy(prices = NonEmptyList.one(Markets.priceRanges.head))
        val twoCandles = Markets.timeSeriesData.copy(prices = NonEmptyList.fromListUnsafe(Markets.priceRanges.toList.take(2)))

        def batchFor(data: MarketTimeSeriesData): IO[SignalBatch] =
          given Clock[IO]                = Clock.mock(data.latestTime)
          val (signRepo, settRepo, disp) = mocks
          when(settRepo.apply(any[UserId])).thenReturnIO(settings)
          when(signRepo.saveAll(anyList[Signal], any[SignalOrigin])).thenReturnUnit
          for
            svc <- SignalService.make[IO](signRepo, Processing.signals(settRepo), disp)
            _   <- svc.processMarketData(Users.uid, data)
          yield disp.submittedActions.toList.collect { case Action.ProcessSignals(_, _, batch) => batch }.head

        (for
          oneBatch <- batchFor(oneCandle)
          twoBatch <- batchFor(twoCandles)
        yield (oneBatch, twoBatch)).asserting { (oneBatch, twoBatch) =>
          oneBatch.unavailable mustBe Set(kijunTrend.resolvedId.get)
          oneBatch.signals mustBe Nil
          twoBatch.unavailable mustBe empty
          val prior = MarketState
            .initial(Users.uid, Markets.gbpeur, oneBatch.candleTime.minusSeconds(3600))
            .copy(
              profile = MarketProfile().updated(
                kijunTrend.resolvedId.get,
                Reading.Trend(Direction.Upward, oneBatch.candleTime.minusSeconds(3600))
              ),
              configRevision = Some(oneBatch.revision),
              interval = Some(oneBatch.interval),
              lastCandleTime = Some(oneBatch.candleTime.minusSeconds(3600)),
              sources = oneBatch.sources
            )
          val transitioned = ProfileTransition(prior, oneBatch)
          transitioned.state.profile.trend() mustBe None
          Rule.findTriggeredAction(
            List(Rule(currexx.core.trade.TradeAction.OpenLong, Rule.Condition.TrendIs(Direction.Upward))),
            transitioned.state,
            transitioned.state.previousProfile.getOrElse(MarketProfile())
          ) mustBe None
        }
      }

      "dispatch an empty batch for stale data" in {
        val timeSeriesData = Markets.timeSeriesData

        given Clock[IO] = Clock.mock(timeSeriesData.prices.head.time.plus(2, ChronoUnit.DAYS))

        val (signRepo, settRepo, disp) = mocks
        when(settRepo.apply(any[UserId])).thenReturnIO(Settings.signal)

        val result = for
          svc <- SignalService
            .make[IO](signRepo, Processing.signals(settRepo), disp)
          res <- svc.processMarketData(Users.uid, timeSeriesData)
        yield res

        result.asserting { res =>
          verifyNoInteractions(signRepo)
          verify(settRepo).apply(Users.uid)
          disp.submittedActions mustBe List(
            Action.ProcessSignals(
              Users.uid,
              Markets.gbpeur,
              expectedBatch(timeSeriesData.latestTime).copy(
                closureGap = SignalBatch.closureGap(timeSeriesData),
                detected = false
              )
            )
          )
          res mustBe ()
        }
      }
    }
  }

  private val regime = Indicator.VolatilityRegimeDetection(13, ValueTransformation.SMA(30))

  // The feed, window and configuration revision that the signals of `data` were read from
  private def originOf(data: MarketTimeSeriesData): SignalOrigin =
    SignalOrigin(feed = data.source, candleCount = data.prices.size, configRevision = 0L)

  private def expectedBatch(
      time: Instant,
      signals: List[Signal] = Nil,
      indicators: List[Indicator] = List(Indicators.trendChangeDetection)
  ): SignalBatch =
    SignalBatch(
      interval = Markets.timeSeriesData.interval,
      revision = 0L,
      candleTime = time,
      closureGap = None,
      sources = indicators.map(indicator => indicator.resolvedId.get -> indicator).toMap,
      signals = signals
    )

  def mocks: (SignalRepository[IO], UserId => IO[SignalSettings], MockActionDispatcher[IO]) =
    (mock[SignalRepository[IO]], mock[UserId => IO[SignalSettings]], MockActionDispatcher[IO])

  extension [A](nel: NonEmptyList[A])
    def drop(n: Int): NonEmptyList[A] =
      NonEmptyList.fromListUnsafe(nel.toList.drop(n))
}
