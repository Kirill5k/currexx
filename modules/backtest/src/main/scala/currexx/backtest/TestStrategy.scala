package currexx.backtest

import io.circe.Codec
import currexx.core.market.MomentumZone
import currexx.core.trade.{Rule, TradeAction, TradeStrategy}
import currexx.domain.signal.{Direction, Indicator, ValueRole, ValueSource, ValueTransformation}

import scala.concurrent.duration.*

final case class TestStrategy(
    indicator: Indicator,
    rules: TradeStrategy
) derives Codec.AsObject

/** The strategies worth measuring, and what each one actually scored.
  *
  * Every val carries two metrics lines because one number cannot say whether a strategy works. `searched 2023-07..2025-07` is the two years
  * the GA folds cover, so for anything named `_optimized` it reports fit to the data that chose it and is not evidence of an edge. Older
  * comments call 2025-12..2026-06 the holdout. The s10_v2 follow-up reuses that period for development, explicitly labelled `historical`;
  * its result is not independent validation. Sharp disagreement between searched and later results can indicate fitting to the search data.
  * The former s12_optimized scored PF 1.400 in-sample against 0.809 out; its replacement and archive are documented below.
  * `BatchBacktester` prints the two searched years separately as well as pooled; vals carry a `searched 2023-07..2024-06` line where the
  * split matters to the decision.
  *
  * Read the later evaluation column across strategies, not as a forecast. Its net figures cover seven months against the searched column's
  * twenty-four, so they are not comparable to each other. Compare strategies within the same period and respect each val's selection
  * history; the s10_v2 result is fitted to the reused evaluation period.
  *
  * The 2026-09-14 batch measured 36 distinct report top #1 and training-fitness leaders. After comparison and cleanup, only
  * s10_optimized_v7 survives, promoted into s10 and replacing the original definition. The other 35 candidates were deleted. See
  * docs/ga-promotions-2026-09-14.md for all measurements and decisions, including the deleted candidates. Older comparative prose and
  * metrics record their original promotion dates; current DD and Sharpe may differ as the statistics evolve.
  *
  * The 2026-09-21 batch measured 34 distinct candidates from the 20 reports dated 2026-09-16..18. After user review, s1_v2_optimized_v7,
  * s6_optimized_v3 and s4_optimized_v6 were promoted into s1_v2_optimized, s6_optimized and s4_optimized_v2, replacing the previous
  * definitions. The retained s10_optimized_v2 was subsequently renamed s10_optimized. The other 30 additions were deleted. All four remain
  * in `BatchBacktester`; full measurements, original names and replaced definitions are archived in docs/ga-promotions-2026-09-21.md.
  * Selection used the already-viewed historical period and does not establish independent validation.
  *
  * The 2026-09-28 batch measured 29 distinct candidates from the 25 reports dated 2026-09-22..25. After user review, s1_v2_optimized_v4 and
  * s13_optimized were retained alongside their bases, and s13_optimized_v5 was promoted into s13, replacing its original definition. The
  * other 26 additions were deleted. All three were included in `BatchBacktester` at that review; measurements, final decisions and the
  * original s13 definition are archived in docs/ga-promotions-2026-09-28.md. The s1 benchmark was removed in the 2026-10-29 cleanup.
  *
  * The 2026-10-06 batch measured 41 distinct candidates from the 30 reports dated 2026-10-04..06. After user review, only s4_optimized_v7
  * remained alongside its base; the other 40 additions were deleted. On 2026-10-11, it replaced s4_optimized_v2 under that stable name. The
  * retained candidate was the highest all-fold fitness reference from its report, not a selected champion. See
  * docs/ga-promotions-2026-10-06.md for measurements, decisions, deleted candidates and the replaced definition.
  *
  * The 2026-10-11 batch measured 36 new diagnostic references from 44 reports dated 2026-10-09..10. After user review, s1_v2_optimized_v10
  * replaces s1_v2_optimized under that stable name; s1_v2_optimized_v4 remained a historic benchmark and search seed until the 2026-10-29
  * cleanup. The other 35 additions were deleted. Every report retained its original base under trial-v1; the user-directed replacement does
  * not change that decision. See docs/ga-promotions-2026-10-11.md for report mappings, rejections, measurements and the replaced
  * definition.
  *
  * The 2026-10-20 batch adds 21 distinct diagnostic references from 19 reports dated 2026-10-19..20: each final top #1 and each distinct
  * highest all-fold search-fitness candidate, skipping exact stored strategies. All reports retained their bases under trial-v1. These
  * version-3 runs optimize complete strategies, so the definitions preserve reported rule parameters as well as indicators. See
  * docs/ga-promotions-2026-10-20.md for the report mapping and continuous batch comparisons. On 2026-10-21, the user selected
  * s13_optimized_v12 to replace s13_optimized under that stable name; the former definition is archived in the same report. The remaining
  * new candidates initially stayed as non-batch diagnostic references, while s12 returned to batch evaluation and optimisation.
  *
  * The 2026-10-29 batch measured 16 diagnostic references from the 21 reports dated 2026-10-24. After user review, s12_optimized_v4
  * replaces s12_optimized, s1_v2_optimized_v19 becomes s1_v2_optimized_v2, and s2_optimized_v19 becomes s2_optimized_v3. Their reported
  * indicators and rule parameters are unchanged. The other 13 additions and the older variants requested for cleanup were deleted. The s1
  * base and s2 base/v2 remain; follow-up cleanup removed s4 variants after v2 and s5 variants after v3. The new s12_optimized joins batch
  * evaluation and its own optimisation rounds alongside s12. All source reports retained their bases under trial-v1; user selection does
  * not change that decision. See docs/ga-promotions-2026-10-29.md for measurements, the rename/deletion mapping and the replaced
  * s12_optimized definition.
  *
  * The 2026-12-06..07 reports used 150 candles and the Current search objective (search-objective-v1). Each final rank 1 and distinct best
  * all-fold search candidate is represented in the catalogue. The SCGA exploration of s4_optimized_v2 approved s4_optimized_v12 under
  * trial-v1. The other 26 reports retained their respective bases.
  *
  * Register every public strategy val in `StrategyCatalogue`, which controls batch membership and order. Its completeness test catches
  * omitted definitions. All remaining definitions are included in batch evaluation; removed candidates retain their report provenance in
  * the promotion documents.
  *
  * In the earlier catalogue, the original `s4_optimized_v2` had higher holdout profit factor than in sample. `s5_optimized_v2` led on
  * holdout profit factor and Sharpe, and the strategy now named `s2_optimized` led on holdout net. The earlier September promotions
  * (`s2_optimized`, `s5_optimized_v3`) were training-fitness leaders whose validation figure was 0.000000, which is the standing reminder
  * that validation ranking is a filter that rejects and not a scoreboard that ranks.
  *
  * The searched column hides a split worth knowing about, which is why the two years are reported separately. It was once a clean division
  * — every JMA-crossover val lost money in 2023-07..2024-06 while the counter-trend ones survived it, and that year is the reason s6
  * exists. It no longer is: `s2_optimized` nets +4245 there and `s5_optimized_v3` +3656, so the split now separates the vals that were
  * searched under a fitness that scored 2023-24 as a fold from the older ones that were not. Neither column alone ranks the file.
  *
  * Version suffixes record only that a val once needed distinguishing from something; the report filename in each comment is the stable
  * link back; each evaluation line must be read with its selection history.
  */
object TestStrategy {

  // S10 v2: Require a band re-entry to coincide with RSX entering neutral; use the production s5 volatility regime.
  //
  // Two changes to the original s10: replace re-entry momentum direction with MomentumEntered(Neutral), and replace the breakout squeeze
  // ATR(20)/SMA(50) with ATR(28)/SMA(63). Keep the slow trend, Bollinger bands, momentum profit-taking and four-current-ATR exit.
  // Neutral is a directionless zone transition; the band crossing supplies the trade direction. Breakout band/trend conditions are unchanged.
  // Price/ATR trackers refresh the profile; the unused RSX(8) value tracker is removed after exact completed-trade comparison.
  //
  // Manual follow-up to the rejected original s10. The user requested at least USD 1000 on its December-June comparison; that previously
  // viewed holdout was explicitly reused for development. These are fitted historical results, NOT new out-of-sample evidence.
  // Confirmation alone: historical net 969.38; regime alone: 1125.42; both: 1613.32, versus the original s10's 527.10 at identical sizing.
  // Ten one-at-a-time perturbations (ATR 26/30, smoothing 58/68, stop 3/5, upper threshold 64/68, lower 28/32) remained profitable
  // in both searched years and returned 1169.47..1662.63 historically. Kept the original combined candidate rather than a local peak.
  // Both entry legs contribute: historical net falls to 938.68 without breakout or 638.27 without re-entry.
  // Removing the price exit gives 1439.57 historically and ADDS 1048.51 in the searched years; its effect is not uniformly positive.
  //
  // Historical diagnostics: all six pairs and both sides profitable; 5/7 positive months; net excluding the best five trades 1095.31;
  // zero forced closures. Fails the minimum trade-count constraint (132 vs 210); no fresh data beyond June 2026 was available locally.
  // Both searched years also fail the trade-count floor; the first has 54.1% profitable pair-months, just below the required 55%.
  // This is a research candidate, not a demonstrated upgrade on s5_optimized_v2 (historical PF 2.079 and DD 0.49%).
  // The four-ATR exit uses the current ATR and next-bar market execution, not a broker stop or a fixed loss cap.
  // See docs/s10-improvement-2026-09-10.md for all trials, reused-data disclosure and production comparisons.
  // searched 2023-07..2024-06: net=1321.56132, closed=241, forced=2, win=63.90%, exp=5.483657, PF=1.315, DD=0.78%, Sharpe=1.949
  // searched 2023-07..2025-07: net=4146.27418, closed=473, forced=3, win=67.65%, exp=8.765907, PF=1.566, DD=0.39%, Sharpe=3.074
  // historical 2025-12..2026-06: net=1613.31781, closed=132, forced=0, win=70.46%, exp=12.222105, PF=2.008, DD=0.77%, Sharpe=2.463
  val s10_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      // Regime: the slow trend the breakout leg has to agree with.
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 90, phase = -6, power = 1)
      ),
      // The channel both entry legs read, as a breakout through it or a re-entry back into it.
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      // Squeeze gates the breakout leg only.
      Indicator.VolatilityRegimeDetection(
        atrLength = 28,
        smoothingType = ValueTransformation.SMA(length = 63)
      ),
      // ATR and the close independently supply the price-distance exit.
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 14)
      ),
      Indicator.ValueTracking(
        role = ValueRole.Price,
        source = ValueSource.Close,
        // Identity transform: track the raw close, not a smoothed price for the loss exit.
        transformation = ValueTransformation.SMA(length = 1)
      ),
      // Drives the momentum zone, and so the exit.
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 11),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      )
    ),
    rules = s10V2Rules(atrStop = 4.0)
  )

  private def s10V2Rules(atrStop: Double): TradeStrategy = TradeStrategy(
    openRules = List(
      Rule(
        action = TradeAction.OpenLong,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.anyOf(
            // Squeeze resolving upward with the trend.
            Rule.Condition.allOf(
              Rule.Condition.trendIsUpward,
              Rule.Condition.volatilityIsLow,
              Rule.Condition.UpperBandCrossed(Direction.Upward)
            ),
            // Price re-enters from below on the same bar that RSX enters neutral.
            Rule.Condition.allOf(
              Rule.Condition.LowerBandCrossed(Direction.Upward),
              Rule.Condition.MomentumEntered(zone = MomentumZone.Neutral)
            )
          )
        )
      ),
      Rule(
        action = TradeAction.OpenShort,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.trendIsDownward,
              Rule.Condition.volatilityIsLow,
              Rule.Condition.LowerBandCrossed(Direction.Downward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.UpperBandCrossed(Direction.Downward),
              Rule.Condition.MomentumEntered(zone = MomentumZone.Neutral)
            )
          )
        )
      )
    ),
    closeRules = List(
      Rule(
        action = TradeAction.ClosePosition,
        conditions = Rule.Condition.anyOf(
          Rule.Condition.allOf(
            Rule.Condition.positionIsBuy,
            Rule.Condition.momentumEnteredOverbought
          ),
          Rule.Condition.allOf(
            Rule.Condition.positionIsSell,
            Rule.Condition.momentumEnteredOversold
          ),
          Rule.Condition.PriceMovedAgainstEntry(nAtr = atrStop)
        )
      )
    )
  )

  // Final rank 1 from scga-optimisation-2026-12-06-2137-s10_v2_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.020479 and absolute validation fitness 0.176333. First seen in generation 139. Validation recorded 3 constraint
  // breaches.
  // Fitness changed by +0.833710 on search and +0.176333 on validation versus the target.
  // Selection versus s10_v2: net +519.54 (required 120.00), drawdown -0.63 pp, winning months 3/4, cost-stressed net difference +487.24.
  // Rejection reasons: worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5811.32793, closed=816, forced=3, win=69.73%, exp=7.121725, PF=1.948, DD=0.31%, Sharpe=3.702
  // historical 2025-12..2026-06: net=628.84577, closed=246, forced=3, win=67.48%, exp=2.556284, PF=1.259, DD=0.84%, Sharpe=1.295
  // Net change vs s10_v2 at 150 candles: +933.34 first searched year, +842.74 second,
  // +1776.08 combined, -226.14 historical.
  // Costs: 797.58654 combined search, 244.88997 historical.
  val s10_v2_optimized_v22 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 100, phase = -31, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 96),
        stdDevLength = 49,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 39, smoothingType = ValueTransformation.SMA(length = 55)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 23)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 40.0
      )
    ),
    rules = s10V2Rules(atrStop = 15.0)
  )

  // Final rank 1 from ga-optimisation-2026-12-06-2107-s10_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.966376 and absolute validation fitness 0.110109. First seen in generation 145. Validation recorded 4 constraint
  // breaches.
  // Fitness changed by +0.779607 on search and +0.110109 on validation versus the target.
  // Selection versus s10_v2: net +619.74 (required 120.00), drawdown -0.65 pp, winning months 2/4, cost-stressed net difference +590.21.
  // Rejection reasons: winning-months, worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6689.42038, closed=768, forced=7, win=74.74%, exp=8.710183, PF=1.647, DD=0.48%, Sharpe=4.657
  // historical 2025-12..2026-06: net=177.53763, closed=228, forced=3, win=66.67%, exp=0.778674, PF=1.050, DD=0.80%, Sharpe=0.564
  // Net change vs s10_v2 at 150 candles: +1046.18 first searched year, +1607.99 second,
  // +2654.17 combined, -677.44 historical.
  // Costs: 753.02098 combined search, 227.07298 historical.
  val s10_v2_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 75, phase = 28, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 91),
        stdDevLength = 49,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 32, smoothingType = ValueTransformation.SMA(length = 71)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 20)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 5.0)
  )

  // Final rank 1 and best all-fold search fitness from ga-optimisation-2026-12-06-2039-s10_v2_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.327448 and absolute validation fitness 0.000000. First seen in generation 78. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +1.140679 on search and +0.000000 on validation versus the target.
  // Selection versus s10_v2: net -426.12 (required 120.00), drawdown +0.13 pp, winning months 2/4, cost-stressed net difference -451.10.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=7390.77472, closed=783, forced=5, win=71.78%, exp=9.439048, PF=1.894, DD=0.33%, Sharpe=5.852
  // historical 2025-12..2026-06: net=1104.14954, closed=241, forced=0, win=70.12%, exp=4.581533, PF=1.361, DD=1.02%, Sharpe=2.684
  // Net change vs s10_v2 at 150 candles: +1527.04 first searched year, +1828.48 second,
  // +3355.52 combined, +249.17 historical.
  // Costs: 766.87442 combined search, 240.13146 historical.
  val s10_v2_optimized_v24 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 91, phase = -8, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 63),
        stdDevLength = 50,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 24, smoothingType = ValueTransformation.SMA(length = 56)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 18)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 8.5)
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-2107-s10_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 1.052067 and absolute validation fitness 0.000000. First seen in generation 78. Validation recorded 6 constraint
  // breaches.
  // Fitness changed by +0.865298 on search and +0.000000 on validation versus the target.
  // Selection versus s10_v2: net +546.75 (required 120.00), drawdown -0.71 pp, winning months 3/4, cost-stressed net difference +517.21.
  // Rejection reasons: absolute-fitness, worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=7029.56392, closed=771, forced=7, win=75.23%, exp=9.117463, PF=1.697, DD=0.48%, Sharpe=4.518
  // historical 2025-12..2026-06: net=-83.88990, closed=225, forced=3, win=65.33%, exp=-0.372844, PF=0.976, DD=0.82%, Sharpe=-0.282
  // Net change vs s10_v2 at 150 candles: +1186.84 first searched year, +1807.47 second,
  // +2994.31 combined, -938.87 historical.
  // Costs: 756.51551 combined search, 224.35520 historical.
  val s10_v2_optimized_v25 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 75, phase = 26, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 91),
        stdDevLength = 49,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 33, smoothingType = ValueTransformation.SMA(length = 71)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 20)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 5.0)
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-06-2137-s10_v2_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.051585 and absolute validation fitness 0.000000. First seen in generation 117. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.864816 on search and +0.000000 on validation versus the target.
  // Selection versus s10_v2: net -57.65 (required 120.00), drawdown -0.09 pp, winning months 2/4, cost-stressed net difference -99.64.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5849.31170, closed=970, forced=5, win=71.96%, exp=6.030218, PF=1.655, DD=1.13%, Sharpe=2.774
  // historical 2025-12..2026-06: net=438.32675, closed=279, forced=5, win=69.18%, exp=1.571064, PF=1.144, DD=1.20%, Sharpe=0.908
  // Net change vs s10_v2 at 150 candles: +2333.87 first searched year, -519.81 second,
  // +1814.06 combined, -416.65 historical.
  // Costs: 948.09238 combined search, 277.95327 historical.
  val s10_v2_optimized_v26 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 74, phase = 10, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 91),
        stdDevLength = 42,
        stdDevMultiplier = 2.7
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 21, smoothingType = ValueTransformation.SMA(length = 37)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 33)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 38.0
      )
    ),
    rules = s10V2Rules(atrStop = 11.0)
  )

  // S10: Bollinger re-entry and squeeze breakout, with momentum profit-taking and a four-current-ATR adverse-price exit.
  // GA-optimized indicator params for the original s10 (rules unchanged). Training fitness leader from
  // ga-optimisation-2026-09-11-2354-s10_shuffle.md
  // training 0.743822 -> validation 0.000000, retaining 0.0%, shuffled GA.
  // Final shortlist rank 3; training rank 1.
  // The report records a constraint verdict only for its top #1; this candidate has no recorded constraint verdict.
  // Promoted from s10_optimized_v7 into s10 on 2026-09-14. The original s10 definition and development history are archived
  // in docs/ga-promotions-2026-09-14.md. Both s10 Optimiser rounds now start from these parameters.
  // Holdout net is higher than the original s10:
  // 768.63383 vs 527.09968; PF 1.200 vs 1.115, DD 2.04% vs 1.78%, Sharpe 1.286 vs 1.050.
  // Searched net moves the other way: 5398.63732 vs 5554.43990 for the original base.
  // searched 2023-07..2024-06: net=2498.82688, closed=446, forced=2, win=66.82%, exp=5.602751, PF=1.397, DD=1.05%, Sharpe=2.223
  // searched 2023-07..2025-07: net=5398.63732, closed=860, forced=6, win=67.33%, exp=6.277485, PF=1.448, DD=0.53%, Sharpe=2.600
  // holdout 2025-12..2026-06:  net=768.63383, closed=236, forced=2, win=62.71%, exp=3.256923, PF=1.200, DD=2.04%, Sharpe=1.286
  val s10 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 90, phase = 47, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 20, smoothingType = ValueTransformation.SMA(length = 45)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 11)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 36.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 5))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // Squeeze resolving upward with the trend.
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.UpperBandCrossed(Direction.Upward)
              ),
              // Price back inside the channel from below, momentum turning up.
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),
                Rule.Condition.MomentumIs(Direction.Upward)
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward),
                Rule.Condition.MomentumIs(Direction.Downward)
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            ),
            Rule.Condition.PriceMovedAgainstEntry(nAtr = 4.0)
          )
        )
      )
    )
  )

  // GA-optimized indicator params for s10 (rules unchanged). Top #1 and training fitness leader from
  // ga-optimisation-2026-09-17-0315-s10_shuffle.md
  // training 0.784496 -> validation 0.000000, retaining 0.0%, shuffled GA.
  // Final shortlist rank 1; training rank 1.
  // NOTHING SELECTED: no finalist scored above zero on data it was never searched against.
  // Retained for reference; the report records no constraint verdict for this candidate.
  // Historical net is higher than s10: 1073.54697 vs 768.63383.
  // searched 2023-07..2025-07: net=5646.46723, closed=862, forced=6, win=67.75%, exp=6.550426, PF=1.473, DD=0.47%, Sharpe=2.897
  // historical 2025-12..2026-06: net=1073.54697, closed=233, forced=2, win=63.52%, exp=4.607498, PF=1.299, DD=1.45%, Sharpe=2.764
  // Retained after user review on 2026-09-21.
  val s10_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 88, phase = 55, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 21, smoothingType = ValueTransformation.SMA(length = 43)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 11)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 36.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s10OptimizedRules(atrStop = 4.0)
  )

  private def s10OptimizedRules(atrStop: Double): TradeStrategy = TradeStrategy(
    openRules = List(
      Rule(
        action = TradeAction.OpenLong,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.anyOf(
            // Squeeze resolving upward with the trend.
            Rule.Condition.allOf(
              Rule.Condition.trendIsUpward,
              Rule.Condition.volatilityIsLow,
              Rule.Condition.UpperBandCrossed(Direction.Upward)
            ),
            // Price back inside the channel from below, momentum turning up.
            Rule.Condition.allOf(
              Rule.Condition.LowerBandCrossed(Direction.Upward),
              Rule.Condition.MomentumIs(Direction.Upward)
            )
          )
        )
      ),
      Rule(
        action = TradeAction.OpenShort,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.trendIsDownward,
              Rule.Condition.volatilityIsLow,
              Rule.Condition.LowerBandCrossed(Direction.Downward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.UpperBandCrossed(Direction.Downward),
              Rule.Condition.MomentumIs(Direction.Downward)
            )
          )
        )
      )
    ),
    closeRules = List(
      Rule(
        action = TradeAction.ClosePosition,
        conditions = Rule.Condition.anyOf(
          Rule.Condition.allOf(
            Rule.Condition.positionIsBuy,
            Rule.Condition.momentumEnteredOverbought
          ),
          Rule.Condition.allOf(
            Rule.Condition.positionIsSell,
            Rule.Condition.momentumEnteredOversold
          ),
          Rule.Condition.PriceMovedAgainstEntry(nAtr = atrStop)
        )
      )
    )
  )

  // Final rank 1 from scga-optimisation-2026-12-06-1624-s10_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.992950 and absolute validation fitness 0.744856. First seen in generation 94. Validation recorded one constraint
  // breach.
  // Fitness changed by +0.477522 on search and +0.744856 on validation versus the target. Changes versus s10 were +0.366071 and +0.744856.
  // Selection versus s10_optimized: net +896.67 (required 120.00), drawdown -1.42 pp, winning months 3/4, cost-stressed net difference
  // +904.60.
  // Rejection reasons: worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=4806.25283, closed=817, forced=1, win=66.71%, exp=5.882806, PF=1.803, DD=0.50%, Sharpe=3.820
  // historical 2025-12..2026-06: net=218.02784, closed=214, forced=2, win=59.81%, exp=1.018822, PF=1.087, DD=0.91%, Sharpe=0.881
  // Net change vs s10_optimized at 150 candles: +378.70 first searched year, -197.24 second,
  // +181.46 combined, -806.61 historical.
  // Costs: 795.06215 combined search, 216.56122 historical.
  val s10_optimized_v19 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 79, phase = -6, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 36,
        stdDevMultiplier = 2.9
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 28, smoothingType = ValueTransformation.SMA(length = 44)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 32)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 5),
        upperBoundary = 68.0,
        lowerBoundary = 44.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 11))
    ),
    rules = s10OptimizedRules(atrStop = 12.0)
  )

  // Final rank 1 from ga-optimisation-2026-12-06-1523-s10_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.950658 and absolute validation fitness 0.009301. First seen in generation 148. Validation recorded 5 constraint
  // breaches.
  // Fitness changed by +0.435230 on search and +0.009301 on validation versus the target. Changes versus s10 were +0.323779 and +0.009301.
  // Selection versus s10_optimized: net +532.29 (required 120.00), drawdown -0.77 pp, winning months 3/4, cost-stressed net difference
  // +543.63.
  // Rejection reasons: absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5331.95425, closed=760, forced=3, win=70.79%, exp=7.015729, PF=1.735, DD=0.49%, Sharpe=3.388
  // historical 2025-12..2026-06: net=705.05982, closed=205, forced=2, win=61.95%, exp=3.439316, PF=1.256, DD=1.16%, Sharpe=2.234
  // Net change vs s10_optimized at 150 candles: +706.52 first searched year, +0.64 second,
  // +707.16 combined, -319.58 historical.
  // Costs: 743.59355 combined search, 207.39703 historical.
  val s10_optimized_v20 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 74, phase = 15, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 32),
        stdDevLength = 34,
        stdDevMultiplier = 2.7
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 51)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 9)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 35.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s10OptimizedRules(atrStop = 9.0)
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1523-s10_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.053198 and absolute validation fitness 0.000000. First seen in generation 147. Validation recorded 8 constraint
  // breaches.
  // Fitness changed by +0.537769 on search and +0.000000 on validation versus the target. Changes versus s10 were +0.426319 and +0.000000.
  // Selection versus s10_optimized: net +411.09 (required 120.00), drawdown -0.60 pp, winning months 3/4, cost-stressed net difference
  // +422.93.
  // Rejection reasons: absolute-fitness, positive-net-profit, stressed-net-profit, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5647.55043, closed=757, forced=3, win=70.28%, exp=7.460437, PF=1.769, DD=0.60%, Sharpe=3.660
  // historical 2025-12..2026-06: net=1085.17174, closed=203, forced=2, win=64.53%, exp=5.345674, PF=1.421, DD=1.07%, Sharpe=3.942
  // Net change vs s10_optimized at 150 candles: +919.49 first searched year, +103.26 second,
  // +1022.76 combined, +60.53 historical.
  // Costs: 741.42796 combined search, 205.67445 historical.
  val s10_optimized_v21 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 77, phase = 66, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 32),
        stdDevLength = 34,
        stdDevMultiplier = 2.7
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 49)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 10)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 34.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 12))
    ),
    rules = s10OptimizedRules(atrStop = 8.5)
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-06-1624-s10_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.006264 and absolute validation fitness 0.000000. First seen in generation 148. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.490835 on search and +0.000000 on validation versus the target. Changes versus s10 were +0.379385 and +0.000000.
  // Selection versus s10_optimized: net +79.81 (required 120.00), drawdown -0.57 pp, winning months 2/4, cost-stressed net difference
  // +95.44.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5969.45346, closed=761, forced=2, win=68.59%, exp=7.844223, PF=1.808, DD=0.68%, Sharpe=4.415
  // historical 2025-12..2026-06: net=469.19358, closed=190, forced=2, win=64.74%, exp=2.469440, PF=1.172, DD=1.33%, Sharpe=0.775
  // Net change vs s10_optimized at 150 candles: +1021.11 first searched year, +323.54 second,
  // +1344.66 combined, -555.44 historical.
  // Costs: 739.77046 combined search, 192.60761 historical.
  val s10_optimized_v22 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 83, phase = -43, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 36,
        stdDevMultiplier = 2.9
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 14, smoothingType = ValueTransformation.SMA(length = 37)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 45)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 46.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 9))
    ),
    rules = s10OptimizedRules(atrStop = 14.0)
  )

  // Final rank 1 and best all-fold search fitness from ga-optimisation-2026-12-06-1553-s10_optimized_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.928617 and absolute validation fitness 0.000000. First seen in generation 39. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.413188 on search and +0.000000 on validation versus the target. Changes versus s10 were +0.301738 and +0.000000.
  // Selection versus s10_optimized: net +77.82 (required 120.00), drawdown +0.05 pp, winning months 3/4, cost-stressed net difference
  // +81.81.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, worst-month, stressed-net-profit, stressed-net-improvement,
  // absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6547.08187, closed=798, forced=6, win=71.43%, exp=8.204363, PF=1.696, DD=0.62%, Sharpe=3.416
  // historical 2025-12..2026-06: net=691.53326, closed=214, forced=2, win=67.29%, exp=3.231464, PF=1.221, DD=2.30%, Sharpe=1.312
  // Net change vs s10_optimized at 150 candles: +1405.29 first searched year, +517.00 second,
  // +1922.29 combined, -333.10 historical.
  // Costs: 777.07572 combined search, 214.86340 historical.
  val s10_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 76, phase = 31, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 42,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 20, smoothingType = ValueTransformation.SMA(length = 54)),
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 11)
      ),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 8),
        upperBoundary = 68.0,
        lowerBoundary = 36.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 7))
    ),
    rules = s10OptimizedRules(atrStop = 8.5)
  )

  // SCGA-optimized params for the previous s1_v2_optimized (rules unchanged); retained research candidate.
  // Replaces the previous definition at the user's request on 2026-10-11; originally named s1_v2_optimized_v10.
  // The replaced definition and all batch comparisons are archived in docs/ga-promotions-2026-10-11.md.
  // BASE RETAINED; no approved upgrade. Objective Current/search-objective-v1; policy trial-v1 (research settings).
  // scga-optimisation-2026-10-10-0833-s1_v2_optimized_scga_explore.md (highest all-fold fitness; shuffle=true).
  // All-fold search score 1.018380; absolute validation score 0.000000; first seen=143.
  // Fitness deltas vs the report's original target: search +0.109947; validation +0.000000 (rounded report scores).
  // Reported baseline matches: none; catalogue matches: none.
  // Selection net -931.63087 vs original target -403.22198; improvement -528.40889 vs H=120.00000; DD increase 0.33760909 pp;
  // winning months 1/4; fixed-trade stressed net -1049.54981; improvement -528.39134.
  // Rejected: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month,
  // stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // Exact breaches, fold comparisons and all source evidence: docs/ga-promotions-2026-10-11.md.
  // searched 2023-07..2025-07: net=10886.76522, closed=1384, forced=11, win=50.22%, exp=7.866160, PF=1.533, DD=0.79%, Sharpe=3.190,
  // gross=12248.63028, costs=1361.86506
  // historical 2025-12..2026-06: net=2383.96524, closed=404, forced=6, win=50.25%, exp=5.900904, PF=1.380, DD=1.28%, Sharpe=4.061,
  // gross=2790.59556, costs=406.63032
  // Historical period reused for development and promotion; continuous results do not change the recorded rejection.
  val s1_v2_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 16, phase = -6, power = 8),
        line2Transformation = ValueTransformation.JMA(length = 10, phase = 24, power = 10)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 90.0,
        lowerBoundary = 14.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 47)),
      Indicator.VolatilityRegimeDetection(atrLength = 32, smoothingType = ValueTransformation.SMA(length = 23))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.upwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.MomentumIs(Direction.Upward),
            Rule.Condition.Not(Rule.Condition.momentumIsInOverbought)
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.downwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.MomentumIs(Direction.Downward),
            Rule.Condition.Not(Rule.Condition.momentumIsInOversold)
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // SCGA-optimized indicator parameters (rules unchanged) for s1_v2_optimized (shuffle=true).
  // Highest all-fold search fitness from scga-optimisation-2026-10-24-2139-s1_v2_optimized_scga_explore.md.
  // Retained as s1_v2_optimized_v2 at the user's request on 2026-10-29; originally s1_v2_optimized_v19.
  // BASE RETAINED under trial-v1 (recorded research settings); the user selection does not change that decision.
  // Current/search-objective-v1: search 1.120312; absolute selection 0.000000; first seen generation 81.
  // Selection net improvement 198.7976450605812079175596621224587; required 120.0000.
  // Rejected: absolute-fitness, positive-net-profit, winning-months, worst-month, stressed-net-profit, absolute-constraint.
  // Full selection evidence and baseline comparisons: docs/ga-promotions-2026-10-29.md.
  // searched 2023-07..2025-07: net=10016.43542, closed=1496, forced=11, win=50.80%, exp=6.695478, PF=1.452, DD=0.98%, Sharpe=4.182
  // gross=11490.98656, costs=1474.55114; s1_v2_optimized net=10886.76522.
  // historical 2025-12..2026-06 (reused for s10_v2 development): net=2236.13410, closed=431, forced=6, win=49.42%, exp=5.188246, PF=1.338, DD=1.42%, Sharpe=1.959
  // gross=2667.21221, costs=431.07811; s1_v2_optimized net=2383.96524.
  val s1_v2_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 9, phase = -96, power = 7),
        line2Transformation = ValueTransformation.JMA(length = 7, phase = 45, power = 8)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 14),
        upperBoundary = 94.0,
        lowerBoundary = 24.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 50)),
      Indicator.VolatilityRegimeDetection(atrLength = 15, smoothingType = ValueTransformation.SMA(length = 35))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.upwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.MomentumIs(Direction.Upward),
            Rule.Condition.Not(Rule.Condition.momentumIsInOverbought)
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.downwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.MomentumIs(Direction.Downward),
            Rule.Condition.Not(Rule.Condition.momentumIsInOversold)
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // Final rank 1 from scga-optimisation-2026-12-07-0026-s1_v2_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.644640 and absolute validation fitness 1.404294. First seen in generation 150. Validation recorded no constraint
  // breaches.
  // Fitness changed by +0.607734 on search and +0.944193 on validation versus the target. Changes versus s1_v2_optimized_v2 were +0.523218
  // and +1.330203.
  // Selection versus s1_v2_optimized: net -173.25 (required 120.00), drawdown -1.18 pp, winning months 2/4, cost-stressed net difference
  // -159.60.
  // Rejection reasons: net-improvement, winning-months, worst-month, stressed-net-improvement.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3347.26720, closed=795, forced=2, win=70.57%, exp=4.210399, PF=1.486, DD=0.68%, Sharpe=2.481
  // historical 2025-12..2026-06: net=-242.16954, closed=256, forced=2, win=65.63%, exp=-0.945975, PF=0.921, DD=1.69%, Sharpe=-0.588
  // Net change vs s1_v2_optimized at 150 candles: +2326.62 first searched year, -980.89 second,
  // +1345.73 combined, +1090.50 historical.
  // Costs: 776.57422 combined search, 261.40631 historical.
  val s1_v2_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 26, phase = -26, power = 7),
        line2Transformation = ValueTransformation.JMA(length = 8, phase = -35, power = 3)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 63.0,
        lowerBoundary = 41.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 43)),
      Indicator.VolatilityRegimeDetection(atrLength = 18, smoothingType = ValueTransformation.SMA(length = 56))
    ),
    rules = s1_v2_optimized.rules
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-07-0026-s1_v2_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.013912 and absolute validation fitness 0.000000. First seen in generation 133. Validation recorded 6 constraint
  // breaches.
  // Fitness changed by +0.977006 on search and -0.460102 on validation versus the target. Changes versus s1_v2_optimized_v2 were +0.892490
  // and -0.074092.
  // Selection versus s1_v2_optimized: net -1190.53 (required 120.00), drawdown -0.55 pp, winning months 1/4, cost-stressed net difference
  // -1184.48.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5250.46225, closed=853, forced=4, win=66.35%, exp=6.155290, PF=1.589, DD=0.72%, Sharpe=4.780
  // historical 2025-12..2026-06: net=1122.95390, closed=279, forced=2, win=62.72%, exp=4.024924, PF=1.353, DD=1.32%, Sharpe=1.895
  // Net change vs s1_v2_optimized at 150 candles: +3390.73 first searched year, -141.80 second,
  // +3248.92 combined, +2455.63 historical.
  // Costs: 838.62315 combined search, 281.28812 historical.
  val s1_v2_optimized_v24 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 20, phase = -7, power = 5),
        line2Transformation = ValueTransformation.JMA(length = 5, phase = 53, power = 2)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 14),
        upperBoundary = 68.0,
        lowerBoundary = 39.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 35)),
      Indicator.VolatilityRegimeDetection(atrLength = 20, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s1_v2_optimized.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-2357-s1_v2_optimized_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.494497 and absolute validation fitness 0.000000. First seen in generation 107. Validation recorded 8 constraint
  // breaches.
  // Fitness changed by +0.457591 on search and -0.460102 on validation versus the target. Changes versus s1_v2_optimized_v2 were +0.373074
  // and -0.074092.
  // Selection versus s1_v2_optimized: net -1156.58 (required 120.00), drawdown +0.22 pp, winning months 0/4, cost-stressed net difference
  // -1153.48.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=7852.55259, closed=1174, forced=9, win=45.40%, exp=6.688716, PF=1.425, DD=1.84%, Sharpe=1.911
  // historical 2025-12..2026-06: net=-333.35282, closed=308, forced=6, win=43.18%, exp=-1.082314, PF=0.947, DD=2.80%, Sharpe=-0.383
  // Net change vs s1_v2_optimized at 150 candles: +2138.44 first searched year, +3712.57 second,
  // +5851.01 combined, +999.32 historical.
  // Costs: 1148.67500 combined search, 309.54186 historical.
  val s1_v2_optimized_v25 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 10, phase = -84, power = 7),
        line2Transformation = ValueTransformation.JMA(length = 6, phase = 20, power = 7)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 12),
        upperBoundary = 85.0,
        lowerBoundary = 23.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 44)),
      Indicator.VolatilityRegimeDetection(atrLength = 26, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s1_v2_optimized.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-2329-s1_v2_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.489375 and absolute validation fitness 0.000000. First seen in generation 120. Validation recorded 5 constraint
  // breaches.
  // Fitness changed by +0.452469 on search and -0.460102 on validation versus the target. Changes versus s1_v2_optimized_v2 were +0.367953
  // and -0.074092.
  // Selection versus s1_v2_optimized: net -1007.58 (required 120.00), drawdown +0.04 pp, winning months 0/4, cost-stressed net difference
  // -1006.11.
  // Rejection reasons: absolute-fitness, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-net-improvement,
  // absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=7615.63917, closed=1158, forced=9, win=44.82%, exp=6.576545, PF=1.401, DD=1.63%, Sharpe=1.939
  // historical 2025-12..2026-06: net=-918.19023, closed=295, forced=6, win=42.71%, exp=-3.112509, PF=0.862, DD=3.30%, Sharpe=-0.893
  // Net change vs s1_v2_optimized at 150 candles: +1993.12 first searched year, +3620.98 second,
  // +5614.10 combined, +414.48 historical.
  // Costs: 1137.51418 combined search, 296.18019 historical.
  val s1_v2_optimized_v26 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 10, phase = -82, power = 7),
        line2Transformation = ValueTransformation.JMA(length = 6, phase = 17, power = 7)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 17),
        upperBoundary = 81.0,
        lowerBoundary = 26.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 44)),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 54))
    ),
    rules = s1_v2_optimized.rules
  )

  // GA-optimized indicator params for s2, which is no longer in this catalogue (rules unchanged). Champion from
  // ga-optimisation-2026-08-03-1755-s2.md (training 2.047228 -> validation 0.063279).
  // BREACHES 3 constraint(s) on validation data:
  //   - pair-month profit factor is 1.224584358662623739024413542690434, required >= 1.3
  //   - profit factor is 1.08474, required >= 1.2
  //   - profitable datasets is 0.333, required >= 0.667
  // Measured as a lineage reference. Survives 2023-07..2024-06 but holdout net (796) is dominated by s2_optimized (2713).
  // searched 2023-07..2025-07: net=5894.88045, closed=1124, forced=6, win=69.84%, exp=5.244556, PF=1.362, DD=1.13%, Sharpe=1.774
  // holdout 2025-12..2026-06:  net=796.16752, closed=319, forced=2, win=70.22%, exp=2.495823, PF=1.156, DD=1.34%, Sharpe=1.017
  val s2_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 38, phase = -41, power = 1),
        line2Transformation = ValueTransformation.JMA(length = 23, phase = 33, power = 6)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 16),
        upperBoundary = 59.0,
        lowerBoundary = 13.0
      ),
      Indicator.VolatilityRegimeDetection(
        atrLength = 9,
        smoothingType = ValueTransformation.SMA(length = 7)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.upwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.Not(Rule.Condition.momentumIsInOverbought)
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.downwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.Not(Rule.Condition.momentumIsInOversold)
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // GA-optimized indicator params for the previous s4_optimized_v2 (rules unchanged; shuffle=true). Highest all-fold fitness reference from
  // ga-optimisation-2026-10-05-0110-s4_optimized_v2_ga_explore.md
  // training 0.567081 -> validation 0.000000, retaining 0.0%; first searched generation 64.
  // Absent from final shortlist; validation is a diagnostic replay, not a selection verdict.
  // Retained alongside its base after user review on 2026-10-06; the other 40 batch additions were removed.
  // Replaces the previous s4_optimized_v2 at the user's request on 2026-10-11; originally named s4_optimized_v7.
  // The replaced definition is archived in docs/ga-promotions-2026-10-06.md; optimiser rounds use this replacement.
  // Retained research candidate, not a selected champion.
  // BREACHES 7 constraint(s) on validation data:
  //   - net profit is -149.2100338999267940774721635848769, required > 0
  //   - expectancy is -1.22303306, required > 0
  //   - most concentrated pair's best month is 1.000, required <= 0.755 (0.700 scaled to 4 periods)
  //   - pair-month profit factor is 0.7827856556808065176618196805890967, required >= 1.3
  //   - profit factor is 0.90155, required >= 1.2
  //   - costs as a share of gross profit is 1.000, required <= 0.400
  //   - profitable datasets is 0.500, required >= 0.667
  // Validation fold vs target: net=+76.58405; closed=+1; forced=-1; costs=+0.99230; portfolio drawdown=-0.00 percentage points; constraint breaches=8 -> 7.
  // Candidate vs target, all-fold training fitness: +0.003745 (+0.66%).
  // Candidate vs target, validation fitness: +0.000000 (n/a (baseline is zero)).
  // Candidate vs strongest seed on training (s4_optimized_v1): +0.161473 (+39.81%).
  // Candidate vs strongest seed on validation (s4_optimized_v1): +0.000000 (n/a (baseline is zero)).
  // Continuous measurements and full report comparisons: docs/ga-promotions-2026-10-06.md.
  // searched 2023-07..2025-07: net=3645.35433, closed=611, forced=2, win=71.03%, exp=5.966210, PF=1.565, DD=0.37%, Sharpe=2.528
  // gross=4243.39033, costs=598.03600; previous base s4_optimized_v2 net=3708.07348.
  // historical 2025-12..2026-06 (reused for s10_v2 development): net=1119.60856, closed=167, forced=3, win=71.86%, exp=6.704243, PF=1.666, DD=0.81%, Sharpe=2.015
  // gross=1284.47820, costs=164.86964; previous base s4_optimized_v2 net=990.17144.
  val s4_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 49, phase = -62, power = 1)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 28), atrLength = 21, atrMultiplier = 2.5),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 28, smoothingType = ValueTransformation.SMA(length = 48))
    ),
    rules = s4OptimizedRules(trendAge = 1.hour)
  )

  private def s4OptimizedRules(trendAge: FiniteDuration): TradeStrategy = TradeStrategy(
    openRules = List(
      Rule(
        action = TradeAction.OpenLong,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.trendIsUpward,
          Rule.Condition.TrendActiveFor(trendAge),
          Rule.Condition.volatilityIsLow,                   // Squeeze
          Rule.Condition.UpperBandCrossed(Direction.Upward) // Breakout
        )
      ),
      Rule(
        action = TradeAction.OpenShort,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.trendIsDownward,
          Rule.Condition.TrendActiveFor(trendAge),
          Rule.Condition.volatilityIsLow,
          Rule.Condition.LowerBandCrossed(Direction.Downward)
        )
      )
    ),
    closeRules = List(
      Rule(
        action = TradeAction.ClosePosition,
        conditions = Rule.Condition.anyOf(
          Rule.Condition.TrendChangedTo(Direction.Downward),
          Rule.Condition.TrendChangedTo(Direction.Upward),
          Rule.Condition.allOf(
            Rule.Condition.positionIsBuy,
            Rule.Condition.momentumEnteredOverbought
          ),
          Rule.Condition.allOf(
            Rule.Condition.positionIsSell,
            Rule.Condition.momentumEnteredOversold
          )
        )
      )
    )
  )

  // GA-optimized indicator params for s5_optimized, which is no longer in this catalogue (rules unchanged). Champion from
  // ga-optimisation-2026-08-25-2011-s5_optimized.md (training 0.387064 -> validation 0.106525, retaining 27.5%).
  // The only s5 champion of the 2026-08-25/26 batch: the shuffled twin
  // (ga-optimisation-2026-08-26-0747-s5_optimized_shuffle.md) had no finalist score above zero on validation and selected nothing.
  // BREACHES 5 constraint(s) on validation data:
  //   - closed trades is 97, required >= 120 (5 per pair-month over 4 months x 6 pairs)
  //   - profitable pair-months is 0.519, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.738 (0.700 scaled to 5 periods)
  //   - pair-month profit factor is 1.229396636418566559057141030972838, required >= 1.3
  //   - profit factor is 1.13760, required >= 1.2
  // The best champion this batch produced, and on the holdout the best profit factor (2.079) and Sharpe (4.131) in the catalogue, at a
  // 0.49% drawdown. Beat the s5_optimized it came from on both corpora — 4222 vs 3089 in sample, 1607 vs 705 out — and its holdout PF is
  // higher than its in-sample PF. It kept its `_v2` suffix when that base was deleted; later candidates remain alongside it for comparison.
  // Its GA fitness said none of this: 0.106525 on validation with five breached constraints, ninth of the fourteen champions measured. The
  // previous batch's s5 champion taught the same lesson from the same base, which makes this the s5 family's pattern rather than one fluke.
  // searched 2023-07..2024-06: net=1406.10234, closed=272, forced=3, win=62.13%, exp=5.169494, PF=1.417, DD=0.69%, Sharpe=1.743
  // searched 2023-07..2025-07: net=4221.68925, closed=528, forced=4, win=67.05%, exp=7.995624, PF=1.721, DD=0.35%, Sharpe=3.063
  // holdout 2025-12..2026-06:  net=1607.43953, closed=149, forced=0, win=70.47%, exp=10.788185, PF=2.079, DD=0.49%, Sharpe=4.131
  val s5_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 50, phase = -6, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(
        atrLength = 28,
        smoothingType = ValueTransformation.SMA(length = 63)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 11),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      ),
      Indicator.ValueTracking(
        role = ValueRole.Momentum,
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 8)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // 1. Breakout Entry (Trend Following)
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,                   // Squeeze
                Rule.Condition.UpperBandCrossed(Direction.Upward) // Bollinger Breakout
              ),
              // 2. Reversion Entry (Counter Trend / Deep Pullback)
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),   // Price Re-enters Channel
                Rule.Condition.MomentumEntered(MomentumZone.Neutral) // Momentum turns up
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // 1. Breakout Entry
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              // 2. Reversion Entry
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward), // Price Re-enters Channel
                Rule.Condition.MomentumEntered(MomentumZone.Neutral) // Momentum turns down
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.TrendChangedTo(Direction.Downward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.TrendChangedTo(Direction.Upward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // S6: Bollinger re-entry and squeeze breakout, banked at the opposite momentum extreme.
  //
  // Two ways in, sharing one exit. The breakout leg is s5's: with the slow JMA trend up and ATR below its own average, a close
  // through the upper band is a squeeze resolving in the trend's direction. The reversion leg is the earner: price that has been
  // outside the lower band closing back inside it, while RSX is turning up, is an overextension being given up. Both are exited the
  // same way, when RSX crosses into the zone opposite the position - the only exit here, and the one the profit comes from.
  //
  // Three departures from s5_optimized_v2, each measured on its own. Figures are searched-corpus net with the two years scored
  // separately and summed, at trend 80 / ATR 20 / SMA 50 / mult 2.6 / RSX 11 66-30 and the trend exit still in place, which scores
  // 6287, unless another basis is named:
  //   - the reversion leg asks momentum to be turning (a state) rather than to have just left an extreme zone (an event). s5 needs
  //     the band crossing and the zone change on the same bar, and that coincidence, not the idea, is what holds it to 342 trades
  //     over the 24 months. Loosening it is worth +1613 (4347 -> 5960, measured on s5's own ATR 28 / SMA 63). On s5's parameters the
  //     reversion leg alone earns 2779 of its 4222 and the breakout leg alone 1050, so the reversion leg is the bulk of the strategy.
  //   - no exit on the trend reversing against the position. It was cutting winners: removing it is worth +824 (6287 -> 7111) on 109
  //     fewer trades, and +664 at the trend 90 finally chosen (6698 -> 7362). Removing the momentum exit instead costs 4255
  //     (6287 -> 2032), and dropping the squeeze from the breakout leg costs 5481 (6287 -> 806). Those two carry the strategy.
  //   - a slower trend (JMA 90 rather than 50) and a slower squeeze (ATR 20 against SMA 50 rather than 28/63). Both sit on smooth
  //     ridges rather than spikes: trend lengths 70, 80, 85, 95, 100 and 110 all return between 6289 and 7269.
  //
  // Chosen by coarse grid on the two searched years scored SEPARATELY, requiring both to be profitable - see the docstring's note on
  // the 2023-24 year, which most of this file loses money in. Four other vals clear that bar (s5_optimized_v2, s2_optimized_v2,
  // s12_optimized and s12); s6 earns more in sample than any of them, and more than anything else here. It does NOT lead on the holdout:
  // read the caveat below before putting it on an account.
  //
  // Not GA-optimized, hence no _optimized suffix and no report to link to. A 27-point one-at-a-time perturbation sweep around the
  // chosen parameters (trend length, band length, deviation length, band multiplier, RSX length, and the squeeze pair) left every
  // variant profitable in both searched years, in a band of 3863 to 7269 in-sample net. The band multiplier is the one sensitive
  // parameter: 2.6 earns 7362, 2.5 earns 4635 and 2.4 earns 3863, mostly by collapsing the second year. Treat 2.6 as fitted and the
  // rest as structural.
  //
  // CAVEAT, and the reason this val is not a straight upgrade on s2_optimized_v3: it earns far less out of sample than in. Per month
  // it makes 307 in sample against 74 across the validation fold and the holdout, while s2_optimized moves the other way, 243 in
  // sample against 345 out. Its profit factor stays above 1 in all four periods (1.69, 1.64, 1.11, 1.16), so it does not break out of
  // sample, it just earns thinly there - and the searched years are exactly the data it was chosen on. What it demonstrates is that
  // the 2023-24 year is survivable, not that this is the strongest forward bet in the file.
  // searched 2023-07..2024-06: net=3844.43000, closed=346, forced=5, win=70.23%, exp=11.111069, PF=1.693, DD=1.16%, Sharpe=2.864
  // searched 2023-07..2025-07: net=7362.30479, closed=674, forced=9, win=70.03%, exp=10.923301, PF=1.667, DD=0.59%, Sharpe=2.565
  // holdout 2025-12..2026-06:  net=559.56308, closed=176, forced=2, win=65.91%, exp=3.179336, PF=1.163, DD=1.26%, Sharpe=0.869
  val s6 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      // Regime: the slow trend the breakout leg has to agree with.
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 90, phase = -6, power = 1)
      ),
      // The channel both entry legs read, as a breakout through it or a re-entry back into it.
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      // Squeeze: gates the breakout leg only. Removing it from that leg costs 6500 in sample.
      Indicator.VolatilityRegimeDetection(
        atrLength = 20,
        smoothingType = ValueTransformation.SMA(length = 50)
      ),
      // Drives the momentum zone, and so the exit.
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 11),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      ),
      // MomentumIs compares successive readings from this tracker. RSX lengths 5, 8 and 12 agree on direction
      // bar to bar and score identically.
      Indicator.ValueTracking(
        role = ValueRole.Momentum,
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 8)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // Squeeze resolving upward with the trend.
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.UpperBandCrossed(Direction.Upward)
              ),
              // Price back inside the channel from below, momentum turning up.
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),
                Rule.Condition.MomentumIs(Direction.Upward)
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward),
                Rule.Condition.MomentumIs(Direction.Downward)
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // S13: CMF-confirmed Bollinger re-entry and trend-aligned squeeze breakout, exited at an RSX extreme.
  // Requires meaningful volume data. Rules inherited from the original s13; no price stop or time cap.
  // GA-optimized indicator params for the original s13 (rules unchanged). Top #1 and training fitness leader from
  // ga-optimisation-2026-09-25-0756-s13_ga_explore.md
  // training 0.956071 -> validation 0.000000, retaining 0.0%, shuffled GA.
  // Final shortlist rank 1; training rank 1.
  // NOTHING SELECTED: no finalist scored above zero on data it was never searched against.
  // Retained for reference despite failing the validation fitness gate.
  // BREACHES 10 constraint(s) on validation data:
  //   - closed trades is 102, required >= 120 (5 per pair-month over 4 months x 6 pairs)
  //   - net profit is -175.2964907010058180098455654752162, required > 0
  //   - expectancy is -1.71859305, required > 0
  //   - median period profit is -144.089239441006290771291370327625, required > 0
  //   - profitable pair-months is 0.542, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.755 (0.700 scaled to 4 periods)
  //   - pair-month profit factor is 0.7688778092684613674372722966129509, required >= 1.3
  //   - profit factor is 0.88900, required >= 1.2
  //   - costs as a share of gross profit is 1.000, required <= 0.400
  //   - profitable datasets is 0.333, required >= 0.667
  // Promoted from s13_optimized_v5 into s13 after user review on 2026-09-28.
  // Optimiser rounds now start from these parameters. The original s13 definition and history are archived
  // in docs/ga-promotions-2026-09-28.md. Selection reused the historical period; this is not independent validation.
  // Historical net is lower than the original s13: 655.02388 vs 685.30228.
  // Searched net moves the other way: 7077.95462 vs 5951.97849 for the original base.
  // searched 2023-07..2025-07: net=7077.95462, closed=602, forced=2, win=72.76%, exp=11.757400, PF=2.170, DD=0.49%, Sharpe=3.985
  // historical 2025-12..2026-06: net=655.02388, closed=152, forced=2, win=66.45%, exp=4.309368, PF=1.275, DD=1.38%, Sharpe=1.268
  val s13 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 79, phase = -5, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 36),
        stdDevLength = 36,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 20, smoothingType = ValueTransformation.SMA(length = 61)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 8),
        upperBoundary = 68.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 20))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // Squeeze resolving upward with the trend.
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.MomentumIs(Direction.Upward),
                Rule.Condition.UpperBandCrossed(Direction.Upward)
              ),
              // Price back inside the channel from below, CMF rising.
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),
                Rule.Condition.MomentumIs(Direction.Upward)
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.MomentumIs(Direction.Downward),
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward),
                Rule.Condition.MomentumIs(Direction.Downward)
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // GA-optimized indicator parameters for s13 (shuffle=false).
  // Top #1 and highest all-fold search fitness from ga-optimisation-2026-10-20-0129-s13_ga_refine.md.
  // Replaces s13_optimized at the user's request on 2026-10-21; previously named s13_optimized_v12.
  // Diagnostic-only reference; the report retained its base under trial-v1 (recorded research settings).
  // The replaced definition and original batch names are archived in docs/ga-promotions-2026-10-20.md.
  // Current/search-objective-v1: search 1.127406; absolute selection 0.000000; first seen generation 129.
  // Selection net improvement -37.6239286868790467548260472139049; required 120.0000.
  // Rejected: absolute-fitness, positive-net-profit, net-improvement, worst-month, stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // searched 2023-07..2025-07: net=5617.24234, closed=765, forced=3, win=67.58%, exp=7.342800, PF=1.803, DD=0.47%, Sharpe=4.286
  // gross=6364.41989, costs=747.17755; s13 net=7216.75462.
  // historical 2025-12..2026-06 (reused for s10_v2 development): net=1688.48296, closed=216, forced=2, win=71.76%, exp=7.817051, PF=1.825, DD=1.64%, Sharpe=2.614
  // gross=1904.01235, costs=215.52939; s13 net=578.42388.
  val s13_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 76, phase = -30, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 38),
        stdDevLength = 43,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 27, smoothingType = ValueTransformation.SMA(length = 37)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 6),
        upperBoundary = 63.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 25))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // Squeeze resolving upward with the trend.
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.MomentumIs(Direction.Upward),
                Rule.Condition.UpperBandCrossed(Direction.Upward)
              ),
              // Price back inside the channel from below, CMF rising.
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),
                Rule.Condition.MomentumIs(Direction.Upward)
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.MomentumIs(Direction.Downward),
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward),
                Rule.Condition.MomentumIs(Direction.Downward)
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // Final rank 1 from scga-optimisation-2026-12-06-2302-s13_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.995161 and absolute validation fitness 0.120594. First seen in generation 150. Validation recorded 3 constraint
  // breaches.
  // Fitness changed by +0.398133 on search and +0.120594 on validation versus the target. Changes versus s13_optimized were +0.194012 and
  // +0.120594.
  // Selection versus s13: net +168.01 (required 120.00), drawdown -0.64 pp, winning months 2/4, cost-stressed net difference +148.73.
  // Rejection reasons: winning-months, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5665.67817, closed=797, forced=1, win=66.63%, exp=7.108756, PF=1.767, DD=0.58%, Sharpe=3.295
  // historical 2025-12..2026-06: net=708.87084, closed=215, forced=2, win=61.86%, exp=3.297074, PF=1.277, DD=1.06%, Sharpe=1.905
  // Net change vs s13 at 150 candles: -67.28 first searched year, -599.89 second,
  // -667.17 combined, +334.59 historical.
  // Costs: 776.42564 combined search, 217.79696 historical.
  val s13_optimized_v21 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 57, phase = 33, power = 4)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 45),
        stdDevLength = 34,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 9, smoothingType = ValueTransformation.SMA(length = 21)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 14),
        upperBoundary = 51.0,
        lowerBoundary = 47.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 40))
    ),
    rules = s13.rules
  )

  // Final rank 1 from ga-optimisation-2026-12-06-2234-s13_ga_explore.md (GA, shuffle=true).
  // Search fitness 1.014161 and absolute validation fitness 0.001599. First seen in generation 131. Validation recorded 7 constraint
  // breaches.
  // Fitness changed by +0.417133 on search and +0.001599 on validation versus the target. Changes versus s13_optimized were +0.213012 and
  // +0.001599.
  // Selection versus s13: net -7.18 (required 120.00), drawdown -0.97 pp, winning months 3/4, cost-stressed net difference -13.64.
  // Rejection reasons: net-improvement, worst-month, stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5414.58053, closed=721, forced=4, win=67.68%, exp=7.509820, PF=1.856, DD=0.47%, Sharpe=3.290
  // historical 2025-12..2026-06: net=232.41568, closed=213, forced=2, win=65.26%, exp=1.091153, PF=1.081, DD=1.79%, Sharpe=0.315
  // Net change vs s13 at 150 candles: -828.57 first searched year, -89.70 second,
  // -918.27 combined, -141.87 historical.
  // Costs: 703.78896 combined search, 213.52447 historical.
  val s13_optimized_v22 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 66, phase = 52, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 44),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 35, smoothingType = ValueTransformation.SMA(length = 50)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 6),
        upperBoundary = 63.0,
        lowerBoundary = 30.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 25))
    ),
    rules = s13.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-2234-s13_ga_explore.md (GA, shuffle=true).
  // Search fitness 1.043878 and absolute validation fitness 0.000510. First seen in generation 132. Validation recorded 7 constraint
  // breaches.
  // Fitness changed by +0.446851 on search and +0.000510 on validation versus the target. Changes versus s13_optimized were +0.242729 and
  // +0.000510.
  // Selection versus s13: net -27.68 (required 120.00), drawdown -1.10 pp, winning months 3/4, cost-stressed net difference -33.64.
  // Rejection reasons: net-improvement, worst-month, stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5533.85595, closed=727, forced=4, win=67.54%, exp=7.611906, PF=1.880, DD=0.45%, Sharpe=3.557
  // historical 2025-12..2026-06: net=179.89074, closed=215, forced=2, win=64.65%, exp=0.836701, PF=1.063, DD=1.95%, Sharpe=0.252
  // Net change vs s13 at 150 candles: -787.73 first searched year, -11.27 second,
  // -798.99 combined, -194.39 historical.
  // Costs: 710.81907 combined search, 214.98146 historical.
  val s13_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 74, phase = 37, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 45),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 35, smoothingType = ValueTransformation.SMA(length = 50)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 6),
        upperBoundary = 63.0,
        lowerBoundary = 30.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 25))
    ),
    rules = s13.rules
  )

  // Final rank 1 and best all-fold search fitness from ga-optimisation-2026-12-06-2207-s13_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.152426 and absolute validation fitness 0.000000. First seen in generation 131. Validation recorded 10 constraint
  // breaches.
  // Fitness changed by +0.555398 on search and +0.000000 on validation versus the target. Changes versus s13_optimized were +0.351277 and
  // +0.000000.
  // Selection versus s13: net -287.38 (required 120.00), drawdown -0.76 pp, winning months 2/4, cost-stressed net difference -295.80.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5988.17277, closed=743, forced=4, win=68.37%, exp=8.059452, PF=1.921, DD=0.40%, Sharpe=3.825
  // historical 2025-12..2026-06: net=392.26390, closed=225, forced=2, win=64.00%, exp=1.743395, PF=1.144, DD=1.71%, Sharpe=0.599
  // Net change vs s13 at 150 candles: -706.73 first searched year, +362.05 second,
  // -344.67 combined, +17.98 historical.
  // Costs: 726.59153 combined search, 225.19566 historical.
  val s13_optimized_v24 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 63, phase = -6, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 45),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 35, smoothingType = ValueTransformation.SMA(length = 76)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 6),
        upperBoundary = 66.0,
        lowerBoundary = 31.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 25))
    ),
    rules = s13.rules
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-06-2302-s13_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.082862 and absolute validation fitness 0.000000. First seen in generation 108. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.485834 on search and +0.000000 on validation versus the target. Changes versus s13_optimized were +0.281712 and
  // +0.000000.
  // Selection versus s13: net -729.60 (required 120.00), drawdown -0.26 pp, winning months 2/4, cost-stressed net difference -743.19.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6922.57773, closed=800, forced=3, win=71.38%, exp=8.653222, PF=1.952, DD=0.71%, Sharpe=4.326
  // historical 2025-12..2026-06: net=409.76611, closed=212, forced=2, win=67.93%, exp=1.932859, PF=1.150, DD=1.14%, Sharpe=0.879
  // Net change vs s13 at 150 candles: +580.76 first searched year, +8.98 second,
  // +589.73 combined, +35.48 historical.
  // Costs: 779.37570 combined search, 212.63096 historical.
  val s13_optimized_v25 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 52, phase = -3, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 44),
        stdDevLength = 33,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 12, smoothingType = ValueTransformation.SMA(length = 22)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 6),
        upperBoundary = 71.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 28))
    ),
    rules = s13.rules
  )

  // S12: CMF Trend Confirmation
  // Enter when CMF confirms trend direction — buying pressure aligns with uptrend, selling pressure with downtrend.
  // CMF threshold cross acts as the primary entry trigger; Ichimoku Kijun-Sen provides trend context.
  // Trend + low-volatility filters screen out ranging markets. Ride each position until the Ichimoku
  // trend actually reverses — no trailing stop, no time cap.
  //
  // EXIT REDESIGN: the original s12 exited on a Parabolic SAR flip (afMax=0.3, very aggressive) OR a
  // trend reversal, giving W/L 0.74 and total profit 0.06177 over majors1h. The SAR and every time-cap
  // variant tested were amputating the fat tail of winning trend trades. Exiting ONLY on a position-gated
  // Ichimoku trend reversal lifts total profit to 0.28206, W/L to 1.22355, and cuts orders 490 -> 156
  // (5 of 6 majors profitable). The Parabolic SAR indicator was consequently removed as dead weight.
  // The W/L and total-profit figures above predate the current cost and risk model and are not comparable to the metrics below.
  //
  // Earlier CMF trend-confirmation design; s13 now uses volume with channel entries and RSX exits. This val is slightly negative on the
  // historical period (net -79, PF 0.976). The former s12 variants also lost there; the replacement s12_optimized selected on
  // 2026-10-29 nets 836.86 on that reused period. See docs/ga-promotions-2026-10-29.md for the searched-year disagreement and selection rejection.
  // Included in BatchBacktester and scheduled for renewed optimisation at the user's request on 2026-10-21.
  // searched 2023-07..2025-07: net=3291.74961, closed=309, forced=9, win=48.87%, exp=10.652911, PF=1.326, DD=0.99%, Sharpe=1.225
  // holdout 2025-12..2026-06:  net=-78.88478, closed=80, forced=3, win=52.50%, exp=-0.986060, PF=0.976, DD=1.64%, Sharpe=-0.115
  val s12 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.IchimokuKijunSen(length = 26)
      ),
      // CMF is the sole momentum-zone driver (a second ThresholdCrossing would collide on the
      // single shared momentum slot — see ADX removal note below).
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 20),
        upperBoundary = 0.17,
        lowerBoundary = -0.17
      ),
      // NOTE: an ADX ThresholdCrossing was removed here. ThresholdCrossing indicators all write the
      // single shared `momentum` zone, so ADX silently overwrote/corrupted the CMF signal that the
      // rules read via momentumEntered*, and was never consumed as a filter. Trend + volatility
      // filters below already screen out ranging markets.
      Indicator.VolatilityRegimeDetection(
        atrLength = 14,
        smoothingType = ValueTransformation.SMA(length = 20)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.trendIsUpward,
            Rule.Condition.TrendActiveFor(1.hour),
            Rule.Condition.momentumEnteredOverbought, // CMF crossed above +0.17
            Rule.Condition.volatilityIsLow
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.trendIsDownward,
            Rule.Condition.TrendActiveFor(1.hour),
            Rule.Condition.momentumEnteredOversold, // CMF crossed below -0.17
            Rule.Condition.volatilityIsLow
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            // Ride the trend; exit only when the Ichimoku trend reverses against the position.
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.TrendChangedTo(Direction.Downward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.TrendChangedTo(Direction.Upward)
            )
          )
        )
      )
    )
  )

  // GA-optimized indicator and rule parameters for s12 (shuffle=true).
  // Highest all-fold search fitness from ga-optimisation-2026-10-24-2231-s12_ga_explore.md.
  // Retained as s12_optimized at the user's request on 2026-10-29; originally s12_optimized_v4.
  // BASE RETAINED under trial-v1 (recorded research settings); the user selection does not change that decision.
  // Current/search-objective-v1: search 0.216153; absolute selection 0.000000; first seen generation 38.
  // Selection net improvement 953.0270292146365086925192740122005; required 120.0000.
  // Rejected: absolute-fitness, positive-net-profit, winning-months, worst-month, stressed-net-profit, absolute-constraint.
  // Replaces the legacy s12_optimized; its definition is archived in docs/ga-promotions-2026-10-29.md.
  // Included in batch evaluation and its own optimisation rounds alongside s12.
  // Full selection evidence and baseline comparisons: docs/ga-promotions-2026-10-29.md.
  // searched 2023-07..2025-07: net=4043.93055, closed=682, forced=2, win=40.47%, exp=5.929517, PF=1.445, DD=1.44%, Sharpe=1.459
  // gross=4712.20275, costs=668.27220; s12 net=3291.74961.
  // historical 2025-12..2026-06 (reused for s10_v2 development): net=836.86488, closed=184, forced=4, win=42.39%, exp=4.548179, PF=1.269, DD=1.13%, Sharpe=1.254
  // gross=1021.45228, costs=184.58740; s12 net=-78.88478.
  val s12_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 11)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.32,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 57))
    ),
    rules = s12OptimizedRules(trendAge = 4.hours)
  )

  private def s12OptimizedRules(trendAge: FiniteDuration): TradeStrategy = TradeStrategy(
    openRules = List(
      Rule(
        action = TradeAction.OpenLong,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.trendIsUpward,
          Rule.Condition.TrendActiveFor(trendAge),
          Rule.Condition.momentumEnteredOverbought, // CMF crossed above its upper threshold
          Rule.Condition.volatilityIsLow
        )
      ),
      Rule(
        action = TradeAction.OpenShort,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.trendIsDownward,
          Rule.Condition.TrendActiveFor(trendAge),
          Rule.Condition.momentumEnteredOversold, // CMF crossed below its lower threshold
          Rule.Condition.volatilityIsLow
        )
      )
    ),
    closeRules = List(
      Rule(
        action = TradeAction.ClosePosition,
        conditions = Rule.Condition.anyOf(
          // Ride the trend; exit only when the Ichimoku trend reverses against the position.
          Rule.Condition.allOf(
            Rule.Condition.positionIsBuy,
            Rule.Condition.TrendChangedTo(Direction.Downward)
          ),
          Rule.Condition.allOf(
            Rule.Condition.positionIsSell,
            Rule.Condition.TrendChangedTo(Direction.Upward)
          )
        )
      )
    )
  )

  // Final rank 1 from ga-optimisation-2026-12-07-0053-s12_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.181715 and absolute validation fitness 0.269552. First seen in generation 93. Validation recorded 2 constraint
  // breaches.
  // Fitness changed by +0.028097 on search and +0.269552 on validation versus the target. Changes versus s12 were +0.157015 and +0.269552.
  // Selection versus s12_optimized: net +354.44 (required 120.00), drawdown +0.09 pp, winning months 3/4, cost-stressed net difference
  // +351.85.
  // Rejection reasons: worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3261.36041, closed=782, forced=4, win=39.39%, exp=4.170538, PF=1.297, DD=1.31%, Sharpe=1.275
  // historical 2025-12..2026-06: net=291.29768, closed=223, forced=4, win=37.67%, exp=1.306268, PF=1.075, DD=0.95%, Sharpe=0.717
  // Net change vs s12_optimized at 150 candles: +420.93 first searched year, -330.12 second,
  // +90.81 combined, -324.57 historical.
  // Costs: 764.62623 combined search, 223.74514 historical.
  val s12_optimized_v7 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 11)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.3,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 14, smoothingType = ValueTransformation.SMA(length = 43))
    ),
    rules = s12_optimized.rules
  )

  // Final rank 1 and best all-fold search fitness from scga-optimisation-2026-12-07-0120-s12_optimized_scga_explore.md (SCGA,
  // shuffle=true).
  // Search fitness 0.522458 and absolute validation fitness 0.000000. First seen in generation 50. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.368840 on search and +0.000000 on validation versus the target. Changes versus s12 were +0.497758 and +0.000000.
  // Selection versus s12_optimized: net -930.94 (required 120.00), drawdown +1.02 pp, winning months 1/4, cost-stressed net difference
  // -943.62.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3393.61652, closed=786, forced=5, win=44.40%, exp=4.317578, PF=1.355, DD=0.48%, Sharpe=2.461
  // historical 2025-12..2026-06: net=-52.02966, closed=281, forced=3, win=38.08%, exp=-0.185159, PF=0.988, DD=1.40%, Sharpe=-0.134
  // Net change vs s12_optimized at 150 candles: +1885.56 first searched year, -1662.49 second,
  // +223.07 combined, -667.90 historical.
  // Costs: 770.18912 combined search, 280.28259 historical.
  val s12_optimized_v8 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 9)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 33),
        upperBoundary = 0.0,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 12, smoothingType = ValueTransformation.SMA(length = 10))
    ),
    rules = s12OptimizedRules(trendAge = 2.hours)
  )

  // Final rank 1 and best all-fold search fitness from ga-optimisation-2026-12-07-0106-s12_optimized_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.308275 and absolute validation fitness 0.000000. First seen in generation 49. Validation recorded 8 constraint
  // breaches.
  // Fitness changed by +0.154657 on search and +0.000000 on validation versus the target. Changes versus s12 were +0.283575 and +0.000000.
  // Selection versus s12_optimized: net -121.05 (required 120.00), drawdown +0.09 pp, winning months 2/4, cost-stressed net difference
  // -120.82.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=2836.91789, closed=766, forced=6, win=39.30%, exp=3.703548, PF=1.260, DD=0.72%, Sharpe=1.267
  // historical 2025-12..2026-06: net=332.88793, closed=209, forced=3, win=44.02%, exp=1.592765, PF=1.096, DD=1.15%, Sharpe=0.622
  // Net change vs s12_optimized at 150 candles: +1401.90 first searched year, -1735.53 second,
  // -333.63 combined, -282.98 historical.
  // Costs: 745.84112 combined search, 210.38587 historical.
  val s12_optimized_v9 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 11)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.34,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 9, smoothingType = ValueTransformation.SMA(length = 24))
    ),
    rules = s12_optimized.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-07-0053-s12_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.191483 and absolute validation fitness 0.000000. First seen in generation 15. Validation recorded 8 constraint
  // breaches.
  // Fitness changed by +0.037865 on search and +0.000000 on validation versus the target. Changes versus s12 were +0.166783 and +0.000000.
  // Selection versus s12_optimized: net -117.31 (required 120.00), drawdown +0.18 pp, winning months 1/4, cost-stressed net difference
  // -117.43.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3181.09684, closed=676, forced=1, win=40.09%, exp=4.705765, PF=1.341, DD=1.44%, Sharpe=1.306
  // historical 2025-12..2026-06: net=867.99620, closed=187, forced=4, win=44.39%, exp=4.641691, PF=1.273, DD=1.01%, Sharpe=1.601
  // Net change vs s12_optimized at 150 candles: +204.24 first searched year, -193.70 second,
  // +10.55 combined, +252.13 historical.
  // Costs: 662.47455 combined search, 187.83239 historical.
  val s12_optimized_v10 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 11)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.32,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 24, smoothingType = ValueTransformation.SMA(length = 74))
    ),
    rules = s12_optimized.rules
  )

  // GA-optimized indicator params for s4_optimized_v1 (rules unchanged). Best by validation from ga-optimisation-2026-09-02-2305-s4_optimized_v1_shuffle.md (NOTHING SELECTED) (training 0.500224 -> validation 0.000000, retaining n/a, shuffled GA).
  // NOTHING SELECTED: no finalist scored above zero on validation data.
  // Measured as a lineage reference. Historical net (637) is lower than the replacement s4_optimized_v2 (1120, formerly v7).
  // searched 2023-07..2025-07: net=3631.17661, closed=599, forced=3, win=72.29%, exp=6.062064, PF=1.559, DD=0.41%, Sharpe=2.082
  // holdout 2025-12..2026-06:  net=637.50743, closed=161, forced=2, win=73.29%, exp=3.959673, PF=1.339, DD=0.89%, Sharpe=1.053
  val s4_optimized_v1 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 50, phase = -73, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 28),
        atrLength = 21,
        atrMultiplier = 2.5
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(
        atrLength = 23,
        smoothingType = ValueTransformation.SMA(length = 49)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.trendIsUpward,
            Rule.Condition.TrendActiveFor(1.hour),
            Rule.Condition.volatilityIsLow,                   // Squeeze
            Rule.Condition.UpperBandCrossed(Direction.Upward) // Breakout
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.trendIsDownward,
            Rule.Condition.TrendActiveFor(1.hour),
            Rule.Condition.volatilityIsLow,
            Rule.Condition.LowerBandCrossed(Direction.Downward)
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.TrendChangedTo(Direction.Downward),
            Rule.Condition.TrendChangedTo(Direction.Upward),
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // Final rank 1 from scga-optimisation-2026-12-06-1857-s4_optimized_v2_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.444105 and absolute validation fitness 1.099289. First seen in generation 101. Validation recorded no constraint
  // breaches.
  // Fitness changed by +0.238859 on search and +1.099289 on validation versus the target. Changes versus s4_optimized_v1 were +0.198611 and
  // +1.099289.
  // Selection versus s4_optimized_v2: net +972.74 (required 120.00), drawdown -0.84 pp, winning months 4/4, cost-stressed net difference
  // +954.01.
  // Upgrade approved for further evaluation under trial-v1.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=2880.62756, closed=767, forced=2, win=68.45%, exp=3.755707, PF=1.303, DD=0.84%, Sharpe=1.782
  // historical 2025-12..2026-06: net=-979.22389, closed=232, forced=1, win=62.93%, exp=-4.220793, PF=0.723, DD=1.91%, Sharpe=-2.577
  // Net change vs s4_optimized_v2 at 150 candles: -295.27 first searched year, +364.89 second,
  // +69.61 combined, -1868.80 historical.
  // Costs: 749.40389 combined search, 231.38013 historical.
  val s4_optimized_v12 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 68, phase = -68, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 54),
        atrLength = 38,
        atrMultiplier = 1.8
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 65.0,
        lowerBoundary = 25.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 29, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s4OptimizedRules(trendAge = 12.hours)
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-06-1857-s4_optimized_v2_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.450860 and absolute validation fitness 0.636090. First seen in generation 125. Validation recorded one constraint
  // breach.
  // Fitness changed by +0.245615 on search and +0.636090 on validation versus the target. Changes versus s4_optimized_v1 were +0.205367 and
  // +0.636090.
  // The upgrade assessment stopped after approving the leading finalist.
  // Diagnostic reference from a trial-v1 run that approved the leading finalist.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3041.35190, closed=789, forced=2, win=68.57%, exp=3.854692, PF=1.322, DD=0.88%, Sharpe=1.824
  // historical 2025-12..2026-06: net=-827.51356, closed=241, forced=1, win=63.49%, exp=-3.433666, PF=0.773, DD=1.73%, Sharpe=-1.835
  // Net change vs s4_optimized_v2 at 150 candles: -324.62 first searched year, +554.95 second,
  // +230.34 combined, -1717.09 historical.
  // Costs: 771.20082 combined search, 240.67734 historical.
  val s4_optimized_v13 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 68, phase = -68, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 53),
        atrLength = 24,
        atrMultiplier = 1.8
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 65.0,
        lowerBoundary = 25.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 29, smoothingType = ValueTransformation.SMA(length = 49))
    ),
    rules = s4OptimizedRules(trendAge = 11.hours)
  )

  // Final rank 1 from ga-optimisation-2026-12-06-1811-s4_optimized_v2_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.478198 and absolute validation fitness 0.015144. First seen in generation 126. Validation recorded 7 constraint
  // breaches.
  // Fitness changed by +0.272952 on search and +0.015144 on validation versus the target. Changes versus s4_optimized_v1 were +0.232704 and
  // +0.015144.
  // Selection versus s4_optimized_v2: net +291.02 (required 120.00), drawdown -0.18 pp, winning months 4/4, cost-stressed net difference
  // +292.51.
  // Rejection reasons: absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3202.58548, closed=598, forced=2, win=70.23%, exp=5.355494, PF=1.518, DD=0.36%, Sharpe=2.533
  // historical 2025-12..2026-06: net=741.35387, closed=167, forced=2, win=70.66%, exp=4.439245, PF=1.403, DD=0.82%, Sharpe=1.431
  // Net change vs s4_optimized_v2 at 150 candles: +265.83 first searched year, +125.74 second,
  // +391.57 combined, -148.22 historical.
  // Costs: 585.02493 combined search, 165.73710 historical.
  val s4_optimized_v14 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 49, phase = -31, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 28),
        atrLength = 21,
        atrMultiplier = 2.5
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 25, smoothingType = ValueTransformation.SMA(length = 52))
    ),
    rules = s4_optimized_v2.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1834-s4_optimized_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.504354 and absolute validation fitness 0.000000. First seen in generation 44. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.299109 on search and +0.000000 on validation versus the target. Changes versus s4_optimized_v1 were +0.258861 and
  // +0.000000.
  // Selection versus s4_optimized_v2: net +138.64 (required 120.00), drawdown -0.10 pp, winning months 4/4, cost-stressed net difference
  // +138.28.
  // Rejection reasons: absolute-fitness, positive-net-profit, stressed-net-profit, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3472.45498, closed=598, forced=2, win=70.57%, exp=5.806781, PF=1.580, DD=0.36%, Sharpe=2.684
  // historical 2025-12..2026-06: net=770.75387, closed=167, forced=2, win=71.26%, exp=4.615293, PF=1.419, DD=0.86%, Sharpe=1.581
  // Net change vs s4_optimized_v2 at 150 candles: +412.38 first searched year, +249.06 second,
  // +661.44 combined, -118.82 historical.
  // Costs: 583.78342 combined search, 165.73710 historical.
  val s4_optimized_v15 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 49, phase = -31, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 28),
        atrLength = 21,
        atrMultiplier = 2.5
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 26, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s4OptimizedRules(trendAge = 0.nanos)
  )

  // Final rank 1 from ga-optimisation-2026-12-06-1834-s4_optimized_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.489328 and absolute validation fitness 0.000000. First seen in generation 114. Validation recorded 6 constraint
  // breaches.
  // Fitness changed by +0.284083 on search and +0.000000 on validation versus the target. Changes versus s4_optimized_v1 were +0.243835 and
  // +0.000000.
  // Selection versus s4_optimized_v2: net +190.04 (required 120.00), drawdown -0.10 pp, winning months 4/4, cost-stressed net difference
  // +190.68.
  // Rejection reasons: stressed-net-profit, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3533.35698, closed=585, forced=2, win=70.60%, exp=6.039926, PF=1.608, DD=0.36%, Sharpe=2.754
  // historical 2025-12..2026-06: net=773.15004, closed=163, forced=2, win=71.78%, exp=4.743252, PF=1.442, DD=0.86%, Sharpe=1.559
  // Net change vs s4_optimized_v2 at 150 candles: +340.08 first searched year, +382.26 second,
  // +722.34 combined, -116.43 historical.
  // Costs: 571.61594 combined search, 161.46787 historical.
  val s4_optimized_v16 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 49, phase = -32, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 28),
        atrLength = 21,
        atrMultiplier = 2.5
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 26, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s4OptimizedRules(trendAge = 2.hours)
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1811-s4_optimized_v2_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.484742 and absolute validation fitness 0.000000. First seen in generation 80. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.279496 on search and +0.000000 on validation versus the target. Changes versus s4_optimized_v1 were +0.239248 and
  // +0.000000.
  // Selection versus s4_optimized_v2: net +86.10 (required 120.00), drawdown -0.10 pp, winning months 3/4, cost-stressed net difference
  // +86.74.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, stressed-net-profit, stressed-net-improvement, absolute-
  // constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=3280.26527, closed=599, forced=2, win=70.28%, exp=5.476236, PF=1.533, DD=0.36%, Sharpe=2.576
  // historical 2025-12..2026-06: net=830.75387, closed=169, forced=2, win=71.60%, exp=4.915703, PF=1.459, DD=0.82%, Sharpe=1.598
  // Net change vs s4_optimized_v2 at 150 candles: +269.58 first searched year, +199.67 second,
  // +469.25 combined, -58.82 historical.
  // Costs: 586.18368 combined search, 167.73710 historical.
  val s4_optimized_v17 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 49, phase = -31, power = 1)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 28),
        atrLength = 21,
        atrMultiplier = 2.5
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 25, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s4OptimizedRules(trendAge = 0.nanos)
  )

  // GA-optimized indicator params for the previous s6_optimized (rules unchanged). Champion from
  // ga-optimisation-2026-09-18-0319-s6_optimized.md
  // training 0.667709 -> validation 0.192699, retaining 28.9%, unshuffled GA.
  // Final shortlist rank 1; training rank 12.
  // BREACHES 3 constraint(s) on validation data:
  //   - profitable pair-months is 0.542, required >= 0.550
  //   - most concentrated pair's best month is 0.772, required <= 0.755 (0.700 scaled to 4 periods)
  //   - profit factor is 1.11589, required >= 1.2
  // Promoted from s6_optimized_v3 into s6_optimized after user review on 2026-09-21.
  // The previous definition is archived in docs/ga-promotions-2026-09-21.md.
  // Historical net is higher than the previous s6_optimized: 1000.26582 vs 663.08878.
  // Searched net moves the other way: 5787.60378 vs 6242.07098 for the previous base.
  // searched 2023-07..2025-07: net=5787.60378, closed=818, forced=5, win=68.58%, exp=7.075310, PF=1.681, DD=0.72%, Sharpe=3.463
  // historical 2025-12..2026-06: net=1000.26582, closed=227, forced=1, win=68.28%, exp=4.406457, PF=1.356, DD=2.42%, Sharpe=1.374
  val s6_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 76, phase = -15, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 36),
        stdDevLength = 42,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 75)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 5))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // Squeeze resolving upward with the trend.
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.UpperBandCrossed(Direction.Upward)
              ),
              // Price back inside the channel from below, momentum turning up.
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),
                Rule.Condition.MomentumIs(Direction.Upward)
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward),
                Rule.Condition.MomentumIs(Direction.Downward)
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // Final rank 1 and best all-fold search fitness from scga-optimisation-2026-12-06-2013-s6_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.227617 and absolute validation fitness 0.000000. First seen in generation 85. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.807734 on search and +0.000000 on validation versus the target. Changes versus s5_optimized_v2 (fixed inputs
  // restored) were +0.761271 and +0.000000.
  // Selection versus s6_optimized: net -354.53 (required 120.00), drawdown -0.54 pp, winning months 2/4, cost-stressed net difference
  // -353.50.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6110.80879, closed=857, forced=4, win=70.83%, exp=7.130465, PF=1.965, DD=0.39%, Sharpe=4.599
  // historical 2025-12..2026-06: net=719.19374, closed=218, forced=1, win=66.97%, exp=3.299054, PF=1.334, DD=1.11%, Sharpe=1.609
  // Net change vs s6_optimized at 150 candles: -328.34 first searched year, +1708.41 second,
  // +1380.07 combined, -247.11 historical.
  // Costs: 835.01097 combined search, 216.47783 historical.
  val s6_optimized_v20 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 58, phase = -70, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 96),
        stdDevLength = 48,
        stdDevMultiplier = 3.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 24, smoothingType = ValueTransformation.SMA(length = 34)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 5),
        upperBoundary = 78.0,
        lowerBoundary = 41.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 10))
    ),
    rules = s6_optimized.rules
  )

  // Final rank 1 from ga-optimisation-2026-12-06-1921-s6_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.095984 and absolute validation fitness 0.000000. First seen in generation 46. Validation recorded 4 constraint
  // breaches.
  // Fitness changed by +0.676100 on search and +0.000000 on validation versus the target. Changes versus s5_optimized_v2 (fixed inputs
  // restored) were +0.629637 and +0.000000.
  // Selection versus s6_optimized: net +399.65 (required 120.00), drawdown -0.28 pp, winning months 3/4, cost-stressed net difference
  // +397.81.
  // Rejection reasons: absolute-fitness, worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6767.26558, closed=803, forced=6, win=70.86%, exp=8.427479, PF=1.863, DD=0.56%, Sharpe=4.478
  // historical 2025-12..2026-06: net=110.13746, closed=217, forced=2, win=66.36%, exp=0.507546, PF=1.034, DD=2.55%, Sharpe=0.158
  // Net change vs s6_optimized at 150 candles: +896.80 first searched year, +1139.72 second,
  // +2036.52 combined, -856.16 historical.
  // Costs: 783.02152 combined search, 218.48111 historical.
  val s6_optimized_v21 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 100, phase = 0, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 42,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 19, smoothingType = ValueTransformation.SMA(length = 51)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 10))
    ),
    rules = s6_optimized.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1921-s6_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.095984 and absolute validation fitness 0.000000. First seen in generation 34. Validation recorded 4 constraint
  // breaches.
  // Fitness changed by +0.676100 on search and +0.000000 on validation versus the target. Changes versus s5_optimized_v2 (fixed inputs
  // restored) were +0.629637 and +0.000000.
  // Selection versus s6_optimized: net +402.54 (required 120.00), drawdown -0.28 pp, winning months 3/4, cost-stressed net difference
  // +400.70.
  // Rejection reasons: absolute-fitness, worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6767.26558, closed=803, forced=6, win=70.86%, exp=8.427479, PF=1.863, DD=0.56%, Sharpe=4.478
  // historical 2025-12..2026-06: net=110.13746, closed=217, forced=2, win=66.36%, exp=0.507546, PF=1.034, DD=2.55%, Sharpe=0.158
  // Net change vs s6_optimized at 150 candles: +896.80 first searched year, +1139.72 second,
  // +2036.52 combined, -856.16 historical.
  // Costs: 783.02152 combined search, 218.48111 historical.
  val s6_optimized_v22 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 100, phase = 0, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 42,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 19, smoothingType = ValueTransformation.SMA(length = 51)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 7))
    ),
    rules = s6_optimized.rules
  )

  // Final rank 1 and best all-fold search fitness from ga-optimisation-2026-12-06-1947-s6_optimized_ga_explore.md (GA, shuffle=true).
  // Search fitness 1.095984 and absolute validation fitness 0.000000. First seen in generation 140. Validation recorded 4 constraint
  // breaches.
  // Fitness changed by +0.676100 on search and +0.000000 on validation versus the target. Changes versus s5_optimized_v2 (fixed inputs
  // restored) were +0.629637 and +0.000000.
  // Selection versus s6_optimized: net +399.65 (required 120.00), drawdown -0.28 pp, winning months 3/4, cost-stressed net difference
  // +397.81.
  // Rejection reasons: absolute-fitness, worst-month, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6767.26558, closed=803, forced=6, win=70.86%, exp=8.427479, PF=1.863, DD=0.56%, Sharpe=4.478
  // historical 2025-12..2026-06: net=110.13746, closed=217, forced=2, win=66.36%, exp=0.507546, PF=1.034, DD=2.55%, Sharpe=0.158
  // Net change vs s6_optimized at 150 candles: +896.80 first searched year, +1139.72 second,
  // +2036.52 combined, -856.16 historical.
  // Costs: 783.02152 combined search, 218.48111 historical.
  val s6_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 100, phase = 0, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 42,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 19, smoothingType = ValueTransformation.SMA(length = 51)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s6_optimized.rules
  )

  // GA-optimized indicator params for s2_optimized_v3 (rules unchanged). Training fitness leader from ga-optimisation-2026-09-05-2037-s2_optimized_v3_shuffle.md (training 1.169610 -> validation 0.000000, retaining 0.0%), shuffled GA.
  // BREACHES 6 constraint(s) on validation data:
  //   - profitable pair-months is 0.433, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.738 (0.700 scaled to 5 periods)
  //   - pair-month profit factor is 1.179509933850680833559413062545416, required >= 1.3
  //   - profit factor is 1.04883, required >= 1.2
  //   - costs as a share of gross profit is 0.606, required <= 0.400
  //   - profitable datasets is 0.500, required >= 0.667
  // searched 2023-07..2024-06: net=4245.00844, closed=832, forced=6, win=40.26%, exp=5.102174, PF=1.377, DD=2.01%, Sharpe=2.525
  // searched 2023-07..2025-07: net=12225.94093, closed=1717, forced=12, win=40.01%, exp=7.120525, PF=1.545, DD=1.01%, Sharpe=3.549
  // holdout 2025-12..2026-06:  net=2713.33834, closed=468, forced=6, win=39.32%, exp=5.797731, PF=1.399, DD=0.95%, Sharpe=3.149
  val s2_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 14, phase = 68, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 22, phase = -18, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 29),
        upperBoundary = 72.0,
        lowerBoundary = 24.0
      ),
      Indicator.VolatilityRegimeDetection(
        atrLength = 37,
        smoothingType = ValueTransformation.SMA(length = 40)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.upwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.Not(Rule.Condition.momentumIsInOverbought)
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.downwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.Not(Rule.Condition.momentumIsInOversold)
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // GA-optimized indicator parameters (rules unchanged) for s2_optimized (shuffle=false).
  // Top #1 and highest all-fold search fitness from ga-optimisation-2026-10-24-1006-s2_optimized_ga_refine.md.
  // Retained as s2_optimized_v3 at the user's request on 2026-10-29; originally s2_optimized_v19.
  // BASE RETAINED under trial-v1 (recorded research settings); the user selection does not change that decision.
  // Current/search-objective-v1: search 1.152967; absolute selection 0.000000; first seen generation 80.
  // Selection net improvement 19.9696897746375114375305466215748; required 120.0000.
  // Rejected: absolute-fitness, positive-net-profit, net-improvement, winning-months, stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // Full selection evidence and baseline comparisons: docs/ga-promotions-2026-10-29.md.
  // searched 2023-07..2025-07: net=12040.53530, closed=1656, forced=12, win=40.76%, exp=7.270855, PF=1.541, DD=0.90%, Sharpe=2.725
  // gross=13684.07450, costs=1643.53920; s2_optimized net=12225.94093.
  // historical 2025-12..2026-06 (reused for s10_v2 development): net=2620.43600, closed=445, forced=6, win=40.23%, exp=5.888620, PF=1.385, DD=1.25%, Sharpe=2.802
  // gross=3050.07467, costs=429.63867; s2_optimized net=2713.33834.
  val s2_optimized_v3 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 15, phase = 59, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 22, phase = -17, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 29),
        upperBoundary = 72.0,
        lowerBoundary = 24.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 37, smoothingType = ValueTransformation.SMA(length = 40))
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.upwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.Not(Rule.Condition.momentumIsInOverbought)
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.downwardCrossover,
            Rule.Condition.volatilityIsLow,
            Rule.Condition.Not(Rule.Condition.momentumIsInOversold)
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-06-1501-s2_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.991565 and absolute validation fitness 0.000000. First seen in generation 130. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.857169 on search and -0.241849 on validation versus the target. Changes versus s2_optimized_v2 were +0.810367 and
  // +0.000000.
  // Selection versus s2_optimized: net -1213.24 (required 120.00), drawdown -0.11 pp, winning months 2/4, cost-stressed net difference
  // -1108.06.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-
  // net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=6183.54452, closed=1097, forced=4, win=73.84%, exp=5.636777, PF=1.514, DD=0.73%, Sharpe=3.086
  // historical 2025-12..2026-06: net=-1268.15043, closed=344, forced=4, win=70.06%, exp=-3.686484, PF=0.781, DD=2.97%, Sharpe=-2.569
  // Net change vs s2_optimized at 150 candles: +2448.49 first searched year, -1682.39 second,
  // +766.10 combined, -3126.64 historical.
  // Costs: 1069.75490 combined search, 345.43034 historical.
  val s2_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 41, phase = -88, power = 1),
        line2Transformation = ValueTransformation.JMA(length = 33, phase = -39, power = 10)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 8),
        upperBoundary = 70.0,
        lowerBoundary = 25.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 11, smoothingType = ValueTransformation.SMA(length = 8))
    ),
    rules = s2_optimized.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1437-s2_optimized_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.815596 and absolute validation fitness 0.000000. First seen in generation 139. Validation recorded 7 constraint
  // breaches.
  // Fitness changed by +0.681200 on search and -0.241849 on validation versus the target. Changes versus s2_optimized_v2 were +0.634398 and
  // +0.000000.
  // Selection versus s2_optimized: net -476.72 (required 120.00), drawdown +0.06 pp, winning months 1/4, cost-stressed net difference
  // -478.81.
  // Rejection reasons: absolute-fitness, net-improvement, winning-months, worst-month, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=9478.00972, closed=1792, forced=12, win=38.78%, exp=5.289068, PF=1.376, DD=1.27%, Sharpe=2.716
  // historical 2025-12..2026-06: net=1293.51850, closed=570, forced=6, win=39.83%, exp=2.269331, PF=1.151, DD=1.75%, Sharpe=1.912
  // Net change vs s2_optimized at 150 candles: +3038.71 first searched year, +1021.86 second,
  // +4060.57 combined, -564.97 historical.
  // Costs: 1752.17311 combined search, 568.46462 historical.
  val s2_optimized_v24 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 17, phase = 57, power = 3),
        line2Transformation = ValueTransformation.JMA(length = 26, phase = -12, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 29),
        upperBoundary = 71.0,
        lowerBoundary = 19.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 36, smoothingType = ValueTransformation.SMA(length = 41))
    ),
    rules = s2_optimized.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1409-s2_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.532028 and absolute validation fitness 0.000000. First seen in generation 78. Validation recorded 7 constraint
  // breaches.
  // Fitness changed by +0.397632 on search and -0.241849 on validation versus the target. Changes versus s2_optimized_v2 were +0.350830 and
  // +0.000000.
  // Selection versus s2_optimized: net -659.17 (required 120.00), drawdown -0.17 pp, winning months 1/4, cost-stressed net difference
  // -647.50.
  // Rejection reasons: absolute-fitness, net-improvement, winning-months, worst-month, stressed-net-profit, stressed-net-improvement,
  // absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=8297.07287, closed=1942, forced=12, win=40.11%, exp=4.272437, PF=1.304, DD=1.85%, Sharpe=2.139
  // historical 2025-12..2026-06: net=2273.59535, closed=620, forced=6, win=42.10%, exp=3.667089, PF=1.277, DD=1.70%, Sharpe=3.490
  // Net change vs s2_optimized at 150 candles: +1220.48 first searched year, +1659.15 second,
  // +2879.63 combined, +415.11 historical.
  // Costs: 1909.46461 combined search, 616.50222 historical.
  val s2_optimized_v25 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 14, phase = 68, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 22, phase = -18, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 21),
        upperBoundary = 73.0,
        lowerBoundary = 26.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 31, smoothingType = ValueTransformation.SMA(length = 34))
    ),
    rules = s2_optimized.rules
  )

  // GA-optimized indicator params for s5_optimized_v2 (rules unchanged). Training fitness leader from ga-optimisation-2026-09-06-0219-s5_optimized_v2_shuffle.md (training 1.128736 -> validation 0.000000, retaining 0.0%), shuffled GA.
  // BREACHES 4 constraint(s) on validation data:
  //   - profitable pair-months is 0.538, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.738 (0.700 scaled to 5 periods)
  //   - profit factor is 1.17852, required >= 1.2
  //   - profitable datasets is 0.500, required >= 0.667
  // searched 2023-07..2024-06: net=3656.62687, closed=381, forced=2, win=66.40%, exp=9.597446, PF=1.964, DD=0.39%, Sharpe=4.748
  // searched 2023-07..2025-07: net=8314.47112, closed=768, forced=5, win=68.49%, exp=10.826134, PF=2.094, DD=0.34%, Sharpe=5.155
  // holdout 2025-12..2026-06:  net=1435.84805, closed=236, forced=0, win=66.53%, exp=6.084102, PF=1.528, DD=0.49%, Sharpe=3.326
  val s5_optimized_v3 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 58, phase = 8, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 33),
        stdDevLength = 34,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(
        atrLength = 26,
        smoothingType = ValueTransformation.SMA(length = 55)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 68.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(
        role = ValueRole.Momentum,
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 14)
      )
    ),
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // 1. Breakout Entry (Trend Following)
              Rule.Condition.allOf(
                Rule.Condition.trendIsUpward,
                Rule.Condition.volatilityIsLow,                   // Squeeze
                Rule.Condition.UpperBandCrossed(Direction.Upward) // Bollinger Breakout
              ),
              // 2. Reversion Entry (Counter Trend / Deep Pullback)
              Rule.Condition.allOf(
                Rule.Condition.LowerBandCrossed(Direction.Upward),   // Price Re-enters Channel
                Rule.Condition.MomentumEntered(MomentumZone.Neutral) // Momentum turns up
              )
            )
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.anyOf(
              // 1. Breakout Entry
              Rule.Condition.allOf(
                Rule.Condition.trendIsDownward,
                Rule.Condition.volatilityIsLow,
                Rule.Condition.LowerBandCrossed(Direction.Downward)
              ),
              // 2. Reversion Entry
              Rule.Condition.allOf(
                Rule.Condition.UpperBandCrossed(Direction.Downward), // Price Re-enters Channel
                Rule.Condition.MomentumEntered(MomentumZone.Neutral) // Momentum turns down
              )
            )
          )
        )
      ),
      closeRules = List(
        Rule(
          action = TradeAction.ClosePosition,
          conditions = Rule.Condition.anyOf(
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.TrendChangedTo(Direction.Downward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.TrendChangedTo(Direction.Upward)
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsBuy,
              Rule.Condition.momentumEnteredOverbought
            ),
            Rule.Condition.allOf(
              Rule.Condition.positionIsSell,
              Rule.Condition.momentumEnteredOversold
            )
          )
        )
      )
    )
  )

  // Final rank 1 from scga-optimisation-2026-12-06-1746-s5_optimized_v2_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.968633 and absolute validation fitness 0.888963. First seen in generation 140. Validation recorded one constraint
  // breach.
  // Fitness changed by +0.645026 on search and +0.320137 on validation versus the target. Changes versus the strongest seeds were +0.274792
  // on search (s5_optimized_v3 (fixed inputs restored)) and +0.888954 on validation (s6 (fixed inputs restored)).
  // Selection versus s5_optimized_v2: net +51.06 (required 120.00), drawdown -0.17 pp, winning months 2/4, cost-stressed net difference
  // +6.25.
  // Rejection reasons: net-improvement, winning-months, worst-month, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5263.62491, closed=1087, forced=2, win=69.27%, exp=4.842341, PF=1.564, DD=0.62%, Sharpe=3.295
  // historical 2025-12..2026-06: net=41.39601, closed=342, forced=2, win=64.04%, exp=0.121041, PF=1.010, DD=1.27%, Sharpe=0.067
  // Net change vs s5_optimized_v2 at 150 candles: +789.21 first searched year, +433.72 second,
  // +1222.93 combined, -1367.41 historical.
  // Costs: 1061.78456 combined search, 344.05577 historical.
  val s5_optimized_v17 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 100, phase = 97, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 100),
        stdDevLength = 50,
        stdDevMultiplier = 1.9
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 7, smoothingType = ValueTransformation.SMA(length = 15)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 65.0,
        lowerBoundary = 46.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s5_optimized_v2.rules
  )

  // Final rank 1 from ga-optimisation-2026-12-06-1720-s5_optimized_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.886156 and absolute validation fitness 0.571170. First seen in generation 16. Validation recorded no constraint
  // breaches.
  // Fitness changed by +0.562549 on search and +0.002343 on validation versus the target. Changes versus the strongest seeds were +0.192315
  // on search (s5_optimized_v3 (fixed inputs restored)) and +0.571160 on validation (s6 (fixed inputs restored)).
  // Selection versus s5_optimized_v2: net -37.92 (required 120.00), drawdown +0.43 pp, winning months 3/4, cost-stressed net difference
  // -55.24.
  // Rejection reasons: net-improvement, drawdown-increase, worst-month, stressed-net-improvement.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=4954.05192, closed=683, forced=4, win=64.71%, exp=7.253370, PF=1.692, DD=0.39%, Sharpe=4.918
  // historical 2025-12..2026-06: net=781.35126, closed=198, forced=1, win=63.64%, exp=3.946218, PF=1.338, DD=0.78%, Sharpe=2.766
  // Net change vs s5_optimized_v2 at 150 candles: +1121.21 first searched year, -207.86 second,
  // +913.35 combined, -627.45 historical.
  // Costs: 667.56542 combined search, 198.94074 historical.
  val s5_optimized_v18 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 56, phase = -11, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 42,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 24, smoothingType = ValueTransformation.SMA(length = 52)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 26.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s5_optimized_v2.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1720-s5_optimized_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.922618 and absolute validation fitness 0.001946. First seen in generation 88. Validation recorded 5 constraint
  // breaches.
  // Fitness changed by +0.599011 on search and -0.566881 on validation versus the target. Changes versus the strongest seeds were +0.228777
  // on search (s5_optimized_v3 (fixed inputs restored)) and +0.001936 on validation (s6 (fixed inputs restored)).
  // Selection versus s5_optimized_v2: net -378.25 (required 120.00), drawdown +0.61 pp, winning months 1/4, cost-stressed net difference
  // -400.67.
  // Rejection reasons: net-improvement, drawdown-increase, winning-months, worst-month, stressed-net-profit, stressed-net-improvement,
  // absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5753.01844, closed=790, forced=5, win=65.82%, exp=7.282302, PF=1.639, DD=0.40%, Sharpe=3.524
  // historical 2025-12..2026-06: net=1675.31365, closed=242, forced=0, win=69.42%, exp=6.922784, PF=1.597, DD=0.81%, Sharpe=4.349
  // Net change vs s5_optimized_v2 at 150 candles: +791.69 first searched year, +920.63 second,
  // +1712.32 combined, +266.51 historical.
  // Costs: 774.44944 combined search, 242.17341 historical.
  val s5_optimized_v19 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 55, phase = 30, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 34),
        stdDevLength = 35,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 28, smoothingType = ValueTransformation.SMA(length = 73)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 68.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s5_optimized_v2.rules
  )

  // Best all-fold search fitness from scga-optimisation-2026-12-06-1746-s5_optimized_v2_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 1.096468 and absolute validation fitness 0.000000. First seen in generation 146. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +0.772861 on search and -0.568827 on validation versus the target. Changes versus the strongest seeds were +0.402627
  // on search (s5_optimized_v3 (fixed inputs restored)) and -0.000010 on validation (s6 (fixed inputs restored)).
  // Selection versus s5_optimized_v2: net -812.21 (required 120.00), drawdown +1.30 pp, winning months 1/4, cost-stressed net difference
  // -833.12.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5595.81748, closed=787, forced=5, win=64.55%, exp=7.110314, PF=1.619, DD=0.36%, Sharpe=4.043
  // historical 2025-12..2026-06: net=507.63413, closed=233, forced=0, win=67.81%, exp=2.178687, PF=1.139, DD=0.98%, Sharpe=1.620
  // Net change vs s5_optimized_v2 at 150 candles: +1365.21 first searched year, +189.91 second,
  // +1555.12 combined, -901.17 historical.
  // Costs: 769.00582 combined search, 233.38066 historical.
  val s5_optimized_v20 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 100, phase = 60, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 38),
        stdDevLength = 37,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 25, smoothingType = ValueTransformation.SMA(length = 62)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 68.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s5_optimized_v2.rules
  )

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1654-s5_optimized_v2_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.072482 and absolute validation fitness 0.000000. First seen in generation 138. Validation recorded 7 constraint
  // breaches.
  // Fitness changed by +0.748875 on search and -0.568827 on validation versus the target. Changes versus the strongest seeds were +0.378641
  // on search (s5_optimized_v3 (fixed inputs restored)) and -0.000010 on validation (s6 (fixed inputs restored)).
  // Selection versus s5_optimized_v2: net -440.05 (required 120.00), drawdown +0.65 pp, winning months 1/4, cost-stressed net difference
  // -461.41.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Candle count: 150.
  // searched 2023-07..2025-07: net=5645.86314, closed=789, forced=3, win=65.65%, exp=7.155720, PF=1.609, DD=0.38%, Sharpe=4.198
  // historical 2025-12..2026-06: net=1187.48540, closed=242, forced=0, win=66.53%, exp=4.906964, PF=1.377, DD=0.82%, Sharpe=4.172
  // Net change vs s5_optimized_v2 at 150 candles: +1046.62 first searched year, +558.54 second,
  // +1605.16 combined, -221.32 historical.
  // Costs: 771.43693 combined search, 240.78433 historical.
  val s5_optimized_v21 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 92, phase = 5, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 36,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 34, smoothingType = ValueTransformation.SMA(length = 70)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSX(length = 10),
        upperBoundary = 68.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSX(length = 8))
    ),
    rules = s5_optimized_v2.rules
  )

}
