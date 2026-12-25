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
  * The Oanda batch figures use the candle count shown for each strategy and a round-trip cost of 1.6 pips. The two annual runs cover the
  * original Dukascopy search dates. The pooled 2023-07..2025-06 figures combine those annual runs. The 2025-12..2026-06 figures cover the
  * seven months reused for s10_v2 development. Compare strategies within the same period and account for how each strategy was selected.
  *
  * The Oanda batch figures and the net changes listed with them were measured again on 2026-12-10, when the simulator started to evaluate
  * the last candle before a market closure. That candle used to be skipped as stale, so its readings never reached the market state. It is
  * now evaluated at its own close with the market closed, and the orders it signals fill at the open of the first bar after the closure.
  * Figures quoted from optimisation reports, promotion documents and definitions that have since been removed come from the earlier
  * simulator, as do the archives in evidence-results, walk-forward-results, optimisation-results and counterfactual-results.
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
  * The 2026-12-06..07 batch evaluated 41 candidates at 150 candles. After review, s10_optimized_v21, s10_v2_optimized_v24 and
  * s5_optimized_v19 remain in batch evaluation.
  *
  * The 2026-12-09..10 GA and SCGA rounds used 100-candle windows on Oanda test data. All 27 reports retained their bases under trial-v1.
  * The batch measured 39 diagnostic references. After review, s4_optimized_v20, s6_optimized_v25 and s6_optimized_v28 remain in batch
  * evaluation. The other 36 candidates were removed after review. See docs/ga-promotions-2026-12-10.md for the candidate mapping and Oanda
  * batch comparisons. Later catalogue cleanup removed s2_optimized_v3, s4_optimized_v1 and s10.
  *
  * The 2026-12-21..22 GA and SCGA rounds used 250-candle windows on Oanda test data (simulation version 3, target = Both). One report
  * (`scga-optimisation-2026-12-22-0959-s1_v2_optimized_scga_explore.md`) recorded UPGRADE APPROVED under trial-v1 and the other 26 retained
  * their bases. The batch measured 39 distinct top-1 and highest-search-fitness candidates at 250 candles. After review, `s4_optimized_v24`
  * and `s10_v2_optimized_v31` remain in batch evaluation; the other 37 candidates (including the approved `s1_v2_optimized_v31`, which lost
  * 2357.97 over 2025-12..2026-06) were removed.
  *
  * The 2026-12-24..25 rounds searched 2021-07..2025-06 with 250-candle windows, 26 of them with the old score and 27 with the t-statistic
  * score. None was approved by the long-history test. The batch adds 61 reference-only candidates: the final rank 1 and the highest search
  * score of every report, without those that behave exactly like a strategy that is already here. Their comments quote t-statistics of the
  * test years of that time, 2016-01..2021-06.
  *
  * Register every public strategy val in `StrategyCatalogue`, which controls batch membership and order. Its completeness test catches
  * omitted definitions. All remaining definitions are included in batch evaluation; removed candidates retain their report provenance in
  * the promotion documents.
  *
  * In the earlier Dukascopy catalogue, the original `s4_optimized_v2` had a higher holdout profit factor than in sample. `s5_optimized_v2`
  * led on holdout profit factor and Sharpe, and the strategy now named `s2_optimized` led on holdout net. The former `s12_optimized`
  * recorded PF 1.400 over the searched years and 0.809 on the holdout. The earlier September promotions (`s2_optimized`, `s5_optimized_v3`)
  * were training-fitness leaders whose validation figure was 0.000000, which is the standing reminder that validation ranking is a filter
  * that rejects and not a scoreboard that ranks.
  *
  * The early Dukascopy comparisons in 2023-07..2024-06 motivated s6 after the JMA crossover variants lost money. In the earlier Oanda run
  * for the same year, s2_optimized earned USD 649.44 net and the original s5_optimized_v3 earned USD 1,807.55 before the price stop.
  *
  * Version suffixes distinguish variants, and the report filenames link to their original selection evidence. Historical development and
  * promotion notes record their Dukascopy measurements and the cost assumptions in effect at the time.
  */
object TestStrategy {

  private val priceStopAtr =
    Indicator.ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 14))
  private val priceStopClose =
    Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1))

  // S10 v2: Require a band re-entry to coincide with RSI entering neutral; use the production s5 volatility regime.
  //
  // Two changes to the original s10: replace re-entry momentum direction with MomentumEntered(Neutral), and replace the breakout squeeze
  // ATR(20)/SMA(50) with ATR(28)/SMA(63). Keep the slow trend, Bollinger bands, momentum profit-taking and four-current-ATR exit.
  // Neutral is a directionless zone transition; the band crossing supplies the trade direction. Breakout band/trend conditions are unchanged.
  // Price/ATR trackers refresh the profile; the unused RSI(8) value tracker is removed after exact completed-trade comparison.
  //
  // The Dukascopy follow-up to the rejected original s10 reused the December–June period for development with a USD 1,000 net target.
  // Confirmation alone: historical net 969.38; regime alone: 1125.42; both: 1613.32, versus the original s10's 527.10 at identical sizing.
  // Ten one-at-a-time perturbations (ATR 26/30, smoothing 58/68, stop 3/5, upper threshold 64/68, lower 28/32) remained profitable
  // in both searched years and returned 1169.47..1662.63 historically. Kept the original combined candidate rather than a local peak.
  // Both entry legs contribute: historical net falls to 938.68 without breakout or 638.27 without re-entry.
  // Removing the price exit gives 1439.57 historically and ADDS 1048.51 in the searched years; its effect is not uniformly positive.
  //
  // Historical diagnostics: all six pairs and both sides profitable; 5/7 positive months; net excluding the best five trades 1095.31;
  // zero forced closures. The follow-up failed the 210-trade minimum with 132 trades and had data through June 2026.
  // Both searched years also fail the trade-count floor; the first has 54.1% profitable pair-months, just below the required 55%.
  // The Dukascopy study kept s10_v2 as a research candidate and used s5_optimized_v2 as its benchmark (historical PF 2.079 and DD 0.49%).
  // The four-ATR exit uses the current ATR and next-bar market execution, not a broker stop or a fixed loss cap.
  // See docs/s10-improvement-2026-09-10.md for all trials, reused-data disclosure and production comparisons.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=1066.21081, closed=251, forced=3, win=63.35%, exp=4.247852, PF=1.251, DD=1.11%, Sharpe=1.411
  // 2024-07..2025-06: net=1954.33945, closed=242, forced=2, win=69.42%, exp=8.075783, PF=1.532, DD=0.62%, Sharpe=4.456
  // 2023-07..2025-06 pooled: net=3020.55026, closed=493, forced=5, win=66.33%, exp=6.126877, PF=1.381, DD=0.56%, Sharpe=2.429
  // 2025-12..2026-06: net=1124.30735, closed=132, forced=0, win=67.42%, exp=8.517480, PF=1.641, DD=0.90%, Sharpe=2.768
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
        transformation = ValueTransformation.RSI(length = 11),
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
            // Price re-enters from below on the same bar that RSI enters neutral.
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

  // Final rank 1 and best all-fold search fitness from ga-optimisation-2026-12-06-2039-s10_v2_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.327448 and absolute validation fitness 0.000000. First seen in generation 78. Validation recorded 9 constraint
  // breaches.
  // Fitness changed by +1.140679 on search and +0.000000 on validation versus the target.
  // Selection versus s10_v2: net -426.12 (required 120.00), drawdown +0.13 pp, winning months 2/4, cost-stressed net difference -451.10.
  // Rejection reasons: absolute-fitness, positive-net-profit, net-improvement, drawdown-increase, winning-months, worst-month, stressed-
  // net-profit, stressed-net-improvement, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Oanda batch (150 candles)
  // 2023-07..2024-06: net=1971.22254, closed=371, forced=2, win=64.96%, exp=5.313268, PF=1.438, DD=0.97%, Sharpe=3.122
  // 2024-07..2025-06: net=3365.88713, closed=408, forced=3, win=71.81%, exp=8.249723, PF=1.720, DD=0.88%, Sharpe=4.327
  // 2023-07..2025-06 pooled: net=5337.10967, closed=779, forced=5, win=68.55%, exp=6.851232, PF=1.582, DD=0.49%, Sharpe=3.695
  //   gross=6556.97018, costs=1219.86051
  // 2025-12..2026-06: net=1424.25512, closed=239, forced=0, win=68.20%, exp=5.959226, PF=1.517, DD=0.89%, Sharpe=3.979
  //   gross=1803.94842, costs=379.69330
  // Oanda net change vs s10_v2 at 150 candles: +684.42 first year, +977.31 second,
  // +1661.72 pooled, +584.74 December–June.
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
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 8.5)
  )

  // Best all-fold search fitness (final rank 4) from ga-optimisation-2026-12-22-0454-s10_v2_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.080327, absolute validation fitness 0.000000. First seen in generation 86.
  // Validation recorded 9 constraint breaches. Fitness vs s10_v2: search +0.838560, validation +0.000000.
  // Selection vs s10_v2: net +90.82 (required 120.00), DD -0.51 pp, winning months 3/4, stressed net diff +47.89.
  // Rejected: absolute-fitness, positive-net-profit, net-improvement, worst-month, stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // BASE RETAINED under trial-v1 (objective Current/search-objective-v1). Diagnostic-only reference for batch evaluation.
  // Oanda batch (250 candles, simulation version 3)
  // 2023-07..2024-06: net=2597.64367, closed=388, forced=2, win=66.50%, exp=6.694958, PF=1.698, DD=0.64%, Sharpe=3.788
  // 2024-07..2025-06: net=3322.41061, closed=422, forced=2, win=72.51%, exp=7.873011, PF=1.711, DD=0.84%, Sharpe=4.720
  // 2023-07..2025-06 pooled: net=5937.32727, closed=828, forced=2, win=69.57%, exp=7.170685, PF=1.691, DD=0.80%, Sharpe=4.330
  //   gross=7236.00395, costs=1298.67668, acctDD=3.67%
  // 2025-12..2026-06 (historical, reused for s10_v2 development): net=1376.70354, closed=248, forced=1, win=68.55%, exp=5.551224, PF=1.499, DD=0.71%, Sharpe=4.996
  //   gross=1769.95652, costs=393.25298, acctDD=4.10%
  // Oanda net change vs s10_v2 (100 candles): +1780.28 first year, +1108.64 second, +3018.58 pooled, +556.54 December–June.
  val s10_v2_optimized_v31 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 90, phase = -40, power = 2)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 63),
        stdDevLength = 50,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 32, smoothingType = ValueTransformation.SMA(length = 77)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 20)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 66.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 10.5)
  )

  // Found by ga-optimisation-2026-12-24-1841-s10_v2_ga_refine.md (GA, starting from s10_v2). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.613166 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=11159.17827, closed=1619, forced=4, win=69.61%, exp=6.892636, PF=1.490, DD=1.47%, Sharpe=2.552
  // 2025-12..2026-06, used to develop s10_v2: net=1425.51474, closed=256, forced=0, win=67.19%, exp=5.568417, PF=1.502, DD=0.94%, Sharpe=3.145
  val s10_v2_optimized_v34 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 89, phase = 25, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 64),
        stdDevLength = 48,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 29, smoothingType = ValueTransformation.SMA(length = 38)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 25)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 8.5)
  )

  // Found by ga-optimisation-2026-12-24-1856-s10_v2_ga_explore.md (GA, starting from s10_v2). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.652312 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=11067.11192, closed=1640, forced=3, win=69.51%, exp=6.748239, PF=1.521, DD=1.46%, Sharpe=2.404
  // 2025-12..2026-06, used to develop s10_v2: net=1404.97010, closed=251, forced=0, win=68.53%, exp=5.597490, PF=1.468, DD=0.97%, Sharpe=5.204
  val s10_v2_optimized_v35 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 91, phase = -11, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 64),
        stdDevLength = 48,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 20, smoothingType = ValueTransformation.SMA(length = 45)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 27)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 31.0
      )
    ),
    rules = s10V2Rules(atrStop = 10.0)
  )

  // Found by scga-optimisation-2026-12-24-1910-s10_v2_scga_explore.md (SCGA, starting from s10_v2). Changed: trend line, band average,
  // deviation length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound and stop
  // distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.757114 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=10534.06389, closed=1626, forced=2, win=68.08%, exp=6.478514, PF=1.606, DD=1.02%, Sharpe=3.504
  // 2025-12..2026-06, used to develop s10_v2: net=-473.47220, closed=231, forced=5, win=62.34%, exp=-2.049663, PF=0.844, DD=1.65%, Sharpe=-0.771
  val s10_v2_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 41, phase = -38, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 76),
        stdDevLength = 49,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 14, smoothingType = ValueTransformation.SMA(length = 13)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 16)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 9),
        upperBoundary = 69.0,
        lowerBoundary = 44.0
      )
    ),
    rules = s10V2Rules(atrStop = 12.5)
  )

  // Found by ga-optimisation-2026-12-25-0034-s10_v2_ga_refine.md (GA, starting from s10_v2). Changed: trend line, band average, deviation
  // length, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.059444 on the searched years, -3.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9153.34158, closed=1297, forced=2, win=67.77%, exp=7.057318, PF=1.498, DD=1.69%, Sharpe=2.739
  // 2025-12..2026-06, used to develop s10_v2: net=999.90356, closed=207, forced=1, win=67.63%, exp=4.830452, PF=1.408, DD=0.90%, Sharpe=2.554
  val s10_v2_optimized_v37 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 97, phase = 43, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 63),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 51)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 36)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 8.5)
  )

  // Found by ga-optimisation-2026-12-25-0047-s10_v2_ga_explore.md (GA, starting from s10_v2). Changed: trend line, band average, deviation
  // length, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.067296 on the searched years, -3.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9815.38133, closed=1299, forced=2, win=68.59%, exp=7.556106, PF=1.546, DD=1.63%, Sharpe=2.899
  // 2025-12..2026-06, used to develop s10_v2: net=1005.84200, closed=205, forced=1, win=67.32%, exp=4.906546, PF=1.414, DD=0.90%, Sharpe=2.910
  val s10_v2_optimized_v38 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 93, phase = -6, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 63),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 45)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 23)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 29.0
      )
    ),
    rules = s10V2Rules(atrStop = 8.5)
  )

  // Found by scga-optimisation-2026-12-25-0101-s10_v2_scga_explore.md (SCGA, starting from s10_v2). Changed: trend line, band average,
  // deviation length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound and stop
  // distance.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.166688 on the searched years, -3.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=10306.04284, closed=1611, forced=2, win=68.84%, exp=6.397295, PF=1.452, DD=1.63%, Sharpe=2.836
  // 2025-12..2026-06, used to develop s10_v2: net=1340.91451, closed=255, forced=1, win=69.80%, exp=5.258488, PF=1.429, DD=1.06%, Sharpe=2.821
  val s10_v2_optimized_v39 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 95, phase = 53, power = 3)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 63),
        stdDevLength = 50,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 17, smoothingType = ValueTransformation.SMA(length = 60)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 22)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 68.0,
        lowerBoundary = 31.0
      )
    ),
    rules = s10V2Rules(atrStop = 12.0)
  )

  // GA-optimized indicator params for s10 (rules unchanged). Top #1 and training fitness leader from
  // ga-optimisation-2026-09-17-0315-s10_shuffle.md
  // training 0.784496 -> validation 0.000000, retaining 0.0%, shuffled GA.
  // Final shortlist rank 1; training rank 1.
  // NOTHING SELECTED: no finalist scored above zero on data it was never searched against.
  // Retained for reference; the report records no constraint verdict for this candidate.
  // Oanda December–June net was 1182.87744 versus 1318.17923 for s10.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=2736.75589, closed=447, forced=2, win=68.23%, exp=6.122496, PF=1.459, DD=0.96%, Sharpe=2.491
  // 2024-07..2025-06: net=2557.49068, closed=419, forced=4, win=67.06%, exp=6.103796, PF=1.438, DD=0.95%, Sharpe=2.589
  // 2023-07..2025-06 pooled: net=5294.24656, closed=866, forced=6, win=67.67%, exp=6.113449, PF=1.449, DD=0.49%, Sharpe=2.591
  // 2025-12..2026-06: net=1182.87744, closed=232, forced=2, win=65.09%, exp=5.098610, PF=1.339, DD=1.82%, Sharpe=2.460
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
        transformation = ValueTransformation.RSI(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 36.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 8))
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

  // Best all-fold search fitness from ga-optimisation-2026-12-06-1523-s10_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 1.053198 and absolute validation fitness 0.000000. First seen in generation 147. Validation recorded 8 constraint
  // breaches.
  // Fitness changed by +0.537769 on search and +0.000000 on validation versus the target. Changes versus s10 were +0.426319 and +0.000000.
  // Selection versus s10_optimized: net +411.09 (required 120.00), drawdown -0.60 pp, winning months 3/4, cost-stressed net difference
  // +422.93.
  // Rejection reasons: absolute-fitness, positive-net-profit, stressed-net-profit, absolute-constraint.
  // Base retained under trial-v1. Diagnostic reference for batch evaluation.
  // Oanda batch (150 candles)
  // 2023-07..2024-06: net=2025.71282, closed=384, forced=1, win=70.31%, exp=5.275294, PF=1.500, DD=0.92%, Sharpe=2.206
  // 2024-07..2025-06: net=2281.38301, closed=372, forced=4, win=66.13%, exp=6.132750, PF=1.567, DD=1.35%, Sharpe=2.840
  // 2023-07..2025-06 pooled: net=4307.09584, closed=756, forced=5, win=68.25%, exp=5.697217, PF=1.533, DD=0.67%, Sharpe=2.550
  //   gross=5490.10454, costs=1183.00871
  // 2025-12..2026-06: net=1280.71350, closed=216, forced=2, win=65.28%, exp=5.929229, PF=1.496, DD=0.82%, Sharpe=4.239
  //   gross=1630.20664, costs=349.49314
  // Oanda net change vs s10_optimized at 150 candles: -517.31 first year, +18.04 second,
  // -499.27 pooled, +100.92 December–June.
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
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 34.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 12))
    ),
    rules = s10OptimizedRules(atrStop = 8.5)
  )

  // Found by ga-optimisation-2026-12-24-1553-s10_optimized_v21_ga_refine.md (GA, starting from s10_optimized_v21). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound
  // and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.719297 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=13834.13555, closed=1738, forced=4, win=66.92%, exp=7.959802, PF=1.508, DD=2.15%, Sharpe=2.254
  // 2025-12..2026-06, used to develop s10_v2: net=813.95107, closed=246, forced=3, win=68.70%, exp=3.308744, PF=1.209, DD=1.67%, Sharpe=1.281
  val s10_optimized_v32 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 66, phase = 60, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 48,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 52)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 21)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 58.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 12))
    ),
    rules = s10OptimizedRules(atrStop = 20.0)
  )

  // Found by ga-optimisation-2026-12-24-1609-s10_optimized_v21_ga_explore.md (GA, starting from s10_optimized_v21). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound,
  // momentum RSI and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.718505 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=13884.28306, closed=1763, forced=4, win=67.16%, exp=7.875373, PF=1.509, DD=2.33%, Sharpe=2.585
  // 2025-12..2026-06, used to develop s10_v2: net=278.87012, closed=245, forced=3, win=66.12%, exp=1.138245, PF=1.067, DD=1.81%, Sharpe=0.436
  val s10_optimized_v33 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 68, phase = 100, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 47,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 19, smoothingType = ValueTransformation.SMA(length = 46)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 20)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 58.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 7))
    ),
    rules = s10OptimizedRules(atrStop = 18.5)
  )

  // Found by scga-optimisation-2026-12-24-1624-s10_optimized_v21_scga_explore.md (SCGA, starting from s10_optimized_v21). Changed: trend
  // line, band average, deviation length, band multiplier, regime ATR, regime average, stop ATR, RSI length, upper RSI bound, lower RSI
  // bound, momentum RSI and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.675519 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=11192.48819, closed=1536, forced=4, win=71.16%, exp=7.286776, PF=1.672, DD=1.31%, Sharpe=3.043
  // 2025-12..2026-06, used to develop s10_v2: net=-155.94774, closed=187, forced=1, win=63.64%, exp=-0.833945, PF=0.930, DD=1.27%, Sharpe=-0.260
  val s10_optimized_v34 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 41, phase = 81, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 78),
        stdDevLength = 42,
        stdDevMultiplier = 3.3
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 7, smoothingType = ValueTransformation.SMA(length = 11)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 7)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 6),
        upperBoundary = 73.0,
        lowerBoundary = 37.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 9))
    ),
    rules = s10OptimizedRules(atrStop = 18.0)
  )

  // Found by ga-optimisation-2026-12-24-2201-s10_optimized_v21_ga_refine.md (GA, starting from s10_optimized_v21). Changed: trend line,
  // band average, deviation length, band multiplier, regime average, stop ATR, RSI length, upper RSI bound, lower RSI bound, momentum RSI
  // and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.042508 on the searched years, -1.971100 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7373.20513, closed=1739, forced=4, win=63.77%, exp=4.239911, PF=1.353, DD=2.64%, Sharpe=1.965
  // 2025-12..2026-06, used to develop s10_v2: net=1268.96029, closed=240, forced=2, win=70.00%, exp=5.287335, PF=1.583, DD=1.08%, Sharpe=2.475
  val s10_optimized_v35 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 77, phase = 56, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 48)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 9)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 62.0,
        lowerBoundary = 26.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 6))
    ),
    rules = s10OptimizedRules(atrStop = 11.5)
  )

  // Found by ga-optimisation-2026-12-24-2215-s10_optimized_v21_ga_explore.md (GA, starting from s10_optimized_v21). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, stop ATR, RSI length, upper RSI bound, lower RSI bound, momentum RSI and
  // stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.042570 on the searched years, -2.432200 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7598.84601, closed=1769, forced=4, win=63.71%, exp=4.295560, PF=1.351, DD=2.81%, Sharpe=1.969
  // 2025-12..2026-06, used to develop s10_v2: net=1107.16492, closed=254, forced=2, win=68.90%, exp=4.358917, PF=1.421, DD=0.97%, Sharpe=2.154
  val s10_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 79, phase = 69, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 37),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 21, smoothingType = ValueTransformation.SMA(length = 49)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 16)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 62.0,
        lowerBoundary = 26.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 13))
    ),
    rules = s10OptimizedRules(atrStop = 8.0)
  )

  // Found by scga-optimisation-2026-12-24-2229-s10_optimized_v21_scga_explore.md (SCGA, starting from s10_optimized_v21). Changed: trend
  // line, band average, deviation length, band multiplier, regime ATR, regime average, stop ATR, RSI length, lower RSI bound, momentum RSI
  // and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.200833 on the searched years, -1.239800 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=8312.84238, closed=1424, forced=4, win=67.28%, exp=5.837670, PF=1.455, DD=1.61%, Sharpe=2.928
  // 2025-12..2026-06, used to develop s10_v2: net=-201.28637, closed=187, forced=2, win=62.03%, exp=-1.076398, PF=0.930, DD=1.70%, Sharpe=-0.369
  val s10_optimized_v37 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 70, phase = 58, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 60),
        stdDevLength = 50,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 11, smoothingType = ValueTransformation.SMA(length = 21)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 34)),
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 6),
        upperBoundary = 64.0,
        lowerBoundary = 27.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 9))
    ),
    rules = s10OptimizedRules(atrStop = 13.0)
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
  // Price stop added during family consolidation. The exit checks the raw close against entry at 14 times current ATR(14).
  // The 2026-12-09 stop study and its original comparison are recorded in commit 3227ecff.
  // Oanda batch with price stop (100 candles)
  // 2023-07..2024-06: net=3596.70012, closed=671, forced=5, win=48.88%, exp=5.360209, PF=1.352, DD=1.47%, Sharpe=2.222
  // 2024-07..2025-06: net=391.28207, closed=674, forced=6, win=45.85%, exp=0.580537, PF=1.029, DD=1.76%, Sharpe=0.278
  // 2023-07..2025-06 pooled: net=3987.98219, closed=1345, forced=11, win=47.36%, exp=2.965043, PF=1.168, DD=0.86%, Sharpe=1.267
  //   gross=6114.68262, costs=2126.70043
  // 2025-12..2026-06: net=1801.09908, closed=374, forced=6, win=48.93%, exp=4.815773, PF=1.287, DD=1.80%, Sharpe=1.618
  //   gross=2401.15236, costs=600.05328
  // Net change vs the same strategy without the stop. First year -68.84, second year -108.09,
  // pooled -176.93, and December–June +2.64.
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
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 90.0,
        lowerBoundary = 14.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 47)),
      Indicator.VolatilityRegimeDetection(atrLength = 32, smoothingType = ValueTransformation.SMA(length = 23)),
      priceStopAtr,
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 14.0)
  )

  private def s1V2OptimizedRules(atrStop: Double): TradeStrategy = TradeStrategy(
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
          ),
          Rule.Condition.PriceMovedAgainstEntry(nAtr = atrStop)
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
  // Price stop added during family consolidation. The exit checks the raw close against entry at 14 times current ATR(14).
  // Oanda batch with price stop (100 candles)
  // 2023-07..2024-06: net=1254.02903, closed=757, forced=5, win=46.24%, exp=1.656577, PF=1.098, DD=2.20%, Sharpe=1.302
  // 2024-07..2025-06: net=2096.58131, closed=739, forced=6, win=45.87%, exp=2.837052, PF=1.158, DD=1.37%, Sharpe=1.636
  // 2023-07..2025-06 pooled: net=3350.61034, closed=1496, forced=11, win=46.06%, exp=2.239713, PF=1.129, DD=1.25%, Sharpe=1.496
  //   gross=5710.30167, costs=2359.69133
  // 2025-12..2026-06: net=453.36000, closed=420, forced=6, win=45.48%, exp=1.079429, PF=1.063, DD=2.00%, Sharpe=0.562
  //   gross=1122.81359, costs=669.45359
  // Net change vs the same strategy without the stop. First year -225.28, second year +108.71,
  // pooled -116.56, and December–June +69.68.
  val s1_v2_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 9, phase = -96, power = 7),
        line2Transformation = ValueTransformation.JMA(length = 7, phase = 45, power = 8)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 14),
        upperBoundary = 94.0,
        lowerBoundary = 24.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 50)),
      Indicator.VolatilityRegimeDetection(atrLength = 15, smoothingType = ValueTransformation.SMA(length = 35)),
      priceStopAtr,
      priceStopClose
    ),
    rules = s1_v2_optimized.rules
  )

  // Found by ga-optimisation-2026-12-24-2009-s1_v2_optimized_ga_refine.md (GA, starting from s1_v2_optimized). Changed: first line, second
  // line, RSI length, upper RSI bound, lower RSI bound, momentum RSI, regime ATR, regime average and stop ATR.
  // Reference only: not tested. Highest search score, final rank 3: old score 0.208202 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=4596.19958, closed=1860, forced=4, win=48.07%, exp=2.471075, PF=1.109, DD=6.33%, Sharpe=0.651
  // 2025-12..2026-06, used to develop s10_v2: net=220.67408, closed=231, forced=5, win=46.75%, exp=0.955299, PF=1.042, DD=1.96%, Sharpe=0.226
  val s1_v2_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 19, phase = 6, power = 9),
        line2Transformation = ValueTransformation.JMA(length = 6, phase = 27, power = 7)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 38),
        upperBoundary = 59.0,
        lowerBoundary = 24.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 32)),
      Indicator.VolatilityRegimeDetection(atrLength = 28, smoothingType = ValueTransformation.SMA(length = 52)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 9)),
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 14.0)
  )

  // Found by ga-optimisation-2026-12-24-2029-s1_v2_optimized_ga_explore.md (GA, starting from s1_v2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, momentum RSI, regime ATR, regime average, stop ATR and stop distance.
  // Reference only: not tested. Highest search score, final rank 3: old score 0.459907 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=8665.86304, closed=1407, forced=1, win=72.14%, exp=6.159107, PF=1.465, DD=2.45%, Sharpe=2.090
  // 2025-12..2026-06, used to develop s10_v2: net=-27.10056, closed=203, forced=1, win=69.95%, exp=-0.133500, PF=0.991, DD=1.32%, Sharpe=-0.034
  val s1_v2_optimized_v37 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 80, phase = -61, power = 6),
        line2Transformation = ValueTransformation.JMA(length = 32, phase = 81, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 67.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 50)),
      Indicator.VolatilityRegimeDetection(atrLength = 30, smoothingType = ValueTransformation.SMA(length = 27)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 11)),
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 19.0)
  )

  // Found by scga-optimisation-2026-12-24-2048-s1_v2_optimized_scga_explore.md (SCGA, starting from s1_v2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, momentum RSI, regime ATR, regime average, stop ATR and stop distance.
  // Reference only: failed the long-history test (t=-1.43). Final rank 1: old score 0.511539 on the searched years, 0.093168 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=8541.37232, closed=1622, forced=4, win=67.82%, exp=5.265951, PF=1.340, DD=2.75%, Sharpe=1.693
  // 2025-12..2026-06, used to develop s10_v2: net=-561.53077, closed=223, forced=1, win=66.37%, exp=-2.518075, PF=0.867, DD=2.02%, Sharpe=-1.140
  val s1_v2_optimized_v38 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 30, phase = 59, power = 3),
        line2Transformation = ValueTransformation.JMA(length = 88, phase = 82, power = 8)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 13),
        upperBoundary = 67.0,
        lowerBoundary = 36.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 25)),
      Indicator.VolatilityRegimeDetection(atrLength = 8, smoothingType = ValueTransformation.SMA(length = 8)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 24)),
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 17.0)
  )

  // Found by scga-optimisation-2026-12-24-2048-s1_v2_optimized_scga_explore.md (SCGA, starting from s1_v2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, momentum RSI, regime ATR, regime average and stop distance.
  // Reference only: not tested. Highest search score, final rank 9: old score 0.519866 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9385.06866, closed=1608, forced=5, win=68.60%, exp=5.836485, PF=1.398, DD=2.51%, Sharpe=1.690
  // 2025-12..2026-06, used to develop s10_v2: net=-211.84801, closed=226, forced=1, win=66.81%, exp=-0.937381, PF=0.947, DD=1.53%, Sharpe=-0.376
  val s1_v2_optimized_v39 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 30, phase = 59, power = 3),
        line2Transformation = ValueTransformation.JMA(length = 88, phase = 82, power = 8)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 13),
        upperBoundary = 66.0,
        lowerBoundary = 36.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 23)),
      Indicator.VolatilityRegimeDetection(atrLength = 7, smoothingType = ValueTransformation.SMA(length = 7)),
      priceStopAtr,
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 18.0)
  )

  // Found by ga-optimisation-2026-12-25-0155-s1_v2_optimized_ga_refine.md (GA, starting from s1_v2_optimized). Changed: first line, second
  // line, RSI length, upper RSI bound, lower RSI bound, regime ATR, regime average, stop ATR and stop distance.
  // Reference only: not tested. Highest search score, final rank 3: t-statistic score 2.000775 on the searched years, -0.709900 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=8978.52763, closed=3179, forced=1, win=62.16%, exp=2.824325, PF=1.298, DD=1.74%, Sharpe=2.191
  // 2025-12..2026-06, used to develop s10_v2: net=-840.85786, closed=468, forced=0, win=60.90%, exp=-1.796705, PF=0.831, DD=1.78%, Sharpe=-1.060
  val s1_v2_optimized_v40 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 9, phase = 53, power = 6),
        line2Transformation = ValueTransformation.JMA(length = 34, phase = 79, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 15),
        upperBoundary = 62.0,
        lowerBoundary = 45.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 47)),
      Indicator.VolatilityRegimeDetection(atrLength = 34, smoothingType = ValueTransformation.SMA(length = 35)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 34)),
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 12.5)
  )

  // Found by ga-optimisation-2026-12-25-0213-s1_v2_optimized_ga_explore.md (GA, starting from s1_v2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, momentum RSI, regime average, stop ATR and stop distance.
  // Reference only: not tested. Highest search score, final rank 3: t-statistic score 2.017600 on the searched years, -1.280500 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7498.21254, closed=1566, forced=2, win=66.99%, exp=4.788131, PF=1.384, DD=3.52%, Sharpe=1.893
  // 2025-12..2026-06, used to develop s10_v2: net=-496.84197, closed=239, forced=4, win=61.51%, exp=-2.078837, PF=0.843, DD=1.04%, Sharpe=-1.413
  val s1_v2_optimized_v41 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 24, phase = 58, power = 3),
        line2Transformation = ValueTransformation.JMA(length = 14, phase = -7, power = 7)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 73.0,
        lowerBoundary = 28.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 24)),
      Indicator.VolatilityRegimeDetection(atrLength = 32, smoothingType = ValueTransformation.SMA(length = 74)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 21)),
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 15.5)
  )

  // Found by scga-optimisation-2026-12-25-0231-s1_v2_optimized_scga_explore.md (SCGA, starting from s1_v2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, momentum RSI, regime ATR, regime average, stop ATR and stop distance.
  // Reference only: not tested. Highest search score, final rank 17: t-statistic score 2.028458 on the searched years, -0.260300 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7230.25997, closed=1604, forced=2, win=71.88%, exp=4.507643, PF=1.390, DD=2.74%, Sharpe=1.912
  // 2025-12..2026-06, used to develop s10_v2: net=651.83305, closed=221, forced=0, win=71.49%, exp=2.949471, PF=1.283, DD=1.00%, Sharpe=1.210
  val s1_v2_optimized_v42 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 10, phase = 84, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 24, phase = 37, power = 8)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 23),
        upperBoundary = 54.0,
        lowerBoundary = 43.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 20)),
      Indicator.VolatilityRegimeDetection(atrLength = 16, smoothingType = ValueTransformation.SMA(length = 42)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 32)),
      priceStopClose
    ),
    rules = s1V2OptimizedRules(atrStop = 17.5)
  )

  // GA-optimized indicator params for s2, which is no longer in this catalogue (rules unchanged). Champion from
  // ga-optimisation-2026-08-03-1755-s2.md (training 2.047228 -> validation 0.063279).
  // BREACHES 3 constraint(s) on validation data:
  //   - pair-month profit factor is 1.224584358662623739024413542690434, required >= 1.3
  //   - profit factor is 1.08474, required >= 1.2
  //   - profitable datasets is 0.333, required >= 0.667
  // On Oanda, the lineage reference was profitable in the first year and had December–June net of -1100.15261.
  // s2_optimized earned 1995.26628 in December–June.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=590.01479, closed=532, forced=3, win=64.85%, exp=1.109050, PF=1.068, DD=3.10%, Sharpe=0.408
  // 2024-07..2025-06: net=2467.68701, closed=599, forced=4, win=69.78%, exp=4.119678, PF=1.298, DD=2.43%, Sharpe=1.410
  // 2023-07..2025-06 pooled: net=3057.70180, closed=1131, forced=7, win=67.46%, exp=2.703538, PF=1.181, DD=1.57%, Sharpe=0.942
  // 2025-12..2026-06: net=-1100.15261, closed=315, forced=3, win=67.30%, exp=-3.492548, PF=0.815, DD=2.90%, Sharpe=-1.339
  val s2_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 38, phase = -41, power = 1),
        line2Transformation = ValueTransformation.JMA(length = 23, phase = 33, power = 6)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 16),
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
  // Archived Dukascopy net vs the replaced base: 3645.35433 vs 3708.07348 pooled and 1119.60856 vs 990.17144 December–June.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=-232.65717, closed=305, forced=1, win=64.92%, exp=-0.762810, PF=0.946, DD=1.26%, Sharpe=-0.396
  // 2024-07..2025-06: net=1281.29465, closed=296, forced=1, win=70.61%, exp=4.328698, PF=1.354, DD=0.93%, Sharpe=1.508
  // 2023-07..2025-06 pooled: net=1048.63748, closed=601, forced=2, win=67.72%, exp=1.744821, PF=1.132, DD=0.63%, Sharpe=0.703
  //   gross=1987.95723, costs=939.31975
  // 2025-12..2026-06: net=587.85109, closed=167, forced=2, win=70.06%, exp=3.520066, PF=1.308, DD=0.95%, Sharpe=1.285
  //   gross=852.97534, costs=265.12425
  val s4_optimized_v2 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 49, phase = -62, power = 1)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 28), atrLength = 21, atrMultiplier = 2.5),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 13),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 28, smoothingType = ValueTransformation.SMA(length = 48))
    ),
    rules = s4OptimizedV2Rules(trendAge = 1.hour)
  )

  // Best all-fold search fitness (final rank 8) from ga-optimisation-2026-12-09-2124-s4_optimized_v2_ga_explore.md (GA, shuffle=true).
  // Search fitness 0.523694, absolute validation fitness 0.264027. First seen in generation 110.
  // Validation recorded 2 constraint breaches.
  // Selection vs s4_optimized_v2. Net difference +629.98 (required 120.00), drawdown -0.71 pp,
  // winning months 3/4, and cost-stressed net difference +622.48.
  // Trial-v1 retained the base. The optimisation used Oanda test data with 100 candles.
  // 2023-07..2024-06: net=1252.79992, closed=341, forced=1, win=67.74%, exp=3.673900, PF=1.381, DD=0.51%, Sharpe=3.235
  // 2024-07..2025-06: net=2439.72549, closed=338, forced=0, win=72.19%, exp=7.218123, PF=1.764, DD=0.93%, Sharpe=2.410
  // 2023-07..2025-06 pooled: net=3692.52541, closed=679, forced=1, win=69.96%, exp=5.438182, PF=1.570, DD=0.46%, Sharpe=2.406
  //   gross=4761.94748, costs=1069.42207
  // 2025-12..2026-06: net=1239.60902, closed=216, forced=1, win=68.52%, exp=5.738931, PF=1.579, DD=0.64%, Sharpe=2.342
  //   gross=1581.05381, costs=341.44479
  // Oanda batch net change vs s4_optimized_v2 at 100 candles. First year +1485.46, second year +1158.43,
  // pooled +2643.89, and December–June +651.76.
  val s4_optimized_v20 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 67, phase = -46, power = 2)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 39),
        atrLength = 32,
        atrMultiplier = 2.9
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 13),
        upperBoundary = 69.0,
        lowerBoundary = 31.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 81))
    ),
    rules = s4OptimizedV2Rules(trendAge = 6.hours)
  )

  // Final rank 1 from scga-optimisation-2026-12-22-0235-s4_optimized_v20_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.461678, absolute validation fitness 0.221673. First seen in generation 104.
  // Validation recorded 4 constraint breaches. Fitness vs s4_optimized_v20: search +0.370612, validation +0.066243.
  // Selection vs s4_optimized_v20: net +60.12 (required 120.00), DD +0.16 pp, winning months 2/4, stressed net diff +57.80.
  // Rejected: net-improvement, drawdown-increase, winning-months, stressed-net-improvement, absolute-constraint.
  // BASE RETAINED under trial-v1 (objective Current/search-objective-v1). Diagnostic-only reference for batch evaluation.
  // Oanda batch (250 candles, simulation version 3)
  // 2023-07..2024-06: net=1080.94671, closed=290, forced=1, win=64.48%, exp=3.727402, PF=1.457, DD=0.40%, Sharpe=3.736
  // 2024-07..2025-06: net=1749.23083, closed=287, forced=1, win=66.55%, exp=6.094881, PF=1.708, DD=0.70%, Sharpe=2.425
  // 2023-07..2025-06 pooled: net=2936.80309, closed=598, forced=1, win=65.89%, exp=4.911042, PF=1.594, DD=0.68%, Sharpe=2.678
  //   gross=3873.00757, costs=936.20448, acctDD=3.33%
  // 2025-12..2026-06 (historical, reused for s10_v2 development): net=889.74448, closed=178, forced=0, win=64.05%, exp=4.998565, PF=1.561, DD=0.74%, Sharpe=1.468
  //   gross=1170.76074, costs=281.01626, acctDD=4.10%
  // Oanda net change vs s4_optimized_v20 (104 candles): +161.82 first year, +4.14 second, +105.28 pooled, +81.69 December–June.
  val s4_optimized_v24 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 91, phase = -97, power = 3)
      ),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 36),
        atrLength = 27,
        atrMultiplier = 2.8
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 68.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 24, smoothingType = ValueTransformation.SMA(length = 54))
    ),
    rules = s4OptimizedV2Rules(trendAge = 7.hours)
  )

  private def s4OptimizedV2Rules(trendAge: FiniteDuration): TradeStrategy = TradeStrategy(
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

  // Found by ga-optimisation-2026-12-24-1727-s4_optimized_v20_ga_refine.md (GA, starting from s4_optimized_v20). Changed: trend line,
  // channel EMA, channel ATR, upper RSI bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 13: old score 0.110720 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=1917.64314, closed=1153, forced=2, win=66.78%, exp=1.663177, PF=1.116, DD=5.14%, Sharpe=0.493
  // 2025-12..2026-06, used to develop s10_v2: net=559.09736, closed=156, forced=1, win=67.31%, exp=3.583957, PF=1.347, DD=0.93%, Sharpe=0.964
  val s4_optimized_v28 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 80, phase = -99, power = 2)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 36), atrLength = 20, atrMultiplier = 2.9),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 13),
        upperBoundary = 68.0,
        lowerBoundary = 31.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 14, smoothingType = ValueTransformation.SMA(length = 54))
    ),
    rules = s4OptimizedV2Rules(trendAge = 4.hours)
  )

  // Found by ga-optimisation-2026-12-24-1736-s4_optimized_v20_ga_explore.md (GA, starting from s4_optimized_v20). Changed: trend line,
  // channel EMA, channel ATR, channel multiplier, RSI length, upper RSI bound, lower RSI bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 2: old score 0.134847 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=1716.37731, closed=1559, forced=2, win=74.92%, exp=1.100948, PF=1.067, DD=6.21%, Sharpe=0.379
  // 2025-12..2026-06, used to develop s10_v2: net=95.67379, closed=241, forced=1, win=75.10%, exp=0.396987, PF=1.031, DD=1.91%, Sharpe=0.169
  val s4_optimized_v29 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 86, phase = -66, power = 1)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 34), atrLength = 28, atrMultiplier = 2.1),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 14),
        upperBoundary = 70.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 50))
    ),
    rules = s4OptimizedV2Rules(trendAge = 2.hours)
  )

  // Found by scga-optimisation-2026-12-24-1747-s4_optimized_v20_scga_explore.md (SCGA, starting from s4_optimized_v20). Changed: trend
  // line, channel EMA, channel ATR, channel multiplier, RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: failed the long-history test (t=-1.76). Final rank 1: old score 0.073021 on the searched years, 0.271693 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=55.62394, closed=1399, forced=0, win=56.18%, exp=0.039760, PF=1.003, DD=5.93%, Sharpe=0.022
  // 2025-12..2026-06, used to develop s10_v2: net=527.99820, closed=204, forced=1, win=62.26%, exp=2.588226, PF=1.292, DD=0.97%, Sharpe=1.636
  val s4_optimized_v30 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 79, phase = -100, power = 1)),
      Indicator.KeltnerChannel(
        source = ValueSource.Close,
        middleBand = ValueTransformation.EMA(length = 100),
        atrLength = 30,
        atrMultiplier = 3.7
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 77.0,
        lowerBoundary = 50.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 19, smoothingType = ValueTransformation.SMA(length = 44))
    ),
    rules = s4OptimizedV2Rules(trendAge = 6.hours)
  )

  // Found by scga-optimisation-2026-12-24-1747-s4_optimized_v20_scga_explore.md (SCGA, starting from s4_optimized_v20). Changed: trend
  // line, channel EMA, channel ATR, channel multiplier, RSI length, upper RSI bound, lower RSI bound, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 4: old score 0.172455 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=2581.19948, closed=1132, forced=1, win=63.87%, exp=2.280212, PF=1.197, DD=3.98%, Sharpe=0.829
  // 2025-12..2026-06, used to develop s10_v2: net=439.40179, closed=153, forced=0, win=66.67%, exp=2.871907, PF=1.295, DD=0.99%, Sharpe=1.066
  val s4_optimized_v31 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 75, phase = -52, power = 1)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 36), atrLength = 36, atrMultiplier = 2.8),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 77.0,
        lowerBoundary = 36.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 55))
    ),
    rules = s4OptimizedV2Rules(trendAge = 1.hour)
  )

  // Found by ga-optimisation-2026-12-24-2328-s4_optimized_v20_ga_refine.md (GA, starting from s4_optimized_v20). Changed: trend line,
  // channel EMA, channel ATR, channel multiplier, upper RSI bound, lower RSI bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 0.913790 on the searched years, -0.730700 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=1171.08038, closed=1232, forced=1, win=62.50%, exp=0.950552, PF=1.072, DD=4.70%, Sharpe=0.334
  // 2025-12..2026-06, used to develop s10_v2: net=692.78510, closed=166, forced=0, win=64.46%, exp=4.173404, PF=1.445, DD=0.80%, Sharpe=1.373
  val s4_optimized_v32 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 61, phase = -27, power = 2)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 36), atrLength = 31, atrMultiplier = 2.8),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 13),
        upperBoundary = 68.0,
        lowerBoundary = 33.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 17, smoothingType = ValueTransformation.SMA(length = 51))
    ),
    rules = s4OptimizedV2Rules(trendAge = 3.hours)
  )

  // Found by ga-optimisation-2026-12-24-2337-s4_optimized_v20_ga_explore.md (GA, starting from s4_optimized_v20). Changed: trend line,
  // channel EMA, channel ATR, RSI length, upper RSI bound, lower RSI bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 1.051246 on the searched years, -0.950400 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=2111.78525, closed=1150, forced=0, win=61.30%, exp=1.836335, PF=1.151, DD=3.41%, Sharpe=0.633
  // 2025-12..2026-06, used to develop s10_v2: net=765.73547, closed=145, forced=0, win=62.76%, exp=5.280934, PF=1.601, DD=0.60%, Sharpe=1.665
  val s4_optimized_v33 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 61, phase = -68, power = 2)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 37), atrLength = 28, atrMultiplier = 2.9),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 72.0,
        lowerBoundary = 35.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 18, smoothingType = ValueTransformation.SMA(length = 50))
    ),
    rules = s4OptimizedV2Rules(trendAge = 7.hours)
  )

  // Found by scga-optimisation-2026-12-24-2346-s4_optimized_v20_scga_explore.md (SCGA, starting from s4_optimized_v20). Changed: trend
  // line, channel EMA, channel ATR, channel multiplier, RSI length, upper RSI bound, lower RSI bound, regime ATR, regime average and trend
  // age.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 1.012313 on the searched years, -1.327500 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=2327.66062, closed=1209, forced=0, win=64.52%, exp=1.925278, PF=1.151, DD=2.20%, Sharpe=0.806
  // 2025-12..2026-06, used to develop s10_v2: net=232.59770, closed=160, forced=0, win=65.63%, exp=1.453736, PF=1.133, DD=0.78%, Sharpe=0.590
  val s4_optimized_v34 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 78, phase = -45, power = 3)),
      Indicator
        .KeltnerChannel(source = ValueSource.Close, middleBand = ValueTransformation.EMA(length = 35), atrLength = 27, atrMultiplier = 2.8),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 72.0,
        lowerBoundary = 26.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 10, smoothingType = ValueTransformation.SMA(length = 21))
    ),
    rules = s4OptimizedV2Rules(trendAge = 1.hour)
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
  // It was the top champion of that Dukascopy batch and led the catalogue on December–June profit factor (2.079) and Sharpe (4.131),
  // with 0.49% drawdown. It beat the original s5_optimized on both corpora, with net of 4222 vs 3089 in sample and 1607 vs 705 out.
  // Its holdout PF exceeded its in-sample PF. It kept its `_v2` suffix when that base was deleted.
  // Its GA fitness said none of this: 0.106525 on validation with five breached constraints, ninth of the fourteen champions measured. The
  // previous batch's s5 champion taught the same lesson from the same base, which makes this the s5 family's pattern rather than one fluke.
  // Price stop added during family consolidation. The exit checks the raw close against entry at 14 times current ATR(14).
  // Oanda batch with price stop (100 candles)
  // 2023-07..2024-06: net=954.62437, closed=281, forced=3, win=61.92%, exp=3.397240, PF=1.267, DD=1.28%, Sharpe=1.281
  // 2024-07..2025-06: net=1740.06447, closed=258, forced=2, win=69.38%, exp=6.744436, PF=1.583, DD=0.65%, Sharpe=3.813
  // 2023-07..2025-06 pooled: net=2694.68884, closed=539, forced=5, win=65.49%, exp=4.999423, PF=1.411, DD=0.65%, Sharpe=2.171
  //   gross=3536.54877, costs=841.85994
  // 2025-12..2026-06: net=950.65977, closed=150, forced=0, win=67.33%, exp=6.337732, PF=1.517, DD=0.71%, Sharpe=3.168
  //   gross=1189.86782, costs=239.20806
  // Net change vs the same strategy without the stop. First year -110.42, second year -44.38,
  // pooled -154.80, and December–June -9.95.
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
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      ),
      Indicator.ValueTracking(
        role = ValueRole.Momentum,
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8)
      ),
      priceStopAtr,
      priceStopClose
    ),
    rules = s5Rules(atrStop = 14.0)
  )

  private def s5Rules(atrStop: Double): TradeStrategy = TradeStrategy(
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
          ),
          Rule.Condition.PriceMovedAgainstEntry(nAtr = atrStop)
        )
      )
    )
  )

  // S6: Bollinger re-entry and squeeze breakout, banked at the opposite momentum extreme.
  //
  // Two ways in, sharing one exit. The breakout leg is s5's: with the slow JMA trend up and ATR below its own average, a close
  // through the upper band is a squeeze resolving in the trend's direction. The reversion leg is the earner: price that has been
  // outside the lower band closing back inside it, while RSI is turning up, is an overextension being given up. Both are exited the
  // same way, when RSI crosses into the zone opposite the position - the only exit here, and the one the profit comes from.
  //
  // The original Dukascopy study measured three departures from s5_optimized_v2 independently. It summed net from both search years
  // using trend 80 / ATR 20 / SMA 50 / mult 2.6 / RSI 11 66-30 with the trend exit in place. That default comparison earned 6287.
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
  // The Dukascopy grid required a profit in each search year. Four other strategies cleared that bar in the original comparison
  // (s5_optimized_v2, s2_optimized_v2, s12_optimized and s12). s6 led that comparison on pooled net.
  //
  // Not GA-optimized, hence no _optimized suffix and no report to link to. A 27-point one-at-a-time perturbation sweep around the
  // chosen parameters (trend length, band length, deviation length, band multiplier, RSI length, and the squeeze pair) left every
  // variant profitable in both searched years, in a band of 3863 to 7269 in-sample net. The band multiplier is the one sensitive
  // parameter: 2.6 earns 7362, 2.5 earns 4635 and 2.4 earns 3863, mostly by collapsing the second year. Treat 2.6 as fitted and the
  // rest as structural.
  //
  // In the original Dukascopy comparison, s6 averaged 307 per month in the search years and 74 across validation and the holdout.
  // s2_optimized averaged 243 and 345, respectively. The s6 profit factor was above 1 in all four periods (1.69, 1.64, 1.11, 1.16).
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=3721.71573, closed=351, forced=5, win=68.38%, exp=10.603179, PF=1.660, DD=1.47%, Sharpe=2.557
  // 2024-07..2025-06: net=2740.82605, closed=329, forced=4, win=66.87%, exp=8.330778, PF=1.485, DD=1.60%, Sharpe=2.184
  // 2023-07..2025-06 pooled: net=6462.54178, closed=680, forced=9, win=67.65%, exp=9.503738, PF=1.572, DD=0.79%, Sharpe=2.420
  // 2025-12..2026-06: net=627.12056, closed=179, forced=2, win=67.04%, exp=3.503467, PF=1.178, DD=1.93%, Sharpe=1.048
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
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      ),
      // MomentumIs compares successive readings from this tracker. RSI lengths 5, 8 and 12 agree on direction
      // bar to bar and score identically.
      Indicator.ValueTracking(
        role = ValueRole.Momentum,
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8)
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

  // S13: CMF-confirmed Bollinger re-entry and trend-aligned squeeze breakout, exited at an RSI extreme.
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
  // In the Dukascopy promotion run against the original s13, December–June net fell to 655.02388 from 685.30228 and pooled net
  // rose to 7077.95462 from 5951.97849.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=2933.06421, closed=300, forced=1, win=72.33%, exp=9.776881, PF=1.880, DD=1.32%, Sharpe=2.598
  // 2024-07..2025-06: net=2990.35562, closed=300, forced=1, win=69.33%, exp=9.967852, PF=1.800, DD=1.29%, Sharpe=2.923
  // 2023-07..2025-06 pooled: net=5923.41983, closed=600, forced=2, win=70.83%, exp=9.872366, PF=1.838, DD=0.66%, Sharpe=2.811
  // 2025-12..2026-06: net=877.44134, closed=156, forced=2, win=65.39%, exp=5.624624, PF=1.399, DD=0.88%, Sharpe=1.869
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
        transformation = ValueTransformation.RSI(length = 8),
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=2071.15399, closed=392, forced=0, win=64.54%, exp=5.283556, PF=1.537, DD=0.81%, Sharpe=2.977
  // 2024-07..2025-06: net=2549.23873, closed=370, forced=3, win=66.76%, exp=6.889834, PF=1.662, DD=0.92%, Sharpe=2.960
  // 2023-07..2025-06 pooled: net=4620.39273, closed=762, forced=3, win=65.62%, exp=6.063508, PF=1.599, DD=0.46%, Sharpe=3.010
  //   gross=5811.01085, costs=1190.61813, s13 net=5923.41983
  // 2025-12..2026-06: net=1371.62585, closed=216, forced=2, win=68.52%, exp=6.350120, PF=1.682, DD=1.12%, Sharpe=4.031
  //   gross=1717.30357, costs=345.67772, s13 net=877.44134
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
        transformation = ValueTransformation.RSI(length = 6),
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

  // Found by ga-optimisation-2026-12-24-1926-s13_ga_refine.md (GA, starting from s13). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound and lower RSI bound.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.662131 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=12024.31060, closed=1677, forced=4, win=66.85%, exp=7.170132, PF=1.498, DD=2.05%, Sharpe=2.709
  // 2025-12..2026-06, used to develop s10_v2: net=270.39449, closed=241, forced=2, win=64.73%, exp=1.121969, PF=1.070, DD=1.35%, Sharpe=0.445
  val s13_optimized_v34 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 80, phase = -74, power = 3)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 64),
        stdDevLength = 49,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 18, smoothingType = ValueTransformation.SMA(length = 48)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 9),
        upperBoundary = 60.0,
        lowerBoundary = 31.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 20))
    ),
    rules = s13.rules
  )

  // Found by ga-optimisation-2026-12-24-1940-s13_ga_explore.md (GA, starting from s13). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, upper RSI bound and lower RSI bound.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.679976 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=11646.94501, closed=1715, forced=3, win=67.99%, exp=6.791222, PF=1.502, DD=2.53%, Sharpe=2.854
  // 2025-12..2026-06, used to develop s10_v2: net=323.25759, closed=247, forced=1, win=63.56%, exp=1.308735, PF=1.092, DD=1.74%, Sharpe=0.718
  val s13_optimized_v35 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 81, phase = -22, power = 4)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 64),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 18, smoothingType = ValueTransformation.SMA(length = 47)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 66.0,
        lowerBoundary = 34.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 20))
    ),
    rules = s13.rules
  )

  // Found by scga-optimisation-2026-12-24-1954-s13_scga_explore.md (SCGA, starting from s13). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum CMF.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.762291 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9800.20854, closed=1379, forced=1, win=69.62%, exp=7.106750, PF=1.696, DD=1.25%, Sharpe=2.642
  // 2025-12..2026-06, used to develop s10_v2: net=373.39149, closed=185, forced=1, win=62.16%, exp=2.018332, PF=1.183, DD=1.07%, Sharpe=0.991
  val s13_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 55, phase = 32, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 90),
        stdDevLength = 49,
        stdDevMultiplier = 3.3
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 19, smoothingType = ValueTransformation.SMA(length = 44)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 78.0,
        lowerBoundary = 37.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 28))
    ),
    rules = s13.rules
  )

  // Found by ga-optimisation-2026-12-25-0115-s13_ga_refine.md (GA, starting from s13). Changed: trend line, band average, deviation
  // length, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum CMF.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.168342 on the searched years, -3.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9527.86756, closed=1622, forced=3, win=68.37%, exp=5.874148, PF=1.448, DD=1.61%, Sharpe=2.575
  // 2025-12..2026-06, used to develop s10_v2: net=-305.39376, closed=217, forced=2, win=67.28%, exp=-1.407345, PF=0.915, DD=1.68%, Sharpe=-0.431
  val s13_optimized_v37 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 92, phase = -48, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 68),
        stdDevLength = 47,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 25, smoothingType = ValueTransformation.SMA(length = 22)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 22))
    ),
    rules = s13.rules
  )

  // Found by ga-optimisation-2026-12-25-0128-s13_ga_explore.md (GA, starting from s13). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum CMF.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.117475 on the searched years, -2.230800 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9195.26134, closed=1566, forced=4, win=67.11%, exp=5.871814, PF=1.445, DD=2.16%, Sharpe=2.216
  // 2025-12..2026-06, used to develop s10_v2: net=599.45158, closed=227, forced=2, win=66.52%, exp=2.640756, PF=1.199, DD=1.50%, Sharpe=1.203
  val s13_optimized_v38 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 87, phase = -30, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 46),
        stdDevLength = 45,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 51)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 67.0,
        lowerBoundary = 21.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 25))
    ),
    rules = s13.rules
  )

  // Found by scga-optimisation-2026-12-25-0141-s13_scga_explore.md (SCGA, starting from s13). Changed: trend line, band average, deviation
  // length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum CMF.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 2.218079 on the searched years, -1.496100 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=10288.01968, closed=1643, forced=3, win=67.86%, exp=6.261728, PF=1.498, DD=1.36%, Sharpe=3.208
  // 2025-12..2026-06, used to develop s10_v2: net=513.76546, closed=239, forced=1, win=64.02%, exp=2.149646, PF=1.179, DD=1.29%, Sharpe=1.091
  val s13_optimized_v39 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 24, phase = -47, power = 3)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 63),
        stdDevLength = 50,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 13, smoothingType = ValueTransformation.SMA(length = 20)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 6),
        upperBoundary = 66.0,
        lowerBoundary = 28.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.CMF(length = 27))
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
  // Earlier CMF trend-confirmation design. s13 uses volume with channel entries and RSI exits.
  // Oanda December–June net was -523.27839 (PF 0.847) versus 1013.82246 for s12_optimized. The earlier s12 variants also lost money
  // in the Dukascopy December–June run. See docs/ga-promotions-2026-10-29.md for that comparison and the selection rejection.
  // Included in BatchBacktester and scheduled for renewed optimisation at the user's request on 2026-10-21.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=1394.42476, closed=147, forced=1, win=51.02%, exp=9.485883, PF=1.381, DD=1.30%, Sharpe=1.184
  // 2024-07..2025-06: net=1739.37631, closed=148, forced=4, win=47.30%, exp=11.752543, PF=1.312, DD=2.45%, Sharpe=0.850
  // 2023-07..2025-06 pooled: net=3133.80107, closed=295, forced=5, win=49.15%, exp=10.623054, PF=1.340, DD=1.24%, Sharpe=0.954
  // 2025-12..2026-06: net=-523.27839, closed=82, forced=5, win=42.68%, exp=-6.381444, PF=0.847, DD=2.04%, Sharpe=-1.043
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
    rules = s12Rules(trendAge = 1.hour)
  )

  private def s12Rules(trendAge: FiniteDuration): TradeStrategy = TradeStrategy(
    openRules = List(
      Rule(
        action = TradeAction.OpenLong,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.trendIsUpward,
          Rule.Condition.TrendActiveFor(trendAge),
          Rule.Condition.momentumEnteredOverbought, // CMF crossed above upper boundary
          Rule.Condition.volatilityIsLow
        )
      ),
      Rule(
        action = TradeAction.OpenShort,
        conditions = Rule.Condition.allOf(
          Rule.Condition.NoPosition,
          Rule.Condition.trendIsDownward,
          Rule.Condition.TrendActiveFor(trendAge),
          Rule.Condition.momentumEnteredOversold, // CMF crossed below lower boundary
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=-389.53754, closed=365, forced=1, win=35.89%, exp=-1.067226, PF=0.930, DD=1.68%, Sharpe=-0.616
  // 2024-07..2025-06: net=2409.67771, closed=340, forced=3, win=42.65%, exp=7.087287, PF=1.476, DD=1.03%, Sharpe=2.312
  // 2023-07..2025-06 pooled: net=2020.14017, closed=705, forced=4, win=39.15%, exp=2.865447, PF=1.190, DD=0.84%, Sharpe=1.073
  //   gross=3123.90457, costs=1103.76440, s12 net=3133.80107
  // 2025-12..2026-06: net=1013.82246, closed=202, forced=4, win=41.09%, exp=5.018923, PF=1.320, DD=0.78%, Sharpe=2.680
  //   gross=1337.00181, costs=323.17935, s12 net=-523.27839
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
    rules = s12Rules(trendAge = 4.hours)
  )

  // Found by ga-optimisation-2026-12-24-2108-s12_optimized_ga_refine.md (GA, starting from s12_optimized). Changed: trend line, upper CMF
  // bound, lower CMF bound, regime ATR, regime average and trend age.
  // Reference only: failed the long-history test (t=-1.65). Final rank 1: old score 0.075576 on the searched years, 0.086419 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=84.50785, closed=1454, forced=2, win=37.55%, exp=0.058121, PF=1.004, DD=5.32%, Sharpe=0.030
  // 2025-12..2026-06, used to develop s10_v2: net=4.95582, closed=182, forced=0, win=32.97%, exp=0.027230, PF=1.002, DD=1.59%, Sharpe=0.016
  val s12_optimized_v19 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 18)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.34,
        lowerBoundary = -0.06
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 20, smoothingType = ValueTransformation.SMA(length = 47))
    ),
    rules = s12Rules(trendAge = 9.hours)
  )

  // Found by ga-optimisation-2026-12-24-2108-s12_optimized_ga_refine.md (GA, starting from s12_optimized). Changed: trend line, upper CMF
  // bound, lower CMF bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 14: old score 0.079793 on the searched years, 0.008509 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=-190.12204, closed=1446, forced=3, win=36.93%, exp=-0.131481, PF=0.991, DD=4.76%, Sharpe=-0.038
  // 2025-12..2026-06, used to develop s10_v2: net=20.70678, closed=191, forced=0, win=33.51%, exp=0.108412, PF=1.009, DD=1.64%, Sharpe=0.035
  val s12_optimized_v20 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 19)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.34,
        lowerBoundary = -0.06
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 17, smoothingType = ValueTransformation.SMA(length = 53))
    ),
    rules = s12Rules(trendAge = 9.hours)
  )

  // Found by ga-optimisation-2026-12-24-2113-s12_optimized_ga_explore.md (GA, starting from s12_optimized). Changed: trend line, CMF
  // length, upper CMF bound, lower CMF bound, regime ATR, regime average and trend age.
  // Reference only: failed the long-history test (t=-1.92). Final rank 1: old score 0.079648 on the searched years, 0.005355 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=149.08167, closed=1811, forced=1, win=35.17%, exp=0.082320, PF=1.006, DD=5.44%, Sharpe=0.043
  // 2025-12..2026-06, used to develop s10_v2: net=-338.02942, closed=217, forced=1, win=31.80%, exp=-1.557739, PF=0.879, DD=1.57%, Sharpe=-0.445
  val s12_optimized_v21 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 18)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 14),
        upperBoundary = 0.26,
        lowerBoundary = -0.04
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 16, smoothingType = ValueTransformation.SMA(length = 47))
    ),
    rules = s12Rules(trendAge = 7.hours)
  )

  // Found by ga-optimisation-2026-12-24-2113-s12_optimized_ga_explore.md (GA, starting from s12_optimized). Changed: trend line, CMF
  // length, upper CMF bound, lower CMF bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 12: old score 0.082838 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=542.86993, closed=1882, forced=1, win=35.28%, exp=0.288454, PF=1.020, DD=5.35%, Sharpe=0.126
  // 2025-12..2026-06, used to develop s10_v2: net=-201.96784, closed=239, forced=0, win=33.89%, exp=-0.845054, PF=0.933, DD=1.77%, Sharpe=-0.283
  val s12_optimized_v22 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 18)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 14),
        upperBoundary = 0.26,
        lowerBoundary = -0.06
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 12, smoothingType = ValueTransformation.SMA(length = 47))
    ),
    rules = s12Rules(trendAge = 6.hours)
  )

  // Found by ga-optimisation-2026-12-25-0250-s12_optimized_ga_refine.md (GA, starting from s12_optimized). Changed: CMF length, upper CMF
  // bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 0.576739 on the searched years, -1.684700 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=341.02284, closed=1367, forced=1, win=33.14%, exp=0.249468, PF=1.025, DD=3.91%, Sharpe=0.128
  // 2025-12..2026-06, used to develop s10_v2: net=202.76067, closed=210, forced=0, win=37.62%, exp=0.965527, PF=1.108, DD=0.55%, Sharpe=0.578
  val s12_optimized_v23 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 11)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 10),
        upperBoundary = 0.28,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 12, smoothingType = ValueTransformation.SMA(length = 32))
    ),
    rules = s12Rules(trendAge = 9.hours)
  )

  // Found by ga-optimisation-2026-12-25-0253-s12_optimized_ga_explore.md (GA, starting from s12_optimized). Changed: trend line, upper CMF
  // bound, lower CMF bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Final rank 1 and highest search score: t-statistic score 0.626628 on the searched years, -0.308200 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=1628.35520, closed=1096, forced=1, win=36.86%, exp=1.485726, PF=1.129, DD=1.62%, Sharpe=0.701
  // 2025-12..2026-06, used to develop s10_v2: net=63.98655, closed=149, forced=0, win=32.22%, exp=0.429440, PF=1.042, DD=0.98%, Sharpe=0.123
  val s12_optimized_v24 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 15)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 13),
        upperBoundary = 0.2,
        lowerBoundary = 0.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 34))
    ),
    rules = s12Rules(trendAge = 16.hours)
  )

  // Found by scga-optimisation-2026-12-25-0258-s12_optimized_scga_explore.md (SCGA, starting from s12_optimized). Changed: trend line, CMF
  // length, upper CMF bound, lower CMF bound, regime ATR, regime average and trend age.
  // Reference only: failed the long-history test (t=-0.43). Final rank 1: t-statistic score 0.242243 on the searched years, 0.315181 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=1417.42988, closed=912, forced=0, win=34.87%, exp=1.554199, PF=1.124, DD=2.32%, Sharpe=0.609
  // 2025-12..2026-06, used to develop s10_v2: net=-640.62360, closed=154, forced=0, win=26.62%, exp=-4.159894, PF=0.689, DD=1.26%, Sharpe=-1.670
  val s12_optimized_v25 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 17)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 25),
        upperBoundary = 0.46,
        lowerBoundary = 0.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 5, smoothingType = ValueTransformation.SMA(length = 5))
    ),
    rules = s12Rules(trendAge = 0.hours)
  )

  // Found by scga-optimisation-2026-12-25-0258-s12_optimized_scga_explore.md (SCGA, starting from s12_optimized). Changed: trend line, CMF
  // length, upper CMF bound, regime ATR, regime average and trend age.
  // Reference only: not tested. Highest search score, final rank 3: t-statistic score 0.694380 on the searched years, -1.476300 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=2289.75075, closed=1372, forced=1, win=36.74%, exp=1.668915, PF=1.136, DD=2.48%, Sharpe=0.731
  // 2025-12..2026-06, used to develop s10_v2: net=-381.45980, closed=190, forced=0, win=33.16%, exp=-2.007683, PF=0.835, DD=1.63%, Sharpe=-0.699
  val s12_optimized_v26 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.IchimokuKijunSen(length = 18)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.CMF(length = 31),
        upperBoundary = 0.16,
        lowerBoundary = -0.02
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 9, smoothingType = ValueTransformation.SMA(length = 7))
    ),
    rules = s12Rules(trendAge = 9.hours)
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
  // In the Dukascopy promotion run against the previous s6_optimized, December–June net rose to 1000.26582 from 663.08878 and
  // pooled net fell to 5787.60378 from 6242.07098.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=3456.77957, closed=433, forced=0, win=69.52%, exp=7.983325, PF=1.863, DD=0.93%, Sharpe=4.612
  // 2024-07..2025-06: net=2445.51759, closed=397, forced=4, win=67.00%, exp=6.159994, PF=1.567, DD=1.25%, Sharpe=2.570
  // 2023-07..2025-06 pooled: net=5902.29716, closed=830, forced=4, win=68.31%, exp=7.111201, PF=1.710, DD=0.62%, Sharpe=3.483
  // 2025-12..2026-06: net=724.07501, closed=227, forced=1, win=68.72%, exp=3.189758, PF=1.244, DD=2.25%, Sharpe=1.151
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
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 5))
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

  // Final rank 1 from ga-optimisation-2026-12-09-2202-s6_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.094434, absolute validation fitness 0.112287. First seen in generation 0.
  // Validation recorded 3 constraint breaches.
  // Selection vs s6_optimized. Net difference +470.15 (required 120.00), drawdown +0.12 pp,
  // winning months 2/4, and cost-stressed net difference +486.19.
  // Final rank 1 from scga-optimisation-2026-12-09-2246-s6_optimized_scga_explore.md (SCGA, shuffle=true).
  // Search fitness 0.094434, absolute validation fitness 0.112287. First seen in generation 0.
  // Validation recorded 3 constraint breaches.
  // Selection vs s6_optimized. Net difference +470.15 (required 120.00), drawdown +0.12 pp,
  // winning months 2/4, and cost-stressed net difference +486.19.
  // Trial-v1 retained the base. The optimisation used Oanda test data with 100 candles.
  // 2023-07..2024-06: net=3088.52068, closed=356, forced=5, win=69.10%, exp=8.675620, PF=1.531, DD=1.55%, Sharpe=2.348
  // 2024-07..2025-06: net=1915.16754, closed=332, forced=4, win=67.17%, exp=5.768577, PF=1.319, DD=1.75%, Sharpe=1.501
  // 2023-07..2025-06 pooled: net=5003.68822, closed=688, forced=9, win=68.17%, exp=7.272803, PF=1.423, DD=0.87%, Sharpe=1.958
  //   gross=6078.85127, costs=1075.16305
  // 2025-12..2026-06: net=1351.16465, closed=188, forced=1, win=71.81%, exp=7.187046, PF=1.428, DD=1.73%, Sharpe=2.158
  //   gross=1656.95523, costs=305.79058
  // Oanda batch net change vs s6_optimized at 100 candles. First year -368.26, second year -530.35,
  // pooled -898.61, and December–June +627.09.
  val s6_optimized_v25 = s6_optimized.copy(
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
      Indicator.VolatilityRegimeDetection(atrLength = 28, smoothingType = ValueTransformation.SMA(length = 63)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 66.0,
        lowerBoundary = 30.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 8))
    )
  )

  // Best all-fold search fitness (final rank 3) from ga-optimisation-2026-12-09-2202-s6_optimized_ga_refine.md (GA, shuffle=false).
  // Search fitness 0.968805, absolute validation fitness 0.000000. First seen in generation 107.
  // Validation recorded 9 constraint breaches.
  // Selection vs s6_optimized. Net difference +80.25 (required 120.00), drawdown +0.21 pp,
  // winning months 2/4, and cost-stressed net difference +76.04.
  // Trial-v1 retained the base. The optimisation used Oanda test data with 100 candles.
  // 2023-07..2024-06: net=3237.18017, closed=440, forced=1, win=70.00%, exp=7.357228, PF=1.779, DD=0.85%, Sharpe=4.562
  // 2024-07..2025-06: net=2686.34101, closed=405, forced=4, win=66.67%, exp=6.632941, PF=1.627, DD=1.25%, Sharpe=3.111
  // 2023-07..2025-06 pooled: net=5923.52117, closed=845, forced=5, win=68.40%, exp=7.010084, PF=1.702, DD=0.62%, Sharpe=3.821
  //   gross=7244.76756, costs=1321.24638
  // 2025-12..2026-06: net=1045.15022, closed=222, forced=1, win=68.02%, exp=4.707884, PF=1.369, DD=2.36%, Sharpe=1.405
  //   gross=1401.84979, costs=356.69957
  // Oanda batch net change vs s6_optimized at 100 candles. First year -219.60, second year +240.82,
  // pooled +21.22, and December–June +321.08.
  val s6_optimized_v28 = s6_optimized.copy(
    indicator = Indicator.compositeAnyOf(
      Indicator.TrendChangeDetection(
        source = ValueSource.HLC3,
        transformation = ValueTransformation.JMA(length = 78, phase = -9, power = 1)
      ),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 73)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 64.0,
        lowerBoundary = 32.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 7))
    )
  )

  // Found by ga-optimisation-2026-12-24-1758-s6_optimized_v28_ga_refine.md (GA, starting from s6_optimized_v28). Changed: trend line, band
  // average, deviation length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum RSI.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.691970 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=13639.21726, closed=1749, forced=4, win=66.78%, exp=7.798295, PF=1.504, DD=2.37%, Sharpe=2.527
  // 2025-12..2026-06, used to develop s10_v2: net=215.33471, closed=244, forced=3, win=65.98%, exp=0.882519, PF=1.052, DD=1.89%, Sharpe=0.332
  val s6_optimized_v34 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 63, phase = 87, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 47,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 18, smoothingType = ValueTransformation.SMA(length = 47)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 58.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 5))
    ),
    rules = s6_optimized.rules
  )

  // Found by ga-optimisation-2026-12-24-1811-s6_optimized_v28_ga_explore.md (GA, starting from s6_optimized_v28). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum
  // RSI.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.649054 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=12467.20919, closed=1702, forced=4, win=66.75%, exp=7.325035, PF=1.454, DD=2.09%, Sharpe=2.227
  // 2025-12..2026-06, used to develop s10_v2: net=613.93727, closed=238, forced=3, win=67.65%, exp=2.579568, PF=1.155, DD=1.81%, Sharpe=0.880
  val s6_optimized_v35 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 66, phase = 60, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 48,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 21, smoothingType = ValueTransformation.SMA(length = 55)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 10),
        upperBoundary = 60.0,
        lowerBoundary = 31.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 6))
    ),
    rules = s6_optimized.rules
  )

  // Found by scga-optimisation-2026-12-24-1826-s6_optimized_v28_scga_explore.md (SCGA, starting from s6_optimized_v28). Changed: trend
  // line, band average, deviation length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound and lower RSI bound.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.686477 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=13491.30433, closed=1759, forced=4, win=66.29%, exp=7.669872, PF=1.496, DD=2.68%, Sharpe=2.537
  // 2025-12..2026-06, used to develop s10_v2: net=374.06004, closed=246, forced=3, win=66.67%, exp=1.520569, PF=1.092, DD=1.89%, Sharpe=0.514
  val s6_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 100, phase = 42, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 47),
        stdDevLength = 47,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 18, smoothingType = ValueTransformation.SMA(length = 47)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 11),
        upperBoundary = 58.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 7))
    ),
    rules = s6_optimized.rules
  )

  // Found by ga-optimisation-2026-12-24-2357-s6_optimized_v28_ga_refine.md (GA, starting from s6_optimized_v28). Changed: trend line, band
  // average, deviation length, band multiplier, regime ATR, regime average, upper RSI bound, lower RSI bound and momentum RSI.
  // Reference only: failed the long-history test (t=-0.84). Final rank 1 and highest search score: t-statistic score 1.917677 on the
  // searched years, 0.390500 on 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9838.11217, closed=1596, forced=4, win=65.60%, exp=6.164231, PF=1.380, DD=2.20%, Sharpe=2.345
  // 2025-12..2026-06, used to develop s10_v2: net=1126.15698, closed=237, forced=3, win=70.89%, exp=4.751717, PF=1.308, DD=1.61%, Sharpe=2.815
  val s6_optimized_v37 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 55, phase = 13, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 40),
        stdDevLength = 48,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 21, smoothingType = ValueTransformation.SMA(length = 52)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 7),
        upperBoundary = 63.0,
        lowerBoundary = 22.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 9))
    ),
    rules = s6_optimized.rules
  )

  // Found by ga-optimisation-2026-12-25-0009-s6_optimized_v28_ga_explore.md (GA, starting from s6_optimized_v28). Changed: trend line,
  // regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and momentum RSI.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 2.025217 on the searched years, -2.482500 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7345.80963, closed=1729, forced=4, win=63.79%, exp=4.248589, PF=1.349, DD=2.90%, Sharpe=1.936
  // 2025-12..2026-06, used to develop s10_v2: net=1323.44914, closed=239, forced=2, win=70.29%, exp=5.537444, PF=1.612, DD=1.41%, Sharpe=2.378
  val s6_optimized_v38 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 73, phase = 24, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 35),
        stdDevLength = 41,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 49)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 62.0,
        lowerBoundary = 25.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 6))
    ),
    rules = s6_optimized.rules
  )

  // Found by scga-optimisation-2026-12-25-0021-s6_optimized_v28_scga_explore.md (SCGA, starting from s6_optimized_v28). Changed: trend
  // line, band average, deviation length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and
  // momentum RSI.
  // Reference only: not tested. Highest search score, final rank 3: t-statistic score 2.197858 on the searched years, -0.283900 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=10131.91128, closed=1399, forced=3, win=65.90%, exp=7.242253, PF=1.486, DD=2.05%, Sharpe=2.691
  // 2025-12..2026-06, used to develop s10_v2: net=576.49560, closed=173, forced=2, win=68.21%, exp=3.332345, PF=1.204, DD=1.64%, Sharpe=1.119
  val s6_optimized_v39 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 51, phase = 8, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 50),
        stdDevLength = 43,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 34, smoothingType = ValueTransformation.SMA(length = 69)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 60.0,
        lowerBoundary = 25.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 50))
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=490.73019, closed=985, forced=6, win=35.84%, exp=0.498203, PF=1.033, DD=5.18%, Sharpe=0.213
  // 2024-07..2025-06: net=4163.70621, closed=945, forced=6, win=38.62%, exp=4.406038, PF=1.303, DD=2.30%, Sharpe=2.546
  // 2023-07..2025-06 pooled: net=4654.43639, closed=1930, forced=12, win=37.20%, exp=2.411625, PF=1.163, DD=2.60%, Sharpe=1.084
  // 2025-12..2026-06: net=1995.26628, closed=576, forced=6, win=38.72%, exp=3.464004, PF=1.241, DD=1.61%, Sharpe=1.997
  val s2_optimized = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 14, phase = 68, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 22, phase = -18, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 29),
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

  // Found by ga-optimisation-2026-12-24-1509-s2_optimized_ga_refine.md (GA, starting from s2_optimized). Changed: first line, second line,
  // RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.382288 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=10548.30046, closed=2334, forced=6, win=50.69%, exp=4.519409, PF=1.226, DD=4.27%, Sharpe=1.209
  // 2025-12..2026-06, used to develop s10_v2: net=-742.74350, closed=370, forced=4, win=47.03%, exp=-2.007415, PF=0.892, DD=2.82%, Sharpe=-0.847
  val s2_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 17, phase = 64, power = 3),
        line2Transformation = ValueTransformation.JMA(length = 28, phase = -14, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 27),
        upperBoundary = 60.0,
        lowerBoundary = 30.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 8, smoothingType = ValueTransformation.SMA(length = 8))
    ),
    rules = s2_optimized.rules
  )

  // Found by ga-optimisation-2026-12-24-1522-s2_optimized_ga_explore.md (GA, starting from s2_optimized). Changed: first line, second
  // line, RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: failed the long-history test (t=-0.75). Final rank 1 and highest search score: old score 0.457959 on the searched
  // years, 0.239584 on 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=8980.99411, closed=1958, forced=5, win=74.46%, exp=4.586820, PF=1.334, DD=3.20%, Sharpe=1.590
  // 2025-12..2026-06, used to develop s10_v2: net=-180.97683, closed=275, forced=1, win=72.73%, exp=-0.658098, PF=0.956, DD=3.07%, Sharpe=-0.135
  val s2_optimized_v37 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 14, phase = 51, power = 4),
        line2Transformation = ValueTransformation.JMA(length = 20, phase = -48, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 50),
        upperBoundary = 50.0,
        lowerBoundary = 48.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 30, smoothingType = ValueTransformation.SMA(length = 28))
    ),
    rules = s2_optimized.rules
  )

  // Found by scga-optimisation-2026-12-24-1536-s2_optimized_scga_explore.md (SCGA, starting from s2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: failed the long-history test (t=-0.39). Final rank 1: old score 0.441056 on the searched years, 0.559156 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=6972.24941, closed=1765, forced=3, win=72.30%, exp=3.950283, PF=1.297, DD=3.28%, Sharpe=1.456
  // 2025-12..2026-06, used to develop s10_v2: net=772.88769, closed=235, forced=1, win=75.75%, exp=3.288884, PF=1.306, DD=1.41%, Sharpe=1.021
  val s2_optimized_v38 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 39, phase = 8, power = 7),
        line2Transformation = ValueTransformation.JMA(length = 59, phase = 92, power = 2)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 34),
        upperBoundary = 54.0,
        lowerBoundary = 48.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 48, smoothingType = ValueTransformation.SMA(length = 95))
    ),
    rules = s2_optimized.rules
  )

  // Found by scga-optimisation-2026-12-24-1536-s2_optimized_scga_explore.md (SCGA, starting from s2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: not tested. Highest search score, final rank 11: old score 0.544110 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=9022.31514, closed=1649, forced=3, win=73.26%, exp=5.471386, PF=1.374, DD=3.36%, Sharpe=1.762
  // 2025-12..2026-06, used to develop s10_v2: net=592.44105, closed=249, forced=2, win=73.49%, exp=2.379281, PF=1.185, DD=2.13%, Sharpe=0.733
  val s2_optimized_v39 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 15, phase = -15, power = 1),
        line2Transformation = ValueTransformation.JMA(length = 36, phase = 96, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 34),
        upperBoundary = 54.0,
        lowerBoundary = 48.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 15, smoothingType = ValueTransformation.SMA(length = 46))
    ),
    rules = s2_optimized.rules
  )

  // Found by ga-optimisation-2026-12-24-2121-s2_optimized_ga_refine.md (GA, starting from s2_optimized). Changed: first line, second line,
  // RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: not tested. Highest search score, final rank 11: t-statistic score 1.725667 on the searched years, 0.133400 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7258.78429, closed=2016, forced=5, win=75.15%, exp=3.600587, PF=1.249, DD=3.93%, Sharpe=1.347
  // 2025-12..2026-06, used to develop s10_v2: net=525.39597, closed=284, forced=1, win=76.06%, exp=1.849986, PF=1.137, DD=2.90%, Sharpe=0.446
  val s2_optimized_v40 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 29, phase = 27, power = 4),
        line2Transformation = ValueTransformation.JMA(length = 47, phase = -28, power = 4)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 45),
        upperBoundary = 50.0,
        lowerBoundary = 48.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 29, smoothingType = ValueTransformation.SMA(length = 29))
    ),
    rules = s2_optimized.rules
  )

  // Found by ga-optimisation-2026-12-24-2134-s2_optimized_ga_explore.md (GA, starting from s2_optimized). Changed: first line, second
  // line, RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 1.904033 on the searched years, -0.283600 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7137.73050, closed=2353, forced=3, win=69.49%, exp=3.033460, PF=1.267, DD=2.33%, Sharpe=1.691
  // 2025-12..2026-06, used to develop s10_v2: net=-192.44352, closed=357, forced=1, win=71.15%, exp=-0.539057, PF=0.952, DD=2.13%, Sharpe=-0.205
  val s2_optimized_v41 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 36, phase = 88, power = 4),
        line2Transformation = ValueTransformation.JMA(length = 61, phase = -44, power = 3)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 18),
        upperBoundary = 59.0,
        lowerBoundary = 45.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 8, smoothingType = ValueTransformation.SMA(length = 35))
    ),
    rules = s2_optimized.rules
  )

  // Found by scga-optimisation-2026-12-24-2147-s2_optimized_scga_explore.md (SCGA, starting from s2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound and regime average.
  // Reference only: failed the long-history test (t=-1.35). Final rank 1: t-statistic score 1.729392 on the searched years, 0.415700 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7414.85455, closed=2193, forced=5, win=73.46%, exp=3.381147, PF=1.259, DD=3.14%, Sharpe=1.359
  // 2025-12..2026-06, used to develop s10_v2: net=-1100.13933, closed=297, forced=2, win=72.39%, exp=-3.704173, PF=0.783, DD=3.09%, Sharpe=-1.055
  val s2_optimized_v42 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 10, phase = -86, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 5, phase = -90, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 40),
        upperBoundary = 50.0,
        lowerBoundary = 47.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 37, smoothingType = ValueTransformation.SMA(length = 35))
    ),
    rules = s2_optimized.rules
  )

  // Found by scga-optimisation-2026-12-24-2147-s2_optimized_scga_explore.md (SCGA, starting from s2_optimized). Changed: first line,
  // second line, RSI length, upper RSI bound, lower RSI bound, regime ATR and regime average.
  // Reference only: not tested. Highest search score, final rank 16: t-statistic score 1.851842 on the searched years, 0.280600 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7178.10725, closed=2193, forced=5, win=73.32%, exp=3.273191, PF=1.238, DD=3.15%, Sharpe=1.396
  // 2025-12..2026-06, used to develop s10_v2: net=-301.01615, closed=306, forced=2, win=74.51%, exp=-0.983713, PF=0.934, DD=3.04%, Sharpe=-0.249
  val s2_optimized_v43 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 16, phase = -100, power = 4),
        line2Transformation = ValueTransformation.JMA(length = 31, phase = -63, power = 2)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 41),
        upperBoundary = 50.0,
        lowerBoundary = 47.0
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 38, smoothingType = ValueTransformation.SMA(length = 27))
    ),
    rules = s2_optimized.rules
  )

  // GA-optimized indicator params for s5_optimized_v2 (rules unchanged). Training fitness leader from ga-optimisation-2026-09-06-0219-s5_optimized_v2_shuffle.md (training 1.128736 -> validation 0.000000, retaining 0.0%), shuffled GA.
  // BREACHES 4 constraint(s) on validation data:
  //   - profitable pair-months is 0.538, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.738 (0.700 scaled to 5 periods)
  //   - profit factor is 1.17852, required >= 1.2
  //   - profitable datasets is 0.500, required >= 0.667
  // Price stop added during family consolidation. The exit checks the raw close against entry at 14 times current ATR(14).
  // The 2026-12-09 stop study and its original comparison are recorded in commit 3227ecff.
  // Oanda batch with price stop (100 candles)
  // 2023-07..2024-06: net=1068.91193, closed=377, forced=2, win=60.21%, exp=2.835310, PF=1.202, DD=1.10%, Sharpe=1.656
  // 2024-07..2025-06: net=3211.30234, closed=394, forced=2, win=65.99%, exp=8.150514, PF=1.711, DD=0.94%, Sharpe=3.049
  // 2023-07..2025-06 pooled: net=4280.21427, closed=771, forced=4, win=63.17%, exp=5.551510, PF=1.436, DD=0.55%, Sharpe=2.349
  //   gross=5488.37434, costs=1208.16007
  // 2025-12..2026-06: net=1251.38748, closed=239, forced=1, win=63.60%, exp=5.235931, PF=1.432, DD=0.82%, Sharpe=3.723
  //   gross=1633.94850, costs=382.56101
  // Net change vs the same strategy without the stop. First year -308.31, second year +218.19,
  // pooled -90.12, and December–June -3.41.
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
        transformation = ValueTransformation.RSI(length = 10),
        upperBoundary = 68.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(
        role = ValueRole.Momentum,
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 14)
      ),
      priceStopAtr,
      priceStopClose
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
  // Price stop added during family consolidation. The exit checks the raw close against entry at 14 times current ATR(14).
  // Oanda batch with price stop (150 candles)
  // 2023-07..2024-06: net=513.83420, closed=401, forced=2, win=60.35%, exp=1.281382, PF=1.087, DD=1.09%, Sharpe=0.784
  // 2024-07..2025-06: net=1974.15751, closed=397, forced=2, win=64.99%, exp=4.972689, PF=1.375, DD=1.07%, Sharpe=2.496
  // 2023-07..2025-06 pooled: net=2487.99172, closed=798, forced=4, win=62.66%, exp=3.117784, PF=1.222, DD=0.54%, Sharpe=1.669
  //   gross=3738.34104, costs=1250.34932
  // 2025-12..2026-06: net=1170.90597, closed=246, forced=1, win=63.42%, exp=4.759780, PF=1.379, DD=0.82%, Sharpe=3.454
  //   gross=1564.38058, costs=393.47460
  // Net change vs the same strategy without the stop. First year -346.55, second year +7.00,
  // pooled -339.55, and December–June +70.28.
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
        transformation = ValueTransformation.RSI(length = 10),
        upperBoundary = 68.0,
        lowerBoundary = 29.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 8)),
      priceStopAtr,
      priceStopClose
    ),
    rules = s5_optimized_v2.rules
  )

  // Found by ga-optimisation-2026-12-24-1640-s5_optimized_v3_ga_refine.md (GA, starting from s5_optimized_v3). Changed: trend line, band
  // average, deviation length, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.507355 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7962.18320, closed=1677, forced=2, win=62.91%, exp=4.747873, PF=1.382, DD=0.99%, Sharpe=2.680
  // 2025-12..2026-06, used to develop s10_v2: net=406.65073, closed=255, forced=2, win=56.47%, exp=1.594709, PF=1.144, DD=0.98%, Sharpe=0.880
  val s5_optimized_v30 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 61, phase = 44, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 38),
        stdDevLength = 44,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 52)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 6),
        upperBoundary = 72.0,
        lowerBoundary = 27.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      priceStopAtr,
      priceStopClose
    ),
    rules = s5Rules(atrStop = 18.0)
  )

  // Found by ga-optimisation-2026-12-24-1655-s5_optimized_v3_ga_explore.md (GA, starting from s5_optimized_v3). Changed: trend line, band
  // average, deviation length, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.546043 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7933.47390, closed=1683, forced=2, win=63.58%, exp=4.713888, PF=1.375, DD=1.29%, Sharpe=2.449
  // 2025-12..2026-06, used to develop s10_v2: net=545.77476, closed=257, forced=2, win=57.98%, exp=2.123637, PF=1.198, DD=0.98%, Sharpe=1.618
  val s5_optimized_v31 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 60, phase = 8, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 38),
        stdDevLength = 44,
        stdDevMultiplier = 2.4
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 23, smoothingType = ValueTransformation.SMA(length = 52)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 6),
        upperBoundary = 72.0,
        lowerBoundary = 27.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      priceStopAtr,
      priceStopClose
    ),
    rules = s5Rules(atrStop = 9.5)
  )

  // Found by scga-optimisation-2026-12-24-1711-s5_optimized_v3_scga_explore.md (SCGA, starting from s5_optimized_v3). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, regime average, RSI length, lower RSI bound, stop ATR and stop distance.
  // Reference only: not tested. Final rank 1 and highest search score: old score 0.592788 on the searched years, 0.000000 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7537.51192, closed=1471, forced=3, win=65.87%, exp=5.124073, PF=1.576, DD=1.11%, Sharpe=3.319
  // 2025-12..2026-06, used to develop s10_v2: net=874.22190, closed=217, forced=1, win=67.28%, exp=4.028672, PF=1.555, DD=0.61%, Sharpe=2.293
  val s5_optimized_v32 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 90, phase = 61, power = 3)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 70),
        stdDevLength = 46,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 14, smoothingType = ValueTransformation.SMA(length = 19)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 68.0,
        lowerBoundary = 33.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 30)),
      priceStopClose
    ),
    rules = s5Rules(atrStop = 9.5)
  )

  // Found by ga-optimisation-2026-12-24-2245-s5_optimized_v3_ga_refine.md (GA, starting from s5_optimized_v3). Changed: trend line, band
  // average, deviation length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound, stop ATR and
  // stop distance.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 2.045501 on the searched years, -1.903400 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7320.59729, closed=1482, forced=2, win=64.91%, exp=4.939674, PF=1.411, DD=1.19%, Sharpe=2.782
  // 2025-12..2026-06, used to develop s10_v2: net=395.75438, closed=202, forced=0, win=59.41%, exp=1.959180, PF=1.162, DD=0.93%, Sharpe=0.956
  val s5_optimized_v33 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 74, phase = 48, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 50),
        stdDevLength = 43,
        stdDevMultiplier = 2.6
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 25, smoothingType = ValueTransformation.SMA(length = 36)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 6),
        upperBoundary = 72.0,
        lowerBoundary = 28.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 19)),
      priceStopClose
    ),
    rules = s5Rules(atrStop = 11.5)
  )

  // Found by ga-optimisation-2026-12-24-2259-s5_optimized_v3_ga_explore.md (GA, starting from s5_optimized_v3). Changed: trend line, band
  // average, deviation length, band multiplier, regime ATR, regime average, RSI length, upper RSI bound, lower RSI bound, stop ATR and
  // stop distance.
  // Reference only: not tested. Highest search score, final rank 2: t-statistic score 1.767835 on the searched years, -0.647400 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=5348.83708, closed=1454, forced=1, win=61.49%, exp=3.678705, PF=1.249, DD=2.07%, Sharpe=1.547
  // 2025-12..2026-06, used to develop s10_v2: net=248.61782, closed=211, forced=0, win=60.19%, exp=1.178284, PF=1.096, DD=1.03%, Sharpe=0.560
  val s5_optimized_v34 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 61, phase = 48, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 50),
        stdDevLength = 47,
        stdDevMultiplier = 2.5
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 22, smoothingType = ValueTransformation.SMA(length = 58)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 8),
        upperBoundary = 67.0,
        lowerBoundary = 28.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 21)),
      priceStopClose
    ),
    rules = s5Rules(atrStop = 10.5)
  )

  // Found by scga-optimisation-2026-12-24-2313-s5_optimized_v3_scga_explore.md (SCGA, starting from s5_optimized_v3). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, regime average, upper RSI bound, lower RSI bound, stop ATR and stop
  // distance.
  // Reference only: failed the long-history test (t=-0.28). Final rank 1: t-statistic score 1.882404 on the searched years, 0.599300 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=8688.18564, closed=1522, forced=3, win=64.85%, exp=5.708401, PF=1.349, DD=3.02%, Sharpe=1.852
  // 2025-12..2026-06, used to develop s10_v2: net=-354.46608, closed=218, forced=3, win=59.17%, exp=-1.625991, PF=0.909, DD=1.76%, Sharpe=-0.607
  val s5_optimized_v35 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 97, phase = -2, power = 1)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 71),
        stdDevLength = 50,
        stdDevMultiplier = 2.3
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 9, smoothingType = ValueTransformation.SMA(length = 7)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 10),
        upperBoundary = 70.0,
        lowerBoundary = 31.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 13)),
      priceStopClose
    ),
    rules = s5Rules(atrStop = 19.5)
  )

  // Found by scga-optimisation-2026-12-24-2313-s5_optimized_v3_scga_explore.md (SCGA, starting from s5_optimized_v3). Changed: trend line,
  // band average, deviation length, band multiplier, regime ATR, regime average, RSI length, lower RSI bound and stop ATR.
  // Reference only: not tested. Highest search score, final rank 3: t-statistic score 2.309765 on the searched years, -2.937400 on
  // 2025-08..2025-11.
  // 2021-07..2025-06, searched: net=7704.65783, closed=1529, forced=2, win=66.71%, exp=5.039018, PF=1.480, DD=1.04%, Sharpe=3.312
  // 2025-12..2026-06, used to develop s10_v2: net=589.64371, closed=219, forced=1, win=66.67%, exp=2.692437, PF=1.289, DD=0.83%, Sharpe=1.504
  val s5_optimized_v36 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator
        .TrendChangeDetection(source = ValueSource.HLC3, transformation = ValueTransformation.JMA(length = 74, phase = -31, power = 2)),
      Indicator.BollingerBands(
        source = ValueSource.Close,
        middleBand = ValueTransformation.SMA(length = 70),
        stdDevLength = 46,
        stdDevMultiplier = 2.8
      ),
      Indicator.VolatilityRegimeDetection(atrLength = 9, smoothingType = ValueTransformation.SMA(length = 25)),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 5),
        upperBoundary = 68.0,
        lowerBoundary = 27.0
      ),
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 14)),
      Indicator
        .ValueTracking(role = ValueRole.Volatility, source = ValueSource.Close, transformation = ValueTransformation.ATR(length = 20)),
      priceStopClose
    ),
    rules = s5Rules(atrStop = 14.0)
  )
}
