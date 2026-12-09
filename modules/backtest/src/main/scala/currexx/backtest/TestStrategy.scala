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
  * The Oanda batch figures use the candle count shown for each strategy and a round-trip cost of 1.6 pips. The two annual runs cover
  * the original Dukascopy search dates. The pooled 2023-07..2025-06 figures combine those annual runs.
  * The 2025-12..2026-06 figures cover the seven months reused for s10_v2 development. Compare strategies within the same period and
  * account for how each strategy was selected.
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
  * Register every public strategy val in `StrategyCatalogue`, which controls batch membership and order. Its completeness test catches
  * omitted definitions. All remaining definitions are included in batch evaluation; removed candidates retain their report provenance in
  * the promotion documents.
  *
  * In the earlier Dukascopy catalogue, the original `s4_optimized_v2` had a higher holdout profit factor than in sample.
  * `s5_optimized_v2` led on holdout profit factor and Sharpe, and the strategy now named `s2_optimized` led on holdout net.
  * The former `s12_optimized` recorded PF 1.400 over the searched years and 0.809 on the holdout. The earlier September promotions
  * (`s2_optimized`, `s5_optimized_v3`) were training-fitness leaders whose validation figure was 0.000000, which is the standing reminder
  * that validation ranking is a filter that rejects and not a scoreboard that ranks.
  *
  * The early Dukascopy comparisons in 2023-07..2024-06 motivated s6 after the JMA crossover variants lost money.
  * On Oanda in the same year, s2_optimized earned USD 649.44 net and s5_optimized_v3 earned USD 1,807.55.
  *
  * Version suffixes distinguish variants, and the report filenames link to their original selection evidence. Historical development and
  * promotion notes record their Dukascopy measurements and the cost assumptions in effect at the time.
  */
object TestStrategy {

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
  // 2023-07..2024-06: net=1001.32161, closed=247, forced=3, win=63.16%, exp=4.053934, PF=1.235, DD=1.11%, Sharpe=1.290
  // 2024-07..2025-06: net=1930.73945, closed=242, forced=2, win=69.42%, exp=7.978262, PF=1.525, DD=0.62%, Sharpe=4.482
  // 2023-07..2025-06 pooled: net=2932.06106, closed=489, forced=5, win=66.26%, exp=5.996035, PF=1.370, DD=0.56%, Sharpe=2.316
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
  // 2023-07..2024-06: net=1891.44529, closed=364, forced=2, win=64.56%, exp=5.196278, PF=1.420, DD=0.97%, Sharpe=2.887
  // 2024-07..2025-06: net=3622.65826, closed=402, forced=3, win=73.13%, exp=9.011588, PF=1.817, DD=0.92%, Sharpe=4.747
  // 2023-07..2025-06 pooled: net=5514.10355, closed=766, forced=5, win=69.06%, exp=7.198569, PF=1.617, DD=0.49%, Sharpe=3.721
  //   gross=6712.25851, costs=1198.15496
  // 2025-12..2026-06: net=1451.72471, closed=234, forced=0, win=69.23%, exp=6.203952, PF=1.547, DD=0.76%, Sharpe=4.417
  //   gross=1823.82788, costs=372.10317
  // Oanda net change vs s10_v2 at 150 candles: +788.84 first year, +1155.62 second,
  // +1944.46 pooled, +730.51 December–June.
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

  // S10: Bollinger re-entry and squeeze breakout, with momentum profit-taking and a four-current-ATR adverse-price exit.
  // GA-optimized indicator params for the original s10 (rules unchanged). Training fitness leader from
  // ga-optimisation-2026-09-11-2354-s10_shuffle.md
  // training 0.743822 -> validation 0.000000, retaining 0.0%, shuffled GA.
  // Final shortlist rank 3; training rank 1.
  // The report records a constraint verdict only for its top #1; this candidate has no recorded constraint verdict.
  // Promoted from s10_optimized_v7 into s10 on 2026-09-14. The original s10 definition and development history are archived
  // in docs/ga-promotions-2026-09-14.md. Both s10 Optimiser rounds now start from these parameters.
  // In the Dukascopy promotion run against the original s10, December–June net rose from 527.09968 to 768.63383.
  // PF rose from 1.115 to 1.200, DD from 1.78% to 2.04%, and Sharpe from 1.050 to 1.286. Pooled net fell to 5398.63732 from 5554.43990.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=2966.51652, closed=445, forced=2, win=69.21%, exp=6.666329, PF=1.506, DD=0.96%, Sharpe=2.825
  // 2024-07..2025-06: net=2331.33549, closed=415, forced=4, win=66.02%, exp=5.617676, PF=1.393, DD=0.95%, Sharpe=2.418
  // 2023-07..2025-06 pooled: net=5297.85202, closed=860, forced=6, win=67.67%, exp=6.160293, PF=1.449, DD=0.49%, Sharpe=2.675
  // 2025-12..2026-06: net=1318.17923, closed=233, forced=2, win=64.38%, exp=5.657422, PF=1.390, DD=1.52%, Sharpe=3.016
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
        transformation = ValueTransformation.RSI(length = 9),
        upperBoundary = 66.0,
        lowerBoundary = 36.0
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
  // Oanda December–June net was 1182.87744 versus 1318.17923 for s10.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=2681.05589, closed=446, forced=2, win=68.16%, exp=6.011336, PF=1.447, DD=0.96%, Sharpe=2.422
  // 2024-07..2025-06: net=2553.42031, closed=419, forced=4, win=67.06%, exp=6.094082, PF=1.435, DD=0.95%, Sharpe=2.547
  // 2023-07..2025-06 pooled: net=5234.47619, closed=865, forced=6, win=67.63%, exp=6.051418, PF=1.441, DD=0.49%, Sharpe=2.534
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
  // 2023-07..2024-06: net=1933.86035, closed=382, forced=1, win=69.90%, exp=5.062462, PF=1.472, DD=0.99%, Sharpe=2.126
  // 2024-07..2025-06: net=2250.08536, closed=370, forced=4, win=66.22%, exp=6.081312, PF=1.556, DD=1.35%, Sharpe=2.886
  // 2023-07..2025-06 pooled: net=4183.94571, closed=752, forced=5, win=68.09%, exp=5.563758, PF=1.514, DD=0.67%, Sharpe=2.521
  //   gross=5360.81899, costs=1176.87328
  // 2025-12..2026-06: net=1036.42635, closed=214, forced=2, win=64.49%, exp=4.843114, PF=1.382, DD=1.07%, Sharpe=3.264
  //   gross=1382.68051, costs=346.25415
  // Oanda net change vs s10_optimized at 150 candles: -590.46 first year, +47.81 second,
  // -542.65 pooled, -143.36 December–June.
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=3299.30290, closed=655, forced=5, win=49.31%, exp=5.037104, PF=1.323, DD=1.34%, Sharpe=2.258
  // 2024-07..2025-06: net=679.25217, closed=664, forced=6, win=45.78%, exp=1.022970, PF=1.052, DD=1.92%, Sharpe=0.495
  // 2023-07..2025-06 pooled: net=3978.55507, closed=1319, forced=11, win=47.54%, exp=3.016342, PF=1.171, DD=0.94%, Sharpe=1.376
  //   gross=6063.13308, costs=2084.57802
  // 2025-12..2026-06: net=1610.20734, closed=368, forced=6, win=48.91%, exp=4.375563, PF=1.260, DD=1.73%, Sharpe=1.492
  //   gross=2197.86350, costs=587.65616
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

  // s1_v2_optimized with a price-distance exit: PriceMovedAgainstEntry(14) on ATR(14) and the raw close. Indicators, entries and the
  // momentum exit are unchanged; the two added value trackers alone leave every trade identical to the base.
  //
  // Manual follow-up on 2026-12-09: a live short stayed open for 398 hours after its exit order was cancelled, and lost a further 180
  // pips. The base has only event exits, so nothing closes a position after a missed exit event. This condition is a level: it stays
  // true on every later candle until the position is closed. The backtest fills every order and cannot measure that case.
  // The Dukascopy distance study used both search years at 1.6 pips per round trip. The ATR(14) base earned 10069.65 pooled.
  // 4 -> 5175.22; 6 -> 6865.23; 8 -> 8364.22; 10 -> 9231.92; 12 -> 9741.07; 14 -> 10073.34; 16 -> 10165.14; 20 -> 10083.43.
  // The cost falls smoothly as the distance grows and is flat from 13 to 18 (9843.33..10252.81 across ATR lengths 10, 14 and 20), so 14
  // is the near edge of a plateau, not a peak. Each searched year stays within 1% of the base (5416.53 vs 5379.17, 4656.81 vs 4690.48).
  // It is a backstop, NOT a loss cap. It closed 18 of the 1384 base trades; those lost 2793.16 against 2679.83 in the base, and the 7
  // entries that followed earned 117.03. The worst trade is -265.27 against -248.82, and 16 trades against 15 lose more than 150.
  // Historical period, viewed once after the selection: 7 exits, net 2210.08 against 2139.99. The distance is 14 times the CURRENT ATR,
  // checked on the candle close with next-bar market execution; it is not a broker stop or a fixed loss cap, and a volatility spike
  // widens it. A USDCHF long from 2026-01-23 closed at -388.85 where the base later closed at -115.80; the worst base trade was -238.80.
  // Shorter distances did NOT cost in the historical period (4 -> 1714.49; 6 -> 2519.86; 8 -> 2346.47; 10 -> 2450.15; 12 -> 2256.05),
  // so their searched-year cost is partly the fit of the base parameters to those years. Seven months cannot settle that.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=3328.56284, closed=659, forced=5, win=49.01%, exp=5.050930, PF=1.327, DD=1.45%, Sharpe=2.225
  // 2024-07..2025-06: net=592.16014, closed=671, forced=6, win=45.60%, exp=0.882504, PF=1.044, DD=1.89%, Sharpe=0.438
  // 2023-07..2025-06 pooled: net=3920.72298, closed=1330, forced=11, win=47.29%, exp=2.947912, PF=1.166, DD=0.93%, Sharpe=1.343
  // 2025-12..2026-06: net=1611.55221, closed=371, forced=6, win=49.06%, exp=4.343807, PF=1.251, DD=1.85%, Sharpe=1.427
  // s1_v2_optimized on Oanda, pooled: net=3978.55507, closed=1319, PF=1.171, DD=0.94%, Sharpe=1.376
  // December–June: net=1610.20734, closed=368, PF=1.260, DD=1.73%, Sharpe=1.492
  val s1_v2_optimized_stop = TestStrategy(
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
      // ATR and the close independently supply the price-distance exit.
      Indicator.ValueTracking(
        role = ValueRole.Volatility,
        source = ValueSource.Close,
        transformation = ValueTransformation.ATR(length = 14)
      ),
      // Identity transform: track the raw close, not a smoothed price for the loss exit.
      Indicator.ValueTracking(role = ValueRole.Price, source = ValueSource.Close, transformation = ValueTransformation.SMA(length = 1))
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
            ),
            Rule.Condition.PriceMovedAgainstEntry(nAtr = 14.0)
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=1173.84829, closed=726, forced=5, win=46.69%, exp=1.616871, PF=1.094, DD=1.80%, Sharpe=1.497
  // 2024-07..2025-06: net=2917.44423, closed=727, forced=6, win=46.63%, exp=4.012991, PF=1.235, DD=1.23%, Sharpe=1.999
  // 2023-07..2025-06 pooled: net=4091.29252, closed=1453, forced=11, win=46.66%, exp=2.815755, PF=1.165, DD=0.99%, Sharpe=1.739
  //   gross=6379.61812, costs=2288.32559, s1_v2_optimized net=3978.55507
  // 2025-12..2026-06: net=259.39668, closed=408, forced=6, win=44.85%, exp=0.635776, PF=1.036, DD=2.38%, Sharpe=0.345
  //   gross=908.65777, costs=649.26109, s1_v2_optimized net=1610.20734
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

  // GA-optimized indicator params for s2, which is no longer in this catalogue (rules unchanged). Champion from
  // ga-optimisation-2026-08-03-1755-s2.md (training 2.047228 -> validation 0.063279).
  // BREACHES 3 constraint(s) on validation data:
  //   - pair-month profit factor is 1.224584358662623739024413542690434, required >= 1.3
  //   - profit factor is 1.08474, required >= 1.2
  //   - profitable datasets is 0.333, required >= 0.667
  // On Oanda, the lineage reference was profitable in the first year and had December–June net of -552.38249.
  // s2_optimized earned 1925.05227 in December–June.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=693.10959, closed=517, forced=3, win=64.99%, exp=1.340638, PF=1.082, DD=2.97%, Sharpe=0.475
  // 2024-07..2025-06: net=2549.91206, closed=576, forced=3, win=69.97%, exp=4.426931, PF=1.315, DD=2.66%, Sharpe=1.514
  // 2023-07..2025-06 pooled: net=3243.02165, closed=1093, forced=6, win=67.61%, exp=2.967083, PF=1.196, DD=1.50%, Sharpe=1.020
  // 2025-12..2026-06: net=-552.38249, closed=305, forced=3, win=68.53%, exp=-1.811090, PF=0.901, DD=2.66%, Sharpe=-0.611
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
  // 2023-07..2024-06: net=-270.16863, closed=291, forced=1, win=64.61%, exp=-0.928415, PF=0.935, DD=1.26%, Sharpe=-0.459
  // 2024-07..2025-06: net=1128.39739, closed=284, forced=1, win=70.07%, exp=3.973230, PF=1.323, DD=0.87%, Sharpe=1.457
  // 2023-07..2025-06 pooled: net=858.22877, closed=575, forced=2, win=67.30%, exp=1.492572, PF=1.112, DD=0.63%, Sharpe=0.612
  //   gross=1757.28042, costs=899.05165
  // 2025-12..2026-06: net=455.45652, closed=162, forced=2, win=69.14%, exp=2.811460, PF=1.231, DD=1.16%, Sharpe=0.977
  //   gross=711.69304, costs=256.23652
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=926.32920, closed=273, forced=3, win=61.17%, exp=3.393147, PF=1.265, DD=1.23%, Sharpe=1.280
  // 2024-07..2025-06: net=1800.79687, closed=258, forced=3, win=69.77%, exp=6.979833, PF=1.615, DD=0.65%, Sharpe=3.964
  // 2023-07..2025-06 pooled: net=2727.12607, closed=531, forced=6, win=65.35%, exp=5.135831, PF=1.425, DD=0.62%, Sharpe=2.235
  // 2025-12..2026-06: net=974.81197, closed=150, forced=0, win=68.00%, exp=6.498746, PF=1.527, DD=0.71%, Sharpe=2.744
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
  // 2023-07..2024-06: net=3832.31573, closed=352, forced=5, win=69.32%, exp=10.887261, PF=1.685, DD=1.47%, Sharpe=2.580
  // 2024-07..2025-06: net=2756.92605, closed=329, forced=4, win=66.87%, exp=8.379714, PF=1.488, DD=1.60%, Sharpe=2.196
  // 2023-07..2025-06 pooled: net=6589.24178, closed=681, forced=9, win=68.14%, exp=9.675832, PF=1.586, DD=0.79%, Sharpe=2.435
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
  // 2023-07..2024-06: net=2917.89095, closed=301, forced=1, win=72.09%, exp=9.693990, PF=1.875, DD=1.32%, Sharpe=2.590
  // 2024-07..2025-06: net=3055.76671, closed=300, forced=1, win=69.67%, exp=10.185889, PF=1.822, DD=1.29%, Sharpe=2.949
  // 2023-07..2025-06 pooled: net=5973.65766, closed=601, forced=2, win=70.88%, exp=9.939530, PF=1.847, DD=0.66%, Sharpe=2.821
  // 2025-12..2026-06: net=928.43516, closed=155, forced=2, win=66.45%, exp=5.989904, PF=1.431, DD=0.87%, Sharpe=1.963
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
  // 2023-07..2024-06: net=2073.12903, closed=388, forced=0, win=64.43%, exp=5.343116, PF=1.538, DD=0.78%, Sharpe=3.055
  // 2024-07..2025-06: net=2494.26363, closed=366, forced=3, win=66.67%, exp=6.814928, PF=1.645, DD=0.92%, Sharpe=2.863
  // 2023-07..2025-06 pooled: net=4567.39267, closed=754, forced=3, win=65.52%, exp=6.057550, PF=1.591, DD=0.46%, Sharpe=2.987
  //   gross=5745.81450, costs=1178.42183, s13 net=5973.65766
  // 2025-12..2026-06: net=1345.67868, closed=213, forced=2, win=68.08%, exp=6.317740, PF=1.669, DD=1.12%, Sharpe=3.982
  //   gross=1686.55253, costs=340.87385, s13 net=928.43516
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
  // Oanda December–June net was -502.57839 (PF 0.850) versus 1080.94744 for s12_optimized. The earlier s12 variants also lost money
  // in the Dukascopy December–June run. See docs/ga-promotions-2026-10-29.md for that comparison and the selection rejection.
  // Included in BatchBacktester and scheduled for renewed optimisation at the user's request on 2026-10-21.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=1195.62476, closed=146, forced=1, win=50.00%, exp=8.189211, PF=1.321, DD=1.44%, Sharpe=1.021
  // 2024-07..2025-06: net=2045.38277, closed=147, forced=5, win=47.62%, exp=13.914169, PF=1.368, DD=2.48%, Sharpe=0.986
  // 2023-07..2025-06 pooled: net=3241.00753, closed=293, forced=6, win=48.81%, exp=11.061459, PF=1.349, DD=1.26%, Sharpe=0.977
  // 2025-12..2026-06: net=-502.57839, closed=81, forced=5, win=40.74%, exp=-6.204671, PF=0.850, DD=2.04%, Sharpe=-0.916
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
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=-464.92521, closed=361, forced=1, win=35.46%, exp=-1.287881, PF=0.916, DD=1.85%, Sharpe=-0.818
  // 2024-07..2025-06: net=2598.30733, closed=327, forced=3, win=43.43%, exp=7.945894, PF=1.533, DD=1.03%, Sharpe=2.529
  // 2023-07..2025-06 pooled: net=2133.38212, closed=688, forced=4, win=39.24%, exp=3.100846, PF=1.205, DD=0.93%, Sharpe=1.144
  //   gross=3209.00033, costs=1075.61821, s12 net=3241.00753
  // 2025-12..2026-06: net=1080.94744, closed=200, forced=4, win=42.00%, exp=5.404737, PF=1.345, DD=0.73%, Sharpe=2.906
  //   gross=1401.36670, costs=320.41925, s12 net=-502.57839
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
    rules = TradeStrategy(
      openRules = List(
        Rule(
          action = TradeAction.OpenLong,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.trendIsUpward,
            Rule.Condition.TrendActiveFor(4.hours),
            Rule.Condition.momentumEnteredOverbought, // CMF crossed above 0.32
            Rule.Condition.volatilityIsLow
          )
        ),
        Rule(
          action = TradeAction.OpenShort,
          conditions = Rule.Condition.allOf(
            Rule.Condition.NoPosition,
            Rule.Condition.trendIsDownward,
            Rule.Condition.TrendActiveFor(4.hours),
            Rule.Condition.momentumEnteredOversold, // CMF crossed below -0.02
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

  // GA-optimized indicator params for s4_optimized_v1 (rules unchanged). Best by validation from ga-optimisation-2026-09-02-2305-s4_optimized_v1_shuffle.md (NOTHING SELECTED) (training 0.500224 -> validation 0.000000, retaining n/a, shuffled GA).
  // NOTHING SELECTED: no finalist scored above zero on validation data.
  // Oanda December–June net was 418.35159 versus 455.45652 for the replacement s4_optimized_v2.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=-133.65673, closed=297, forced=0, win=65.99%, exp=-0.450023, PF=0.966, DD=1.10%, Sharpe=-0.207
  // 2024-07..2025-06: net=1677.26203, closed=286, forced=1, win=70.98%, exp=5.864553, PF=1.493, DD=1.20%, Sharpe=1.554
  // 2023-07..2025-06 pooled: net=1543.60530, closed=583, forced=1, win=68.44%, exp=2.647693, PF=1.210, DD=0.61%, Sharpe=0.851
  // 2025-12..2026-06: net=418.35159, closed=155, forced=2, win=69.68%, exp=2.699043, PF=1.217, DD=1.11%, Sharpe=0.682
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
        transformation = ValueTransformation.RSI(length = 13),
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
  // 2023-07..2024-06: net=3429.30920, closed=431, forced=0, win=69.84%, exp=7.956634, PF=1.854, DD=0.93%, Sharpe=4.536
  // 2024-07..2025-06: net=2530.03453, closed=395, forced=4, win=67.09%, exp=6.405151, PF=1.596, DD=1.25%, Sharpe=2.657
  // 2023-07..2025-06 pooled: net=5959.34373, closed=826, forced=4, win=68.52%, exp=7.214702, PF=1.721, DD=0.62%, Sharpe=3.515
  // 2025-12..2026-06: net=712.71376, closed=227, forced=1, win=69.16%, exp=3.139708, PF=1.239, DD=2.25%, Sharpe=1.133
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

  // GA-optimized indicator params for s2_optimized_v3 (rules unchanged). Training fitness leader from ga-optimisation-2026-09-05-2037-s2_optimized_v3_shuffle.md (training 1.169610 -> validation 0.000000, retaining 0.0%), shuffled GA.
  // BREACHES 6 constraint(s) on validation data:
  //   - profitable pair-months is 0.433, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.738 (0.700 scaled to 5 periods)
  //   - pair-month profit factor is 1.179509933850680833559413062545416, required >= 1.3
  //   - profit factor is 1.04883, required >= 1.2
  //   - costs as a share of gross profit is 0.606, required <= 0.400
  //   - profitable datasets is 0.500, required >= 0.667
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=649.43802, closed=950, forced=6, win=36.21%, exp=0.683619, PF=1.045, DD=4.79%, Sharpe=0.280
  // 2024-07..2025-06: net=4007.00621, closed=926, forced=6, win=38.77%, exp=4.327221, PF=1.293, DD=2.18%, Sharpe=2.224
  // 2023-07..2025-06 pooled: net=4656.44423, closed=1876, forced=12, win=37.47%, exp=2.482113, PF=1.166, DD=2.40%, Sharpe=1.071
  // 2025-12..2026-06: net=1925.05227, closed=574, forced=6, win=38.68%, exp=3.353750, PF=1.232, DD=1.62%, Sharpe=1.903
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

  // GA-optimized indicator parameters (rules unchanged) for s2_optimized (shuffle=false).
  // Top #1 and highest all-fold search fitness from ga-optimisation-2026-10-24-1006-s2_optimized_ga_refine.md.
  // Retained as s2_optimized_v3 at the user's request on 2026-10-29; originally s2_optimized_v19.
  // BASE RETAINED under trial-v1 (recorded research settings); the user selection does not change that decision.
  // Current/search-objective-v1: search 1.152967; absolute selection 0.000000; first seen generation 80.
  // Selection net improvement 19.9696897746375114375305466215748; required 120.0000.
  // Rejected: absolute-fitness, positive-net-profit, net-improvement, winning-months, stressed-net-profit, stressed-net-improvement, absolute-constraint.
  // Full selection evidence and baseline comparisons: docs/ga-promotions-2026-10-29.md.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=404.94643, closed=916, forced=6, win=35.92%, exp=0.442081, PF=1.028, DD=4.68%, Sharpe=0.187
  // 2024-07..2025-06: net=4345.25785, closed=897, forced=6, win=39.80%, exp=4.844212, PF=1.328, DD=2.25%, Sharpe=2.411
  // 2023-07..2025-06 pooled: net=4750.20428, closed=1813, forced=12, win=37.84%, exp=2.620080, PF=1.171, DD=2.35%, Sharpe=1.102
  //   gross=7600.80507, costs=2850.60079, s2_optimized net=4656.44423
  // 2025-12..2026-06: net=1874.17344, closed=554, forced=6, win=39.35%, exp=3.382985, PF=1.224, DD=1.45%, Sharpe=3.269
  //   gross=2768.90228, costs=894.72884, s2_optimized net=1925.05227
  val s2_optimized_v3 = TestStrategy(
    indicator = Indicator.compositeAnyOf(
      Indicator.LinesCrossing(
        source = ValueSource.HLC3,
        line1Transformation = ValueTransformation.JMA(length = 15, phase = 59, power = 2),
        line2Transformation = ValueTransformation.JMA(length = 22, phase = -17, power = 1)
      ),
      Indicator.ThresholdCrossing(
        source = ValueSource.Close,
        transformation = ValueTransformation.RSI(length = 29),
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

  // GA-optimized indicator params for s5_optimized_v2 (rules unchanged). Training fitness leader from ga-optimisation-2026-09-06-0219-s5_optimized_v2_shuffle.md (training 1.128736 -> validation 0.000000, retaining 0.0%), shuffled GA.
  // BREACHES 4 constraint(s) on validation data:
  //   - profitable pair-months is 0.538, required >= 0.550
  //   - most concentrated pair's best month is 1.000, required <= 0.738 (0.700 scaled to 5 periods)
  //   - profit factor is 1.17852, required >= 1.2
  //   - profitable datasets is 0.500, required >= 0.667
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=1807.55088, closed=375, forced=2, win=61.07%, exp=4.820136, PF=1.377, DD=0.62%, Sharpe=3.307
  // 2024-07..2025-06: net=2795.22606, closed=384, forced=3, win=65.89%, exp=7.279235, PF=1.602, DD=0.95%, Sharpe=2.789
  // 2023-07..2025-06 pooled: net=4602.77694, closed=759, forced=5, win=63.51%, exp=6.064265, PF=1.488, DD=0.48%, Sharpe=2.874
  // 2025-12..2026-06: net=1075.60207, closed=236, forced=1, win=62.71%, exp=4.557636, PF=1.361, DD=0.82%, Sharpe=2.628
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

  // s5_optimized_v3 with a price-distance exit: PriceMovedAgainstEntry(14) on ATR(14) and the raw close. Indicators, entries and the
  // trend and momentum exits are unchanged; the two added value trackers alone leave every trade identical to the base.
  //
  // Manual follow-up on 2026-12-09, after a live short was held for 435 hours and lost about 215 pips. This condition is a level: it
  // stays true on every later candle until the position is closed.
  // The Dukascopy distance study used both search years at 1.6 pips per round trip. The ATR(14) base earned 7855.91 pooled.
  // 4 -> 5635.56; 6 -> 6592.69; 8 -> 7074.27; 10 -> 7492.78; 12 -> 7804.64; 14 -> 7919.18; 16 -> 7977.82; 20 -> 8018.67.
  // Flat from 12 to 18 (7742.10..8038.52 across ATR lengths 10, 14 and 20); 14 matches s1_v2_optimized_stop, so one distance serves both.
  // It is a backstop, NOT a loss cap. It closed 8 of the 768 base trades, and ONE of them carries the pooled gain: a GBPUSD short from
  // 2024-08-13, held 363 hours in the base, lost 157.90 instead of 413.10. The other seven closed 221.34 worse in total, so
  // 2023-07..2024-06 alone falls 5% (3256.34 vs 3433.26). Read the result as "no measurable cost", not as an improvement.
  // Historical period, viewed once after the selection: 4 exits, net 1275.22 against 1292.91, worst trade -152.60 against -150.60.
  // The distance is 14 times the CURRENT ATR, checked on the candle close with next-bar market execution; it is not a broker stop or a
  // fixed loss cap, and a volatility spike widens it.
  // Shorter distances did NOT cost in the historical period (4 -> 1545.06; 6 -> 1321.93; 8 -> 1408.37; 10 -> 1296.84; 12 -> 1247.99),
  // so their searched-year cost is partly the fit of the base parameters to those years. Seven months cannot settle that.
  // Oanda batch (100 candles)
  // 2023-07..2024-06: net=1575.88356, closed=375, forced=2, win=61.07%, exp=4.202356, PF=1.313, DD=0.71%, Sharpe=2.715
  // 2024-07..2025-06: net=2988.24163, closed=385, forced=2, win=65.97%, exp=7.761667, PF=1.670, DD=0.94%, Sharpe=3.122
  // 2023-07..2025-06 pooled: net=4564.12519, closed=760, forced=4, win=63.55%, exp=6.005428, PF=1.481, DD=0.48%, Sharpe=2.850
  // 2025-12..2026-06: net=1072.19069, closed=236, forced=1, win=62.71%, exp=4.543181, PF=1.360, DD=0.82%, Sharpe=2.686
  // s5_optimized_v3 on Oanda, pooled: net=4602.77694, closed=759, PF=1.488, DD=0.48%, Sharpe=2.874
  // December–June: net=1075.60207, closed=236, PF=1.361, DD=0.82%, Sharpe=2.628
  val s5_optimized_v3_stop = TestStrategy(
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
            ),
            Rule.Condition.PriceMovedAgainstEntry(nAtr = 14.0)
          )
        )
      )
    )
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
  // Oanda batch (150 candles)
  // 2023-07..2024-06: net=711.48056, closed=391, forced=2, win=59.59%, exp=1.819643, PF=1.128, DD=0.87%, Sharpe=1.245
  // 2024-07..2025-06: net=1992.17255, closed=393, forced=3, win=65.14%, exp=5.069141, PF=1.384, DD=1.07%, Sharpe=2.552
  // 2023-07..2025-06 pooled: net=2703.65311, closed=784, forced=5, win=62.37%, exp=3.448537, PF=1.252, DD=0.54%, Sharpe=1.939
  //   gross=3931.93547, costs=1228.28236
  // 2025-12..2026-06: net=892.73006, closed=243, forced=1, win=62.55%, exp=3.673786, PF=1.270, DD=0.82%, Sharpe=3.549
  //   gross=1281.85854, costs=389.12848
  // Oanda net change vs s5_optimized_v2 at 150 candles: -486.05 first year, -15.03 second,
  // -501.09 pooled, -360.14 December–June.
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
      Indicator.ValueTracking(role = ValueRole.Momentum, source = ValueSource.Close, transformation = ValueTransformation.RSI(length = 8))
    ),
    rules = s5_optimized_v2.rules
  )
}
