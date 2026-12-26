package currexx.backtest

import currexx.domain.market.CandleCount

/** Named strategy definitions in batch evaluation order, with per-strategy candle counts. */
object StrategyCatalogue {
  final case class Entry(
      name: String,
      strategy: TestStrategy,
      batchCandleCounts: List[CandleCount] = List(CandleCount.Default)
  )

  private val optimisationCandleCounts      = List(CandleCount.fromUnsafe(150))
  private val optimisation250CandleCounts   = List(CandleCount.fromUnsafe(250))
  private val oandaOptimisationCandleCounts = List(CandleCount.fromUnsafe(100))
  // ATR(22) under SMA(81) needs 103 candles: 102 for the current regime and one more to compare it with the previous candle's.
  private val s4OptimizedV20CandleCounts = List(CandleCount.fromUnsafe(104))

  val entries: List[Entry] = List(
    Entry("s2_optimized", TestStrategy.s2_optimized),
    Entry("s2_optimized_v2", TestStrategy.s2_optimized_v2),
    Entry("s10_optimized", TestStrategy.s10_optimized),
    Entry("s10_optimized_v21", TestStrategy.s10_optimized_v21, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2", TestStrategy.s10_v2),
    Entry("s10_v2_optimized_v24", TestStrategy.s10_v2_optimized_v24, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2_optimized_v31", TestStrategy.s10_v2_optimized_v31, batchCandleCounts = optimisation250CandleCounts),
    Entry("s5_optimized_v2", TestStrategy.s5_optimized_v2),
    Entry("s5_optimized_v3", TestStrategy.s5_optimized_v3),
    Entry("s5_optimized_v19", TestStrategy.s5_optimized_v19, batchCandleCounts = optimisationCandleCounts),
    Entry("s1_v2_optimized", TestStrategy.s1_v2_optimized),
    Entry("s1_v2_optimized_v2", TestStrategy.s1_v2_optimized_v2),
    Entry("s4_optimized_v2", TestStrategy.s4_optimized_v2),
    Entry("s4_optimized_v20", TestStrategy.s4_optimized_v20, batchCandleCounts = s4OptimizedV20CandleCounts),
    Entry("s4_optimized_v24", TestStrategy.s4_optimized_v24, batchCandleCounts = optimisation250CandleCounts),
    Entry("s6_optimized", TestStrategy.s6_optimized),
    Entry("s6_optimized_v25", TestStrategy.s6_optimized_v25, batchCandleCounts = oandaOptimisationCandleCounts),
    Entry("s6_optimized_v28", TestStrategy.s6_optimized_v28, batchCandleCounts = oandaOptimisationCandleCounts),
    Entry("s6", TestStrategy.s6),
    Entry("s13", TestStrategy.s13),
    Entry("s13_optimized", TestStrategy.s13_optimized),
    Entry("s12", TestStrategy.s12),
    Entry("s12_optimized", TestStrategy.s12_optimized),
    // Reference only: rounds of 2026-12-24..25
    Entry("s10_v2_optimized_v34", TestStrategy.s10_v2_optimized_v34, batchCandleCounts = optimisation250CandleCounts),
    Entry("s6_optimized_v37", TestStrategy.s6_optimized_v37, batchCandleCounts = optimisation250CandleCounts),
    Entry("s6_optimized_v38", TestStrategy.s6_optimized_v38, batchCandleCounts = optimisation250CandleCounts)
  )
}
