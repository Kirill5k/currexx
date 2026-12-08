package currexx.backtest

import currexx.domain.market.CandleCount

/** Named strategy definitions in batch evaluation order, with optional exclusions and per-strategy candle counts. */
object StrategyCatalogue {
  final case class Entry(
      name: String,
      strategy: TestStrategy,
      includeInBatch: Boolean = true,
      batchCandleCounts: List[CandleCount] = List(CandleCount.Default)
  )

  private val optimisationCandleCounts = List(CandleCount.fromUnsafe(150))

  val entries: List[Entry] = List(
    Entry("s2_optimized", TestStrategy.s2_optimized),
    Entry("s2_optimized_v2", TestStrategy.s2_optimized_v2),
    Entry("s2_optimized_v3", TestStrategy.s2_optimized_v3),
    Entry("s10", TestStrategy.s10),
    Entry("s10_optimized", TestStrategy.s10_optimized),
    Entry("s10_v2", TestStrategy.s10_v2),
    Entry("s5_optimized_v2", TestStrategy.s5_optimized_v2),
    Entry("s5_optimized_v3", TestStrategy.s5_optimized_v3),
    Entry("s1_v2_optimized", TestStrategy.s1_v2_optimized),
    Entry("s1_v2_optimized_v2", TestStrategy.s1_v2_optimized_v2),
    Entry("s4_optimized_v1", TestStrategy.s4_optimized_v1),
    Entry("s4_optimized_v2", TestStrategy.s4_optimized_v2),
    Entry("s6_optimized", TestStrategy.s6_optimized),
    Entry("s6", TestStrategy.s6),
    Entry("s13", TestStrategy.s13),
    Entry("s13_optimized", TestStrategy.s13_optimized),
    Entry("s12", TestStrategy.s12),
    Entry("s12_optimized", TestStrategy.s12_optimized),
    Entry("s2_optimized_v23", TestStrategy.s2_optimized_v23, batchCandleCounts = optimisationCandleCounts),
    Entry("s2_optimized_v24", TestStrategy.s2_optimized_v24, batchCandleCounts = optimisationCandleCounts),
    Entry("s2_optimized_v25", TestStrategy.s2_optimized_v25, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_optimized_v19", TestStrategy.s10_optimized_v19, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_optimized_v20", TestStrategy.s10_optimized_v20, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_optimized_v21", TestStrategy.s10_optimized_v21, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_optimized_v22", TestStrategy.s10_optimized_v22, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_optimized_v23", TestStrategy.s10_optimized_v23, batchCandleCounts = optimisationCandleCounts),
    Entry("s5_optimized_v17", TestStrategy.s5_optimized_v17, batchCandleCounts = optimisationCandleCounts),
    Entry("s5_optimized_v18", TestStrategy.s5_optimized_v18, batchCandleCounts = optimisationCandleCounts),
    Entry("s5_optimized_v19", TestStrategy.s5_optimized_v19, batchCandleCounts = optimisationCandleCounts),
    Entry("s5_optimized_v20", TestStrategy.s5_optimized_v20, batchCandleCounts = optimisationCandleCounts),
    Entry("s5_optimized_v21", TestStrategy.s5_optimized_v21, batchCandleCounts = optimisationCandleCounts),
    Entry("s4_optimized_v12", TestStrategy.s4_optimized_v12, batchCandleCounts = optimisationCandleCounts),
    Entry("s4_optimized_v13", TestStrategy.s4_optimized_v13, batchCandleCounts = optimisationCandleCounts),
    Entry("s4_optimized_v14", TestStrategy.s4_optimized_v14, batchCandleCounts = optimisationCandleCounts),
    Entry("s4_optimized_v15", TestStrategy.s4_optimized_v15, batchCandleCounts = optimisationCandleCounts),
    Entry("s4_optimized_v16", TestStrategy.s4_optimized_v16, batchCandleCounts = optimisationCandleCounts),
    Entry("s4_optimized_v17", TestStrategy.s4_optimized_v17, batchCandleCounts = optimisationCandleCounts),
    Entry("s6_optimized_v20", TestStrategy.s6_optimized_v20, batchCandleCounts = optimisationCandleCounts),
    Entry("s6_optimized_v21", TestStrategy.s6_optimized_v21, batchCandleCounts = optimisationCandleCounts),
    Entry("s6_optimized_v22", TestStrategy.s6_optimized_v22, batchCandleCounts = optimisationCandleCounts),
    Entry("s6_optimized_v23", TestStrategy.s6_optimized_v23, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2_optimized_v22", TestStrategy.s10_v2_optimized_v22, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2_optimized_v23", TestStrategy.s10_v2_optimized_v23, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2_optimized_v24", TestStrategy.s10_v2_optimized_v24, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2_optimized_v25", TestStrategy.s10_v2_optimized_v25, batchCandleCounts = optimisationCandleCounts),
    Entry("s10_v2_optimized_v26", TestStrategy.s10_v2_optimized_v26, batchCandleCounts = optimisationCandleCounts),
    Entry("s13_optimized_v21", TestStrategy.s13_optimized_v21, batchCandleCounts = optimisationCandleCounts),
    Entry("s13_optimized_v22", TestStrategy.s13_optimized_v22, batchCandleCounts = optimisationCandleCounts),
    Entry("s13_optimized_v23", TestStrategy.s13_optimized_v23, batchCandleCounts = optimisationCandleCounts),
    Entry("s13_optimized_v24", TestStrategy.s13_optimized_v24, batchCandleCounts = optimisationCandleCounts),
    Entry("s13_optimized_v25", TestStrategy.s13_optimized_v25, batchCandleCounts = optimisationCandleCounts),
    Entry("s1_v2_optimized_v23", TestStrategy.s1_v2_optimized_v23, batchCandleCounts = optimisationCandleCounts),
    Entry("s1_v2_optimized_v24", TestStrategy.s1_v2_optimized_v24, batchCandleCounts = optimisationCandleCounts),
    Entry("s1_v2_optimized_v25", TestStrategy.s1_v2_optimized_v25, batchCandleCounts = optimisationCandleCounts),
    Entry("s1_v2_optimized_v26", TestStrategy.s1_v2_optimized_v26, batchCandleCounts = optimisationCandleCounts),
    Entry("s12_optimized_v7", TestStrategy.s12_optimized_v7, batchCandleCounts = optimisationCandleCounts),
    Entry("s12_optimized_v8", TestStrategy.s12_optimized_v8, batchCandleCounts = optimisationCandleCounts),
    Entry("s12_optimized_v9", TestStrategy.s12_optimized_v9, batchCandleCounts = optimisationCandleCounts),
    Entry("s12_optimized_v10", TestStrategy.s12_optimized_v10, batchCandleCounts = optimisationCandleCounts)
  )

  val batch: List[Entry] = entries.filter(_.includeInBatch)
}
