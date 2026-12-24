package currexx.backtest.longhistory

import currexx.domain.market.CandleCount

import scala.collection.immutable.SortedMap

object LongHistoryResultFixture:
  /** What a strategy that only just passed looks like. */
  val passed: LongHistoryResult = LongHistoryResult(
    candleCount = CandleCount.fromUnsafe(250),
    trades = 900,
    netProfit = BigDecimal("8100.25"),
    stressedNetProfit = BigDecimal("7380.25"),
    profitByYear = SortedMap(2016 -> BigDecimal("4100.25"), 2017 -> BigDecimal(4000)),
    tStatistic = 2.4,
    luckierCopies = Some(1)
  )
