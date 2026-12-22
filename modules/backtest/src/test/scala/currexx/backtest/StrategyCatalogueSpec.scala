package currexx.backtest

import currexx.core.trade.{Rule, StrategyCheck, TradeAction}
import currexx.domain.market.CandleCount
import currexx.domain.signal.{Indicator, ValueRole, ValueSource, ValueTransformation}
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

class StrategyCatalogueSpec extends AnyWordSpec with Matchers {
  "StrategyCatalogue" should {
    StrategyCatalogue.entries.foreach { entry =>
      s"pass strategy validation for ${entry.name}" in
        StrategyCheck
          .validate(List(entry.strategy.indicator), Some(entry.strategy.rules))
          .fold(error => fail(error), _ => succeed)
    }

    "register every public strategy definition under its own name" in {
      // Discover definitions only in the test: production registration keeps deliberate batch inclusion and ordering.
      val definitions = TestStrategy.getClass.getMethods.iterator
        .filter(method => method.getParameterCount == 0 && method.getReturnType == classOf[TestStrategy])
        .map(method => method.getName -> method.invoke(TestStrategy).asInstanceOf[TestStrategy])
        .toMap
      val names = StrategyCatalogue.entries.map(_.name)

      withClue("Duplicate catalogue names: ") {
        names.diff(names.distinct) mustBe empty
      }
      withClue("Unregistered TestStrategy definitions: ") {
        definitions.keySet -- names.toSet mustBe empty
      }
      withClue("Catalogue entries without a matching TestStrategy definition: ") {
        names.toSet -- definitions.keySet mustBe empty
      }
      StrategyCatalogue.entries.foreach { entry =>
        withClue(s"Catalogue entry '${entry.name}' refers to the wrong definition: ") {
          (entry.strategy eq definitions(entry.name)) mustBe true
        }
      }
    }

    "use an ATR price stop as an independent exit in the s1 and s5 families" in {
      val consolidatedBases = Set("s1_v2_optimized", "s1_v2_optimized_v2", "s5_optimized_v2", "s5_optimized_v3", "s5_optimized_v19")
      val familyEntries     = StrategyCatalogue.entries.filter { entry =>
        entry.name.startsWith("s1_v2_optimized") || entry.name.startsWith("s5_optimized")
      }
      familyEntries.foreach { entry =>
        withClue(s"${entry.name}: ") {
          val leaves = entry.strategy.indicator.leaves
          leaves must contain(Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.SMA(1)))
          val atrTrackers = leaves.collect {
            case Indicator.ValueTracking(ValueRole.Volatility, ValueSource.Close, ValueTransformation.ATR(length)) => length
          }
          atrTrackers.size mustBe 1
          val stops = entry.strategy.rules.closeRules.collect { case Rule(TradeAction.ClosePosition, Rule.Condition.AnyOf(conditions)) =>
            conditions.collect { case stop: Rule.Condition.PriceMovedAgainstEntry => stop }
          }.flatten
          stops.size mustBe 1
          if (consolidatedBases.contains(entry.name)) {
            atrTrackers mustBe List(14)
            stops mustBe List(Rule.Condition.PriceMovedAgainstEntry(nAtr = 14.0))
          }
        }
      }
    }

    "preserve batch membership, strategy identities and evaluation order" in {
      import StrategyCatalogue.Entry

      val candles100 = List(CandleCount.fromUnsafe(100))
      val candles104 = List(CandleCount.fromUnsafe(104))
      val candles150 = List(CandleCount.fromUnsafe(150))
      val candles250 = List(CandleCount.fromUnsafe(250))
      val expected   = List(
        Entry("s2_optimized", TestStrategy.s2_optimized),
        Entry("s2_optimized_v2", TestStrategy.s2_optimized_v2),
        Entry("s10_optimized", TestStrategy.s10_optimized),
        Entry("s10_optimized_v21", TestStrategy.s10_optimized_v21, batchCandleCounts = candles150),
        Entry("s10_v2", TestStrategy.s10_v2),
        Entry("s10_v2_optimized_v24", TestStrategy.s10_v2_optimized_v24, batchCandleCounts = candles150),
        Entry("s5_optimized_v2", TestStrategy.s5_optimized_v2),
        Entry("s5_optimized_v3", TestStrategy.s5_optimized_v3),
        Entry("s5_optimized_v19", TestStrategy.s5_optimized_v19, batchCandleCounts = candles150),
        Entry("s1_v2_optimized", TestStrategy.s1_v2_optimized),
        Entry("s1_v2_optimized_v2", TestStrategy.s1_v2_optimized_v2),
        Entry("s4_optimized_v2", TestStrategy.s4_optimized_v2),
        Entry("s4_optimized_v20", TestStrategy.s4_optimized_v20, batchCandleCounts = candles104),
        Entry("s6_optimized", TestStrategy.s6_optimized),
        Entry("s6_optimized_v25", TestStrategy.s6_optimized_v25, batchCandleCounts = candles100),
        Entry("s6_optimized_v28", TestStrategy.s6_optimized_v28, batchCandleCounts = candles100),
        Entry("s6", TestStrategy.s6),
        Entry("s13", TestStrategy.s13),
        Entry("s13_optimized", TestStrategy.s13_optimized),
        Entry("s12", TestStrategy.s12),
        Entry("s12_optimized", TestStrategy.s12_optimized),
        Entry("s2_optimized_v32", TestStrategy.s2_optimized_v32, batchCandleCounts = candles250),
        Entry("s2_optimized_v33", TestStrategy.s2_optimized_v33, batchCandleCounts = candles250),
        Entry("s2_optimized_v34", TestStrategy.s2_optimized_v34, batchCandleCounts = candles250),
        Entry("s2_optimized_v35", TestStrategy.s2_optimized_v35, batchCandleCounts = candles250),
        Entry("s10_optimized_v28", TestStrategy.s10_optimized_v28, batchCandleCounts = candles250),
        Entry("s10_optimized_v29", TestStrategy.s10_optimized_v29, batchCandleCounts = candles250),
        Entry("s10_optimized_v30", TestStrategy.s10_optimized_v30, batchCandleCounts = candles250),
        Entry("s10_optimized_v31", TestStrategy.s10_optimized_v31, batchCandleCounts = candles250),
        Entry("s5_optimized_v26", TestStrategy.s5_optimized_v26, batchCandleCounts = candles250),
        Entry("s5_optimized_v27", TestStrategy.s5_optimized_v27, batchCandleCounts = candles250),
        Entry("s5_optimized_v28", TestStrategy.s5_optimized_v28, batchCandleCounts = candles250),
        Entry("s5_optimized_v29", TestStrategy.s5_optimized_v29, batchCandleCounts = candles250),
        Entry("s4_optimized_v24", TestStrategy.s4_optimized_v24, batchCandleCounts = candles250),
        Entry("s4_optimized_v25", TestStrategy.s4_optimized_v25, batchCandleCounts = candles250),
        Entry("s4_optimized_v26", TestStrategy.s4_optimized_v26, batchCandleCounts = candles250),
        Entry("s4_optimized_v27", TestStrategy.s4_optimized_v27, batchCandleCounts = candles250),
        Entry("s6_optimized_v29", TestStrategy.s6_optimized_v29, batchCandleCounts = candles250),
        Entry("s6_optimized_v30", TestStrategy.s6_optimized_v30, batchCandleCounts = candles250),
        Entry("s6_optimized_v31", TestStrategy.s6_optimized_v31, batchCandleCounts = candles250),
        Entry("s6_optimized_v32", TestStrategy.s6_optimized_v32, batchCandleCounts = candles250),
        Entry("s6_optimized_v33", TestStrategy.s6_optimized_v33, batchCandleCounts = candles250),
        Entry("s10_v2_optimized_v30", TestStrategy.s10_v2_optimized_v30, batchCandleCounts = candles250),
        Entry("s10_v2_optimized_v31", TestStrategy.s10_v2_optimized_v31, batchCandleCounts = candles250),
        Entry("s10_v2_optimized_v32", TestStrategy.s10_v2_optimized_v32, batchCandleCounts = candles250),
        Entry("s10_v2_optimized_v33", TestStrategy.s10_v2_optimized_v33, batchCandleCounts = candles250),
        Entry("s13_optimized_v30", TestStrategy.s13_optimized_v30, batchCandleCounts = candles250),
        Entry("s13_optimized_v31", TestStrategy.s13_optimized_v31, batchCandleCounts = candles250),
        Entry("s13_optimized_v32", TestStrategy.s13_optimized_v32, batchCandleCounts = candles250),
        Entry("s13_optimized_v33", TestStrategy.s13_optimized_v33, batchCandleCounts = candles250),
        Entry("s1_v2_optimized_v31", TestStrategy.s1_v2_optimized_v31, batchCandleCounts = candles250),
        Entry("s1_v2_optimized_v32", TestStrategy.s1_v2_optimized_v32, batchCandleCounts = candles250),
        Entry("s1_v2_optimized_v33", TestStrategy.s1_v2_optimized_v33, batchCandleCounts = candles250),
        Entry("s1_v2_optimized_v34", TestStrategy.s1_v2_optimized_v34, batchCandleCounts = candles250),
        Entry("s1_v2_optimized_v35", TestStrategy.s1_v2_optimized_v35, batchCandleCounts = candles250),
        Entry("s12_optimized_v14", TestStrategy.s12_optimized_v14, batchCandleCounts = candles250),
        Entry("s12_optimized_v15", TestStrategy.s12_optimized_v15, batchCandleCounts = candles250),
        Entry("s12_optimized_v16", TestStrategy.s12_optimized_v16, batchCandleCounts = candles250),
        Entry("s12_optimized_v17", TestStrategy.s12_optimized_v17, batchCandleCounts = candles250),
        Entry("s12_optimized_v18", TestStrategy.s12_optimized_v18, batchCandleCounts = candles250)
      )

      StrategyCatalogue.batch mustBe expected
    }

    "include every retained strategy in batch evaluation" in {
      StrategyCatalogue.entries.filterNot(_.includeInBatch) mustBe empty
    }

    "read every strategy from a window long enough for its volatility regime" in {
      val uncovered = for
        entry <- StrategyCatalogue.entries
        count <- entry.batchCandleCounts
        if entry.strategy.indicator.requiredCandles > count.value
      yield s"${entry.name} needs ${entry.strategy.indicator.requiredCandles} candles and is run at ${count.value}"

      uncovered mustBe empty
    }
  }
}
