package currexx.backtest

import currexx.core.trade.{Rule, StrategyCheck, TradeAction}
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
      // Discover definitions only in the test: production registration keeps a deliberate order.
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

    "use the 14 ATR price stop as an independent exit in the s1 and s5 families" in {
      val familyEntries = StrategyCatalogue.entries.filter { entry =>
        entry.name.startsWith("s1_v2_optimized") || entry.name.startsWith("s5_optimized")
      }
      familyEntries.foreach { entry =>
        withClue(s"${entry.name}: ") {
          (entry.strategy.indicator.leaves must contain).allOf(
            Indicator.ValueTracking(ValueRole.Volatility, ValueSource.Close, ValueTransformation.ATR(14)),
            Indicator.ValueTracking(ValueRole.Price, ValueSource.Close, ValueTransformation.SMA(1))
          )
          val stops = entry.strategy.rules.closeRules.collect { case Rule(TradeAction.ClosePosition, Rule.Condition.AnyOf(conditions)) =>
            conditions.collect { case stop: Rule.Condition.PriceMovedAgainstEntry => stop }
          }.flatten
          stops mustBe List(Rule.Condition.PriceMovedAgainstEntry(nAtr = 14.0))
        }
      }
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
