package currexx.backtest

import currexx.core.trade.StrategyCheck
import currexx.domain.market.CandleCount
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

    "preserve batch membership, strategy identities and evaluation order" in {
      val existing = List(
        "s2_optimized"       -> TestStrategy.s2_optimized,
        "s2_optimized_v2"    -> TestStrategy.s2_optimized_v2,
        "s2_optimized_v3"    -> TestStrategy.s2_optimized_v3,
        "s10"                -> TestStrategy.s10,
        "s10_optimized"      -> TestStrategy.s10_optimized,
        "s10_v2"             -> TestStrategy.s10_v2,
        "s5_optimized_v2"    -> TestStrategy.s5_optimized_v2,
        "s5_optimized_v3"    -> TestStrategy.s5_optimized_v3,
        "s1_v2_optimized"    -> TestStrategy.s1_v2_optimized,
        "s1_v2_optimized_v2" -> TestStrategy.s1_v2_optimized_v2,
        "s4_optimized_v1"    -> TestStrategy.s4_optimized_v1,
        "s4_optimized_v2"    -> TestStrategy.s4_optimized_v2,
        "s6_optimized"       -> TestStrategy.s6_optimized,
        "s6"                 -> TestStrategy.s6,
        "s13"                -> TestStrategy.s13,
        "s13_optimized"      -> TestStrategy.s13_optimized,
        "s12"                -> TestStrategy.s12,
        "s12_optimized"      -> TestStrategy.s12_optimized
      )

      val additions = List(
        "s2_optimized_v23"     -> TestStrategy.s2_optimized_v23,
        "s2_optimized_v24"     -> TestStrategy.s2_optimized_v24,
        "s2_optimized_v25"     -> TestStrategy.s2_optimized_v25,
        "s10_optimized_v19"    -> TestStrategy.s10_optimized_v19,
        "s10_optimized_v20"    -> TestStrategy.s10_optimized_v20,
        "s10_optimized_v21"    -> TestStrategy.s10_optimized_v21,
        "s10_optimized_v22"    -> TestStrategy.s10_optimized_v22,
        "s10_optimized_v23"    -> TestStrategy.s10_optimized_v23,
        "s5_optimized_v17"     -> TestStrategy.s5_optimized_v17,
        "s5_optimized_v18"     -> TestStrategy.s5_optimized_v18,
        "s5_optimized_v19"     -> TestStrategy.s5_optimized_v19,
        "s5_optimized_v20"     -> TestStrategy.s5_optimized_v20,
        "s5_optimized_v21"     -> TestStrategy.s5_optimized_v21,
        "s4_optimized_v12"     -> TestStrategy.s4_optimized_v12,
        "s4_optimized_v13"     -> TestStrategy.s4_optimized_v13,
        "s4_optimized_v14"     -> TestStrategy.s4_optimized_v14,
        "s4_optimized_v15"     -> TestStrategy.s4_optimized_v15,
        "s4_optimized_v16"     -> TestStrategy.s4_optimized_v16,
        "s4_optimized_v17"     -> TestStrategy.s4_optimized_v17,
        "s6_optimized_v20"     -> TestStrategy.s6_optimized_v20,
        "s6_optimized_v21"     -> TestStrategy.s6_optimized_v21,
        "s6_optimized_v22"     -> TestStrategy.s6_optimized_v22,
        "s6_optimized_v23"     -> TestStrategy.s6_optimized_v23,
        "s10_v2_optimized_v22" -> TestStrategy.s10_v2_optimized_v22,
        "s10_v2_optimized_v23" -> TestStrategy.s10_v2_optimized_v23,
        "s10_v2_optimized_v24" -> TestStrategy.s10_v2_optimized_v24,
        "s10_v2_optimized_v25" -> TestStrategy.s10_v2_optimized_v25,
        "s10_v2_optimized_v26" -> TestStrategy.s10_v2_optimized_v26,
        "s13_optimized_v21"    -> TestStrategy.s13_optimized_v21,
        "s13_optimized_v22"    -> TestStrategy.s13_optimized_v22,
        "s13_optimized_v23"    -> TestStrategy.s13_optimized_v23,
        "s13_optimized_v24"    -> TestStrategy.s13_optimized_v24,
        "s13_optimized_v25"    -> TestStrategy.s13_optimized_v25,
        "s1_v2_optimized_v23"  -> TestStrategy.s1_v2_optimized_v23,
        "s1_v2_optimized_v24"  -> TestStrategy.s1_v2_optimized_v24,
        "s1_v2_optimized_v25"  -> TestStrategy.s1_v2_optimized_v25,
        "s1_v2_optimized_v26"  -> TestStrategy.s1_v2_optimized_v26,
        "s12_optimized_v7"     -> TestStrategy.s12_optimized_v7,
        "s12_optimized_v8"     -> TestStrategy.s12_optimized_v8,
        "s12_optimized_v9"     -> TestStrategy.s12_optimized_v9,
        "s12_optimized_v10"    -> TestStrategy.s12_optimized_v10
      )
      val expected = existing.map { case (name, strategy) =>
        StrategyCatalogue.Entry(name, strategy)
      } ++ additions.map { case (name, strategy) =>
        StrategyCatalogue.Entry(name, strategy, batchCandleCounts = List(CandleCount.fromUnsafe(150)))
      }

      StrategyCatalogue.batch mustBe expected
    }

    "include every retained strategy in batch evaluation" in {
      StrategyCatalogue.entries.filterNot(_.includeInBatch) mustBe empty
    }
  }
}
