package currexx.backtest.optimizer

import currexx.algorithms.ValidatedPopulation
import currexx.backtest.TestStrategy

/** The data an upgrade decision was made on. */
enum DecisionBasis:
  /** The months the finalists were ranked on, compared under [[UpgradePolicyConfig]]. Walk-forward searches are decided this way. */
  case SelectionMonths

  /** Years that no search reads. See [[currexx.backtest.longhistory.LongHistoryTest]]. */
  case LongHistory

/** The selection decision is complete before reporting and before any forward-period evaluation. */
final case class OptimisationResult(
    finalists: ValidatedPopulation[TestStrategy],
    decision: UpgradeDecision,
    base: SelectionEvidence,
    basis: DecisionBasis = DecisionBasis.SelectionMonths
)
