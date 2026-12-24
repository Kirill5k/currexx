package currexx.backtest.optimizer

import cats.{FlatMap, Parallel}
import cats.effect.Async
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.algorithms.*
import currexx.algorithms.operators.*
import currexx.algorithms.operators.species.SpeciesOperators
import currexx.algorithms.progress.Tracker
import currexx.backtest.{OrderStats, StrategyCatalogue, TestStrategy}
import currexx.backtest.longhistory.LongHistoryTest
import currexx.backtest.optimizer.reporting.{CandidateDisplay, OptimisationReportBuilder, ReportingTracker, RunDiagnostics}
import currexx.core.signal.SignalDetector
import fs2.io.file.Path

import scala.util.Random

/** A configured search that appends diagnostics after selection, retaining explicit replay access for callers. */
trait Optimisation[F[_]]:
  def optimise(using Random): F[OptimisationResult]
  def searchSpace: OptimisationSearchSpace
  def tracker: Tracker[F, TestStrategy]
  def validate(candidate: TestStrategy): F[List[OrderStats]]

object Optimisation {

  /** @param longHistoryTest
    *   decides about the best new finalist. Without it the finalists are compared on the round's selection months.
    */
  def make[F[_]: {Async, Parallel}](
      round: OptimisationRound,
      evaluatorPoolSize: Int,
      catalogue: List[StrategyCatalogue.Entry] = StrategyCatalogue.entries,
      outputDirectory: Path = Tracker.defaultOutputDirectory,
      longHistoryTest: Option[LongHistoryTest[F]] = None
  )(using Random): F[Optimisation[F]] =
    for
      _ <- Async[F].raiseWhen(round.corpus.validationFold.isEmpty)(
        new IllegalArgumentException("Strategy upgrade decisions require a nonempty selection period")
      )
      space     <- Async[F].fromEither(OptimisationSearchSpace.forRound(round))
      baselines <- Async[F].fromEither(
        FinalistAssembler.protectedBaselines(space, round.extraSeeds.map(_.strategy), round.shortlistSize)
      )
      _           <- Async[F].fromEither(checkCandleWindow(round, baselines))
      diagnostics <- RunDiagnostics.make[F]
      operators   <- OptimisationSearchOperators.make[F](space, round.extraSeeds.map(_.strategy))
      // Room for nearly every line of a round. With much more, the garbage collector would be busy all the time.
      detector  <- Async[F].delay(SignalDetector.shared(maxBytes = Runtime.getRuntime.maxMemory() / 8))
      objective <- OptimisationObjective.make[F](
        corpus = round.corpus,
        signalDetector = detector,
        strategy = round.strategy,
        poolSize = evaluatorPoolSize,
        candleCount = round.candleCount,
        scoringFunction = round.scoringFunction,
        searchSpace = Some(space),
        diagnostics = Some(diagnostics),
        searchObjective = round.searchObjective,
        upgradePolicy = round.upgradePolicy
      )
      renderCandidate = CandidateDisplay.forTarget(round.target)
      markdown <- Tracker.markdown[F, TestStrategy](
        algorithmName = round.parameters.name,
        label = round.name,
        logInterval = 10,
        showTopMember = true,
        showTopN = 3,
        showStats = false,
        finalTopN = baselines.shortlistSize,
        renderIndividual = renderCandidate,
        outputDirectory = outputDirectory
      )
      logging <- Tracker.logging[F, TestStrategy](
        label = round.name,
        logInterval = 10,
        showTopMember = true,
        showTopN = 3,
        showStats = false,
        finalTopN = baselines.shortlistSize,
        renderIndividual = renderCandidate
      )
      progressTracker = new ReportingTracker(Tracker.composite(markdown, logging), diagnostics, round)
    yield new Live(round, space, baselines, operators, objective, longHistoryTest, progressTracker, diagnostics, catalogue)

  // The base and the seeds are validated whatever they score, so a window too short for one of them would otherwise surface only as a
  // base that cannot trade once the whole search has run.
  private def checkCandleWindow(round: OptimisationRound, baselines: FinalistAssembler.Baselines): Either[IllegalArgumentException, Unit] =
    baselines.candidates.zipWithIndex
      .collectFirst {
        case (candidate, index) if candidate.indicator.requiredCandles > round.candleCount.value =>
          val owner = if index == 0 then "its base strategy" else "one of its seeds"
          new IllegalArgumentException(
            s"Round ${round.name} reads ${round.candleCount.value} candles, but the volatility regime of $owner needs " +
              s"${candidate.indicator.requiredCandles}"
          )
      }
      .toLeft(())

  private[optimizer] def assemblingValidator[F[_]: FlatMap](
      archive: SearchArchive[F],
      assembler: FinalistAssembler[F],
      validator: Validator[F, TestStrategy]
  ): Validator[F, TestStrategy] = new Validator[F, TestStrategy]:
    override def validate(population: EvaluatedPopulation[TestStrategy]): F[ValidatedPopulation[TestStrategy]] =
      archive.candidates
        .flatMap(assembler.assemble(population, _))
        .flatMap(validator.validate)

  final private class Live[F[_]](
      round: OptimisationRound,
      space: OptimisationSearchSpace,
      baselines: FinalistAssembler.Baselines,
      operators: OptimisationSearchOperators[F],
      objective: OptimisationObjective.Operators[F],
      longHistoryTest: Option[LongHistoryTest[F]],
      progressTracker: ReportingTracker[F],
      diagnostics: RunDiagnostics[F],
      catalogue: List[StrategyCatalogue.Entry]
  )(using F: Async[F])
      extends Optimisation[F] {

    override def optimise(using Random): F[OptimisationResult] =
      for
        started   <- F.monotonic
        finalists <- round.parameters match
          case params: Parameters.GA   => ga(params)
          case params: Parameters.SCGA => scga(params)
        // Written before the decision, so that an error in the long-history test does not lose what a long search has found
        _        <- reporting(progressTracker.displayCompletedRankings(finalists))
        result   <- longHistoryTest.fold(decideOnSelectionMonths(finalists))(decideOnLongHistory(finalists, _))
        finished <- F.monotonic
        snapshot <- diagnostics.snapshot
        builder = new OptimisationReportBuilder(round, space, objective.inspect, diagnostics, catalogue)
        _ <- reporting(builder.build(result, snapshot, finished - started).flatMap(progressTracker.displayReport))
      yield result

    private def ga(params: Parameters.GA)(using Random): F[ValidatedPopulation[TestStrategy]] =
      for
        selector  <- Selector.tournament[F, TestStrategy]
        elitism   <- Elitism.simple[F, TestStrategy]
        finalists <- search(FinalistAssembler.ga(space, baselines, rescore)) { (evaluator, validator) =>
          OptimisationAlgorithm
            .ga(operators.initialiser, operators.crossover, operators.mutator, evaluator, validator, selector, elitism, progressTracker)
            .optimise(round.strategy, params)
        }
      yield finalists

    private def scga(params: Parameters.SCGA)(using Random): F[ValidatedPopulation[TestStrategy]] =
      for
        species <- SpeciesOperators.make[F, TestStrategy](operators.distance)
        assembler = FinalistAssembler.scga(
          space,
          baselines,
          rescore,
          species.speciation,
          operators.distance,
          params.speciesRadius,
          params.effectiveMaxSpecies
        )
        finalists <- search(assembler) { (evaluator, validator) =>
          OptimisationAlgorithm
            .scga(operators.initialiser, operators.crossover, operators.mutator, evaluator, validator, species, progressTracker)
            .optimise(round.strategy, params)
        }
      yield finalists

    private def rescore(candidate: TestStrategy): F[(TestStrategy, Fitness)] =
      objective.evaluator.evaluateIndividual(candidate, EvaluationPhase.Rescore)

    // The finalists come from the last population and from the best candidates seen on the way there
    private def search(assembler: FinalistAssembler[F])(
        run: (Evaluator[F, TestStrategy], Validator[F, TestStrategy]) => F[ValidatedPopulation[TestStrategy]]
    ): F[ValidatedPopulation[TestStrategy]] =
      for
        archive   <- SearchArchive.make[F](assembler.shortlistSize)
        validator <- Validator.shortlisted[F, TestStrategy](assembler.shortlistSize, objective.validationObjective)
        finalists <- run(objective.evaluator.observingSearch(archive.record), assemblingValidator(archive, assembler, validator))
      yield finalists

    private def decideOnSelectionMonths(finalists: ValidatedPopulation[TestStrategy]): F[OptimisationResult] =
      for
        base     <- objective.selectionEvidence(space.template)
        evidence <- finalists.toList.traverse(candidate => objective.selectionEvidence(candidate._1))
        decision <- F.fromEither(UpgradePolicy.decide(base, evidence, round.upgradePolicy))
      yield OptimisationResult(finalists, decision, base)

    /** Tests the best finalist the search found itself, not the base or the seeds, which are known strategies. One test per round is
      * enough: every further strategy tested is another chance for luck to pass.
      */
    private def decideOnLongHistory(finalists: ValidatedPopulation[TestStrategy], test: LongHistoryTest[F]): F[OptimisationResult] = {
      def evidence(candidate: TestStrategy): F[SelectionEvidence] =
        test
          .simulate(candidate, round.candleCount)
          .flatMap(stats => F.fromEither(SelectionEvidence.fromStats(candidate, stats, round.scoringFunction)))

      val challenger = finalists.collectFirst {
        case (candidate, _, validation) if !baselines.candidates.contains(candidate) && Validator.passesGate(validation) => candidate
      }
      for
        base     <- evidence(baselines.base)
        decision <- challenger.fold[F[UpgradeDecision]](F.pure(UpgradeDecision.RetainBase(Nil))) { candidate =>
          for
            measured <- evidence(candidate)
            tested   <- test.test(candidate, round.candleCount)
            decision <- F.fromEither(UpgradePolicy.decideOnLongHistory(base, measured, tested))
          yield decision
        }
      yield OptimisationResult(finalists, decision, base, DecisionBasis.LongHistory)
    }

    // A result that cannot be reported is still a result
    private def reporting(output: F[Unit]): F[Unit] =
      output.handleErrorWith(error => progressTracker.displayReportFailure(error).attempt.void)

    override val searchSpace: OptimisationSearchSpace                   = space
    override val tracker: Tracker[F, TestStrategy]                      = progressTracker
    override def validate(candidate: TestStrategy): F[List[OrderStats]] = objective.validate(candidate)
  }
}
