package currexx.backtest.optimizer

/** How a candidate's scores in the search folds become the one number that selection sorts by: their average.
  *
  * A losing fold counts with its negative score, so candidates that fail somewhere are still told apart. One outstanding fold is worth
  * little, because the scoring function limits what a fold can score.
  *
  * Not always over every fold. `FoldRotatingEvaluator` withholds one per generation so that selection cannot climb a single regime, and
  * `combineExcluding` is where that happens - in the aggregation rather than in the backtest, so a rotation is free and the run's closing
  * figure can still be taken over all of them.
  */
object FoldAggregation {

  def combine(foldScores: List[Double]): Double =
    if (foldScores.isEmpty) 0.0 else foldScores.sum / foldScores.size

  /** The average of every fold except the one at `excludedIndex`, if any. `None` is the full fold set. */
  def combineExcluding(foldScores: List[Double], excludedIndex: Option[Int]): Double =
    excludedIndex match
      case None           => combine(foldScores)
      case Some(excluded) => combine(foldScores.zipWithIndex.filterNot(_._2 == excluded).map(_._1))
}
