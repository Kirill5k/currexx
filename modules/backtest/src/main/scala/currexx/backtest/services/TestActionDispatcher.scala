package currexx.backtest.services

import cats.effect.Ref
import currexx.core.common.action.{Action, ActionDispatcher}
import fs2.Stream

/** Keeps the actions of the current bar, newest first, until the simulator processes them. */
final private[services] class TestActionDispatcher[F[_]](pending: Ref[F, List[Action]]) extends ActionDispatcher[F]:
  override def dispatch(action: Action): F[Unit] = pending.update(action :: _)
  override def actions: Stream[F, Action]        = Stream.empty
