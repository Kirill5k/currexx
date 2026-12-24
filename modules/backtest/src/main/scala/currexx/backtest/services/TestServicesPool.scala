package currexx.backtest.services

import cats.effect.Async
import cats.effect.std.Queue
import cats.syntax.applicativeError.*
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.traverse.*
import currexx.backtest.TestSettings

/** A bounded number of simulated accounts, reused because a search runs many thousands of simulations. */
final class TestServicesPool[F[_]] private (available: Queue[F, TestServices[Sim]])(using F: Async[F]) {

  /** Resets an account that is not in use, waiting for one if necessary, runs the simulation on it as a single block and gives it back. */
  def use[A](settings: TestSettings)(simulation: TestServices[Sim] => Sim[A]): F[A] =
    for
      services <- available.take
      result   <- F.delay(services.reset(settings).flatMap(_ => simulation(services)).run()).attempt
      _        <- available.offer(services)
      value    <- F.fromEither(result)
    yield value
}

object TestServicesPool:
  /** @param poolSize
    *   how many simulations can run at the same time
    */
  def make[F[_]](initialSettings: TestSettings, poolSize: Int)(using F: Async[F]): F[TestServicesPool[F]] =
    for
      queue    <- Queue.bounded[F, TestServices[Sim]](poolSize)
      services <- F.delay(List.fill(poolSize)(TestServices.make[Sim](initialSettings).run()))
      _        <- services.traverse(queue.offer)
    yield new TestServicesPool(queue)
