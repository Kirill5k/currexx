package currexx.backtest.services

import cats.Applicative
import cats.data.State
import cats.effect.kernel.{Deferred, Fiber, Outcome, Poll, Ref, Temporal, Unique}

import java.util.concurrent.TimeoutException
import scala.concurrent.duration.{Duration, FiniteDuration}
import scala.util.control.NonFatal

/** A step of a simulation, run on the calling thread.
  *
  * A simulation is sequential: nothing in it waits, runs side by side or is cancelled. A fiber would keep track of all that for every one
  * of the dozens of effects that a candle takes, which costs more than what they do.
  */
trait Sim[A]:
  def run(): A

object Sim {
  given Temporal[Sim] with
    override def pure[A](a: A): Sim[A]                                   = () => a
    override def flatMap[A, B](fa: Sim[A])(f: A => Sim[B]): Sim[B]       = () => f(fa.run()).run()
    override def map[A, B](fa: Sim[A])(f: A => B): Sim[B]                = () => f(fa.run())
    override val unit: Sim[Unit]                                         = pure(())
    override def tailRecM[A, B](a: A)(f: A => Sim[Either[A, B]]): Sim[B] = () => {
      @scala.annotation.tailrec
      def loop(current: A): B = f(current).run() match
        case Left(next)    => loop(next)
        case Right(result) => result
      loop(a)
    }
    override def raiseError[A](e: Throwable): Sim[A]                            = () => throw e
    override def handleErrorWith[A](fa: Sim[A])(f: Throwable => Sim[A]): Sim[A] = () =>
      try fa.run()
      catch case NonFatal(e) => f(e).run()

    // Nothing can cancel a simulation
    override def canceled: Sim[Unit]                                = unit
    override def onCancel[A](fa: Sim[A], fin: Sim[Unit]): Sim[A]    = fa
    override def uncancelable[A](body: Poll[Sim] => Sim[A]): Sim[A] = body(new Poll[Sim] { def apply[B](fb: Sim[B]): Sim[B] = fb })
    override def forceR[A, B](fa: Sim[A])(fb: Sim[B]): Sim[B]       = flatMap(attempt(fa))(_ => fb)

    // A started step is over before the step that started it goes on
    override def start[A](fa: Sim[A]): Sim[Fiber[Sim, Throwable, A]] = map(attempt(fa))(result => finished(outcome(result)))
    override def racePair[A, B](
        fa: Sim[A],
        fb: Sim[B]
    ): Sim[Either[(Outcome[Sim, Throwable, A], Fiber[Sim, Throwable, B]), (Fiber[Sim, Throwable, A], Outcome[Sim, Throwable, B])]] =
      map(attempt(fa))(result => Left(outcome(result) -> finished(Outcome.canceled)))
    override def timeout[A](fa: Sim[A], duration: Duration)(implicit ev: TimeoutException <:< Throwable): Sim[A] = fa
    override def never[A]: Sim[A]                       = raiseError(new IllegalStateException("A simulation cannot wait"))
    override def cede: Sim[Unit]                        = unit
    override def sleep(time: FiniteDuration): Sim[Unit] = unit
    override def applicative: Applicative[Sim]          = this
    override def unique: Sim[Unique.Token]              = () => new Unique.Token
    override def monotonic: Sim[FiniteDuration]         = () => Duration.fromNanos(System.nanoTime())
    override def realTime: Sim[FiniteDuration]          = () => Duration(System.currentTimeMillis(), "ms")
    override def ref[A](a: A): Sim[Ref[Sim, A]]         = () => new SimRef(a)
    override def deferred[A]: Sim[Deferred[Sim, A]]     = () => new SimDeferred[A]

    private def outcome[A](result: Either[Throwable, A]): Outcome[Sim, Throwable, A] =
      result.fold(Outcome.errored, a => Outcome.succeeded(pure(a)))

    private def finished[A](result: Outcome[Sim, Throwable, A]): Fiber[Sim, Throwable, A] = new Fiber:
      def cancel: Sim[Unit]                     = unit
      def join: Sim[Outcome[Sim, Throwable, A]] = pure(result)

  final private class SimRef[A](private var value: A) extends Ref[Sim, A]:
    override def get: Sim[A]                       = () => value
    override def set(a: A): Sim[Unit]              = () => value = a
    override def update(f: A => A): Sim[Unit]      = () => value = f(value)
    override def modify[B](f: A => (A, B)): Sim[B] = () => {
      val (next, result) = f(value)
      value = next
      result
    }
    override def tryUpdate(f: A => A): Sim[Boolean]                    = () => { value = f(value); true }
    override def tryModify[B](f: A => (A, B)): Sim[Option[B]]          = () => Some(modify(f).run())
    override def tryModifyState[B](state: State[A, B]): Sim[Option[B]] = tryModify(state.runF.value(_).value)
    override def modifyState[B](state: State[A, B]): Sim[B]            = modify(state.runF.value(_).value)
    override def access: Sim[(A, A => Sim[Boolean])]                   = () => {
      val snapshot = value
      (
        snapshot,
        next =>
          () =>
            if (value.asInstanceOf[AnyRef] eq snapshot.asInstanceOf[AnyRef]) { value = next; true }
            else false
      )
    }

  final private class SimDeferred[A] extends Deferred[Sim, A]:
    private var value                         = Option.empty[A]
    override def get: Sim[A]                  = () => value.getOrElse(throw new IllegalStateException("A simulation cannot wait"))
    override def tryGet: Sim[Option[A]]       = () => value
    override def complete(a: A): Sim[Boolean] = () => {
      val first = value.isEmpty
      if (first) value = Some(a)
      first
    }
}
