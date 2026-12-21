package currexx.clients

import cats.effect.{Async, IO}

import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.duration.FiniteDuration

// HTTP backoff uses Cats Effect sleep, independently of the market and order lookup clocks.
private[clients] final class RecordingAsync extends Async[IO] {
  private val io       = IO.asyncForIO
  private val recorded = AtomicReference(List.empty[FiniteDuration])

  export io.{canceled, cede, cont, deferred, evalOn, executionContext, flatMap, forceR, handleErrorWith, monotonic}
  export io.{onCancel, pure, raiseError, realTime, ref, start, suspend, tailRecM, uncancelable}

  def sleep(time: FiniteDuration): IO[Unit] = IO(recorded.updateAndGet(_ :+ time)).void
  def sleeps: List[FiniteDuration]          = recorded.get
}
