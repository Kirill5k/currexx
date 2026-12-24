package currexx.backtest.services

import cats.effect.{IO, Temporal}
import cats.effect.std.KeyedMutex
import cats.effect.unsafe.implicits.global
import currexx.backtest.{TestSettings, TestStrategy}
import currexx.domain.market.CurrencyPair
import org.scalatest.matchers.must.Matchers
import org.scalatest.wordspec.AnyWordSpec

import scala.concurrent.duration.*

class SimSpec extends AnyWordSpec with Matchers {
  private val F = Temporal[Sim]

  "A Sim" should {
    "do nothing until it is run, and do it again when it is run again" in {
      val counter = F.ref(0).run()
      val step    = F.flatMap(counter.update(_ + 1))(_ => counter.get)

      counter.get.run() mustBe 0
      step.run() mustBe 1
      step.run() mustBe 2
    }

    "raise and handle errors" in {
      val error = new IllegalStateException("broken")

      F.attempt(F.raiseError[Int](error)).run() mustBe Left(error)
      F.handleErrorWith(F.map(F.raiseError[Int](error))(_ + 1))(_ => F.pure(7)).run() mustBe 7
      (the[IllegalStateException] thrownBy F.raiseError[Int](error).run() must have).message("broken")
    }

    "loop over a long history without using up the stack" in {
      F.tailRecM(0)(i => F.pure(if (i < 1000000) Left(i + 1) else Right(i))).run() mustBe 1000000
    }

    "run what is guarded by a lock or a time limit" in {
      val guarded = F.flatMap(KeyedMutex[Sim, String])(_.lock("EURUSD").surround(F.pure("done")))

      guarded.run() mustBe "done"
      F.timeout(F.pure("quote"), 1.second).run() mustBe "quote"
    }
  }

  "A TestServicesPool" should {
    "have an account back after a simulation that failed" in {
      val strategy = TestStrategy.s2_optimized
      val settings = TestSettings.make(CurrencyPair.fromUnsafe("EURUSD"), strategy.rules, List(strategy.indicator))
      val outcome  = for
        pool   <- TestServicesPool.make[IO](settings, poolSize = 1)
        failed <- pool.use(settings)(_ => F.raiseError[Int](new IllegalStateException("broken"))).attempt
        next   <- pool.use(settings)(_.getAllOrders)
      yield (failed.isLeft, next)

      outcome.timeout(10.seconds).unsafeRunSync() mustBe (true, Nil)
    }
  }
}
