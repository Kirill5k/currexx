package currexx.core.monitor

import cats.data.NonEmptyList
import cats.effect.{Deferred, IO}
import currexx.core.MockActionDispatcher
import currexx.core.common.action.Action
import currexx.core.fixtures.{Markets, Monitors, Users}
import currexx.core.monitor.db.MonitorRepository
import currexx.domain.market.{CandleCount, Interval}
import currexx.domain.monitor.Schedule
import currexx.domain.user.UserId
import fs2.Stream
import kirill5k.common.cats.Clock
import kirill5k.common.cats.test.IOWordSpec

import java.time.Instant
import scala.concurrent.duration.*

class MonitorServiceSpec extends IOWordSpec {

  "A MonitorService" when {
    val now         = Monitors.queriedAt.plusSeconds(1.hour.toSeconds)
    given Clock[IO] = Clock.mock[IO](now)

    "update" should {
      "update active monitor properties in the db and reschedule from the persisted monitor" in {
        val (repo, disp) = mocks
        val updateReq    = Monitors.updateMarketData()
        when(repo.update(any[UpdateMonitor])).thenReturnIO(Monitors.marketData)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.update(updateReq)
        yield res

        result.asserting { res =>
          verify(repo).update(updateReq)
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L))
          res mustBe ()
        }
      }

      "update inactive monitor without rescheduling and invalidate previous generation" in {
        val (repo, disp) = mocks
        val inactiveReq  = Monitors.updateMarketData(active = false)
        val inactive     = Monitors.marketData.copy(active = false)
        when(repo.create(any[CreateMonitor])).thenReturnIO(Monitors.marketData)
        when(repo.update(any[UpdateMonitor])).thenReturnIO(inactive)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.create(Monitors.createMarketData())
          _   <- svc.update(inactiveReq)
          _   <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
        yield ()

        result.asserting { _ =>
          verify(repo).update(inactiveReq)
          verify(repo, never).find(any[UserId], any[MonitorId])
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L))
        }
      }
    }

    "resume" should {
      "set active to true and reschedule monitor" in {
        val (repo, disp) = mocks
        when(repo.activate(any[UserId], any[MonitorId], any[Boolean])).thenReturnIO(Monitors.marketData)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.resume(Users.uid, Monitors.mid)
        yield res

        result.asserting { res =>
          verify(repo).activate(Users.uid, Monitors.mid, true)
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L))
          res mustBe ()
        }
      }

      "serialize overlapping pause and resume so a resumed monitor keeps a current generation" in {
        val (repo, disp) = mocks
        val paused       = Monitors.marketData.copy(active = false)
        val result       = for
          pauseEntered <- Deferred[IO, Unit]
          releasePause <- Deferred[IO, Unit]
          _ = when(repo.activate(Users.uid, Monitors.mid, false))
            .thenReturn(pauseEntered.complete(()) *> releasePause.get.as(paused))
          _ = when(repo.activate(Users.uid, Monitors.mid, true)).thenReturnIO(Monitors.marketData)
          _ = when(repo.find(Users.uid, Monitors.mid)).thenReturnIO(Monitors.marketData)
          _ = when(repo.updateQueriedTimestamp(Users.uid, Monitors.mid)).thenReturnIO(Monitors.marketData)
          svc         <- MonitorService.make[IO](repo, disp)
          pauseFiber  <- svc.pause(Users.uid, Monitors.mid).start
          _           <- pauseEntered.get
          resumeFiber <- svc.resume(Users.uid, Monitors.mid).start
          _           <- releasePause.complete(())
          _           <- pauseFiber.joinWithNever
          _           <- resumeFiber.joinWithNever
          scheduled = disp.submittedActions.collect { case s: Action.ScheduleMonitor => s }
          _ <- svc.runScheduled(Users.uid, Monitors.mid, scheduled.last.generation)
        yield scheduled

        result.asserting { scheduled =>
          scheduled mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 2L))
          disp.submittedActions must contain(
            Action.FetchMarketData(
              Users.uid,
              Monitors.marketData.currencyPairs,
              Monitors.marketData.interval,
              Monitors.marketData.candleCount
            )
          )
        }
      }
    }

    "pause" should {
      "set active to false and cancel superseded triggers" in {
        val (repo, disp) = mocks
        when(repo.create(any[CreateMonitor])).thenReturnIO(Monitors.marketData)
        when(repo.activate(any[UserId], any[MonitorId], any[Boolean])).thenReturnIO(Monitors.marketData)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.create(Monitors.createMarketData())
          res <- svc.pause(Users.uid, Monitors.mid)
          _   <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
        yield res

        result.asserting { res =>
          verify(repo).activate(Users.uid, Monitors.mid, false)
          verify(repo, never).find(any[UserId], any[MonitorId])
          res mustBe ()
        }
      }
    }

    "create" should {
      "store monitor in db and submit query monitor action when schedule is periodic" in {
        val (repo, disp) = mocks
        when(repo.create(any[CreateMonitor])).thenReturnIO(Monitors.marketData.copy(lastQueriedAt = None))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          mid <- svc.create(Monitors.createMarketData())
        yield mid

        result.asserting { mid =>
          verify(repo).create(Monitors.createMarketData())
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 0.seconds, 1L))
          mid mustBe Monitors.mid
        }
      }

      "store monitor in db and reschedule when schedule is cron" in {
        val schedule     = Schedule.Cron("0 7,20 * * 1-5").value
        val (repo, disp) = mocks
        when(repo.create(any[CreateMonitor])).thenReturnIO(Monitors.marketData.copy(schedule = schedule))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          mid <- svc.create(Monitors.createMarketData(schedule = schedule))
        yield mid

        result.asserting { mid =>
          verify(repo).create(Monitors.createMarketData(schedule = schedule))
          disp.submittedActions must have size 1
          disp.submittedActions.head mustBe an[Action.ScheduleMonitor]
          mid mustBe Monitors.mid
        }
      }
    }

    "rescheduleAll" should {
      "schedule monitors without lastQueriedAt to start immediately" in {
        val (repo, disp) = mocks
        when(repo.stream).thenReturn(Stream(Monitors.marketData.copy(lastQueriedAt = None)))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.rescheduleAll
        yield res

        result.asserting { res =>
          verify(repo).stream
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 0.seconds, 1L))
          res mustBe ()
        }
      }

      "schedule monitors with old lastQueriedAt to start immediately" in {
        val (repo, disp) = mocks
        when(repo.stream).thenReturn(Stream(Monitors.marketData.copy(lastQueriedAt = Some(Instant.parse("2020-01-01T00:00:00Z")))))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.rescheduleAll
        yield res

        result.asserting { res =>
          verify(repo).stream
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 0.seconds, 1L))
          res mustBe ()
        }
      }

      "schedule monitors with recent lastQueriedAt to wait" in {
        val (repo, disp) = mocks
        when(repo.stream).thenReturn(Stream(Monitors.marketData))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.rescheduleAll
        yield res

        result.asserting { res =>
          verify(repo).stream
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L))
          res mustBe ()
        }
      }
      "skip inactive monitors when rescheduling all" in {
        val (repo, disp) = mocks
        when(repo.stream).thenReturn(Stream(Monitors.marketData.copy(active = false)))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.rescheduleAll
        yield res

        result.asserting { res =>
          verify(repo).stream
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }

      "not overwrite a newer schedule published while startup is waiting to schedule an obsolete snapshot" in {
        val (repo, disp) = mocks
        val stale        = Monitors.marketData // 3h periodic schedule -> 2h remaining
        val faster       = stale.copy(schedule = Schedule.Periodic(5.minutes), lastQueriedAt = None)
        val updateReq    = Monitors.updateMarketData(schedule = Schedule.Periodic(5.minutes))

        val result = for
          streamRead    <- Deferred[IO, Unit]
          releaseStream <- Deferred[IO, Unit]
          _ = when(repo.stream).thenReturn(
            Stream.eval(streamRead.complete(()) *> releaseStream.get.as(stale))
          )
          _ = when(repo.update(updateReq)).thenReturnIO(faster)
          _ = when(repo.find(Users.uid, Monitors.mid)).thenReturnIO(faster)
          _ = when(repo.updateQueriedTimestamp(Users.uid, Monitors.mid)).thenReturnIO(faster)
          svc             <- MonitorService.make[IO](repo, disp)
          rescheduleFiber <- svc.rescheduleAll.start
          _               <- streamRead.get
          _               <- svc.update(updateReq)
          _               <- releaseStream.complete(())
          _               <- rescheduleFiber.joinWithNever
          scheduled = disp.submittedActions.collect { case s: Action.ScheduleMonitor => s }
          _ <- svc.runScheduled(Users.uid, Monitors.mid, scheduled.head.generation)
        yield (scheduled, disp.submittedActions)

        result.asserting { (scheduled, actions) =>
          scheduled mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 0.seconds, 1L))
          actions must contain(Action.FetchMarketData(Users.uid, faster.currencyPairs, faster.interval, faster.candleCount))
          actions must contain(Action.ScheduleMonitor(Users.uid, Monitors.mid, 5.minutes, 2L))
        }
      }
    }

    "runScheduled" should {
      "submit assert profit action for active monitor and reschedule next generation for a full period from run time" in {
        val (repo, disp) = mocks
        when(repo.stream).thenReturn(Stream(Monitors.profit))
        when(repo.find(any[UserId], any[MonitorId])).thenReturnIO(Monitors.profit)
        when(repo.updateQueriedTimestamp(any[UserId], any[MonitorId])).thenReturn(IO.unit)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.rescheduleAll
          res <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
        yield res

        result.asserting { res =>
          verify(repo).stream
          verify(repo).find(Users.uid, Monitors.mid)
          verify(repo).updateQueriedTimestamp(Users.uid, Monitors.mid)
          verifyNoMoreInteractions(repo)
          disp.submittedActions mustBe List(
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L),
            Action.AssertProfit(Users.uid, NonEmptyList.of(Markets.gbpeur), Monitors.profit.limits),
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 3.hours, 2L)
          )
          res mustBe ()
        }
      }

      "ignore superseded generation triggers and advance generation on active trigger without double-running periodic schedules" in {
        val (repo, disp) = mocks
        val updateReq    = Monitors.updateMarketData(schedule = Schedule.Periodic(1.hour))
        val updated      = Monitors.marketData.copy(schedule = Schedule.Periodic(1.hour), lastQueriedAt = None)
        when(repo.create(any[CreateMonitor])).thenReturnIO(Monitors.marketData)
        when(repo.update(any[UpdateMonitor])).thenReturnIO(updated)
        when(repo.find(any[UserId], any[MonitorId])).thenReturnIO(updated)
        when(repo.updateQueriedTimestamp(any[UserId], any[MonitorId])).thenReturnIO(updated)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.create(Monitors.createMarketData())
          _   <- svc.update(updateReq)
          _   <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
          _   <- svc.runScheduled(Users.uid, Monitors.mid, 2L)
        yield ()

        result.asserting { _ =>
          verify(repo, times(1)).find(Users.uid, Monitors.mid)
          disp.submittedActions mustBe List(
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L),
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 0.seconds, 2L),
            Action.FetchMarketData(Users.uid, updated.currencyPairs, updated.interval, updated.candleCount),
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 1.hour, 3L)
          )
        }
      }

      "reschedule a periodic monitor with stale lastQueriedAt for a full period rather than zero delay" in {
        val (repo, disp) = mocks
        val stale        = Monitors.profit.copy(
          schedule = Schedule.Periodic(15.minutes),
          lastQueriedAt = Some(now.minusSeconds(1.hour.toSeconds))
        )
        when(repo.stream).thenReturn(Stream(stale))
        when(repo.find(Users.uid, Monitors.mid)).thenReturnIO(stale)
        when(repo.updateQueriedTimestamp(Users.uid, Monitors.mid)).thenReturn(IO.unit)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.rescheduleAll
          _   <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
        yield ()

        result.asserting { _ =>
          disp.submittedActions mustBe List(
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 0.seconds, 1L),
            Action.AssertProfit(Users.uid, NonEmptyList.of(Markets.gbpeur), stale.limits),
            Action.ScheduleMonitor(Users.uid, Monitors.mid, 15.minutes, 2L)
          )
        }
      }

      "ignore triggers for an unknown monitor generation" in {
        val (repo, disp) = mocks

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
        yield ()

        result.asserting { _ =>
          verifyNoInteractions(repo)
          disp.submittedActions mustBe empty
        }
      }

      "not submit actions or reschedule for inactive monitor" in {
        val (repo, disp) = mocks
        when(repo.stream).thenReturn(Stream(Monitors.marketData))
        when(repo.find(any[UserId], any[MonitorId])).thenReturnIO(Monitors.marketData.copy(active = false))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          _   <- svc.rescheduleAll
          res <- svc.runScheduled(Users.uid, Monitors.mid, 1L)
        yield res

        result.asserting { res =>
          verify(repo).stream
          verify(repo).find(Users.uid, Monitors.mid)
          verifyNoMoreInteractions(repo)
          disp.submittedActions mustBe List(Action.ScheduleMonitor(Users.uid, Monitors.mid, 2.hours, 1L))
          res mustBe ()
        }
      }
    }

    "triggerMonitor" should {
      "submit action without rescheduling on manual query" in {
        val (repo, disp) = mocks
        val count        = CandleCount.from(250).toOption.get
        when(repo.find(any[UserId], any[MonitorId])).thenReturnIO(Monitors.marketData.copy(candleCount = count))
        when(repo.updateQueriedTimestamp(any[UserId], any[MonitorId])).thenReturn(IO.unit)

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.triggerMonitor(Users.uid, Monitors.mid)
        yield res

        result.asserting { res =>
          verify(repo).find(Users.uid, Monitors.mid)
          verify(repo).updateQueriedTimestamp(Users.uid, Monitors.mid)
          verifyNoMoreInteractions(repo)
          disp.submittedActions mustBe List(Action.FetchMarketData(Users.uid, NonEmptyList.of(Markets.gbpeur), Interval.H1, count))
          res mustBe ()
        }
      }

      "not submit actions for inactive monitor" in {
        val (repo, disp) = mocks
        when(repo.find(any[UserId], any[MonitorId])).thenReturnIO(Monitors.marketData.copy(active = false))

        val result = for
          svc <- MonitorService.make[IO](repo, disp)
          res <- svc.triggerMonitor(Users.uid, Monitors.mid)
        yield res

        result.asserting { res =>
          verify(repo).find(Users.uid, Monitors.mid)
          verifyNoMoreInteractions(repo)
          disp.submittedActions mustBe empty
          res mustBe ()
        }
      }
    }
  }

  def mocks: (MonitorRepository[IO], MockActionDispatcher[IO]) =
    (mock[MonitorRepository[IO]], MockActionDispatcher.make[IO])
}
