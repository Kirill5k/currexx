package currexx.core.monitor

import cats.effect.{Ref, Temporal}
import cats.effect.std.KeyedMutex
import cats.syntax.flatMap.*
import cats.syntax.foldable.*
import cats.syntax.functor.*
import currexx.core.common.action.{Action, ActionDispatcher}
import currexx.core.monitor.db.MonitorRepository
import kirill5k.common.cats.Clock
import currexx.domain.user.UserId
import fs2.Stream

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

trait MonitorService[F[_]]:
  def rescheduleAll: F[Unit]
  def create(cm: CreateMonitor): F[MonitorId]
  def update(mon: UpdateMonitor): F[Unit]
  def getAll(uid: UserId): F[List[Monitor]]
  def get(uid: UserId, id: MonitorId): F[Monitor]
  def delete(uid: UserId, id: MonitorId): F[Unit]
  def pause(uid: UserId, id: MonitorId): F[Unit]
  def resume(uid: UserId, id: MonitorId): F[Unit]
  def triggerMonitor(uid: UserId, id: MonitorId): F[Unit]
  def runScheduled(uid: UserId, id: MonitorId, generation: Long): F[Unit]

final private class LiveMonitorService[F[_]](
    private val repository: MonitorRepository[F],
    private val actionDispatcher: ActionDispatcher[F],
    private val generations: Ref[F, Map[MonitorId, Long]],
    private val locks: KeyedMutex[F, MonitorId]
)(using
    F: Temporal[F],
    clock: Clock[F]
) extends MonitorService[F] {
  private def withMonitorLock[A](id: MonitorId)(fa: F[A]): F[A] =
    locks.lock(id).surround(fa)

  override def getAll(uid: UserId): F[List[Monitor]] =
    repository.getAll(uid)
  override def get(uid: UserId, id: MonitorId): F[Monitor] =
    repository.find(uid, id)
  override def delete(uid: UserId, id: MonitorId): F[Unit] =
    withMonitorLock(id)(repository.delete(uid, id) >> bumpGeneration(id).void)
  override def pause(uid: UserId, id: MonitorId): F[Unit] =
    withMonitorLock(id)(repository.activate(uid, id, false) >> bumpGeneration(id).void)
  override def resume(uid: UserId, id: MonitorId): F[Unit] =
    withMonitorLock(id)(repository.activate(uid, id, true).flatMap(scheduleMonitor))

  override def update(mon: UpdateMonitor): F[Unit] =
    withMonitorLock(mon.id) {
      repository
        .update(mon)
        .flatMap(updated => if updated.active then scheduleMonitor(updated) else bumpGeneration(updated.id).void)
    }

  override def create(cm: CreateMonitor): F[MonitorId] =
    repository.create(cm).flatTap(mon => withMonitorLock(mon.id)(scheduleMonitor(mon))).map(_.id)

  override def triggerMonitor(uid: UserId, id: MonitorId): F[Unit] =
    get(uid, id).flatMap(mon => F.whenA(mon.active)(executeMonitor(uid, mon)))

  override def runScheduled(uid: UserId, id: MonitorId, generation: Long): F[Unit] =
    for
      current <- generations.get.map(_.get(id))
      _       <- F.whenA(current.contains(generation)) {
        for
          mon <- get(uid, id)
          _   <- F.whenA(mon.active)(executeMonitor(uid, mon) >> rescheduleIfCurrent(generation, mon))
        yield ()
      }
    yield ()

  private def executeMonitor(uid: UserId, mon: Monitor): F[Unit] =
    repository.updateQueriedTimestamp(uid, mon.id) >> (mon match
      case md: Monitor.MarketData =>
        actionDispatcher.dispatch(Action.FetchMarketData(uid, mon.currencyPairs, md.interval, md.candleCount))
      case p: Monitor.Profit =>
        actionDispatcher.dispatch(Action.AssertProfit(uid, mon.currencyPairs, p.limits)))

  override def rescheduleAll: F[Unit] =
    clock.now.flatMap { now =>
      repository.stream
        .filter(_.active)
        .map(mon => withMonitorLock(mon.id)(scheduleIfUnscheduled(now)(mon)))
        .map(Stream.eval)
        .parJoinUnbounded
        .compile
        .drain
    }

  private def scheduleIfUnscheduled(now: Instant)(mon: Monitor): F[Unit] =
    generations
      .modify { map =>
        if map.contains(mon.id) then (map, None)
        else (map.updated(mon.id, 1L), Some(1L))
      }
      .flatMap(_.traverse_(dispatchSchedule(mon, mon.durationBetweenNextQuery(now), _)))

  private def bumpGeneration(id: MonitorId): F[Long] =
    generations.modify { map =>
      val next = map.getOrElse(id, 0L) + 1L
      (map.updated(id, next), next)
    }

  private def rescheduleIfCurrent(expected: Long, mon: Monitor): F[Unit] =
    generations
      .modify { map =>
        if map.get(mon.id).contains(expected) then
          val next = expected + 1L
          (map.updated(mon.id, next), Some(next))
        else (map, None)
      }
      .flatMap(_.traverse_(gen => clock.now.flatMap(now => dispatchSchedule(mon, mon.delayAfterRun(now), gen))))

  private def scheduleMonitor(mon: Monitor): F[Unit] =
    clock.now.flatMap(scheduleMonitorAt(_)(mon))

  private def scheduleMonitorAt(now: Instant)(mon: Monitor): F[Unit] =
    bumpGeneration(mon.id).flatMap(dispatchSchedule(mon, mon.durationBetweenNextQuery(now), _))

  private def dispatchSchedule(mon: Monitor, delay: FiniteDuration, generation: Long): F[Unit] =
    actionDispatcher.dispatch(Action.ScheduleMonitor(mon.userId, mon.id, delay, generation))
}

object MonitorService:
  def make[F[_]: {Temporal, Clock}](
      repository: MonitorRepository[F],
      actionDispatcher: ActionDispatcher[F]
  ): F[MonitorService[F]] =
    for
      generations <- Ref.of[F, Map[MonitorId, Long]](Map.empty)
      locks       <- KeyedMutex[F, MonitorId]
    yield LiveMonitorService(repository, actionDispatcher, generations, locks)
