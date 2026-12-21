package currexx.core.fixtures

import cats.effect.{Deferred, IO, Ref}
import currexx.core.market.MarketState
import currexx.core.market.db.MarketStateRepository
import currexx.domain.market.CurrencyPair
import currexx.domain.user.UserId
import kirill5k.common.cats.Clock

object InMemoryMarketStateRepository:
  def from(store: Ref[IO, Map[(UserId, CurrencyPair), MarketState]])(using clock: Clock[IO]): MarketStateRepository[IO] =
    new MarketStateRepository[IO]:
      override def save(state: MarketState): IO[Option[MarketState]] =
        clock.now.flatMap { now =>
          store.modify { map =>
            val key = (state.userId, state.currencyPair)
            val ok  = map.get(key).forall(_.version == state.version)
            if ok then
              val saved = state.copy(lastUpdatedAt = now, version = Some(state.version.getOrElse(0L) + 1L))
              (map.updated(key, saved), Some(saved))
            else (map, None)
          }
        }
      override def getAll(uid: UserId): IO[List[MarketState]]                   = store.get.map(_.values.filter(_.userId == uid).toList)
      override def findAllWithPendingOrder: IO[List[MarketState]]               = store.get.map(_.values.filter(_.pendingOrder.isDefined).toList)
      override def deleteAll(uid: UserId): IO[Unit]                             = store.update(_.filterNot(_._1._1 == uid))
      override def delete(uid: UserId, cp: CurrencyPair): IO[Unit]              = store.update(_ - ((uid, cp)))
      override def find(uid: UserId, cp: CurrencyPair): IO[Option[MarketState]] = store.get.map(_.get((uid, cp)))

  def make(initial: MarketState*)(using Clock[IO]): IO[(Ref[IO, Map[(UserId, CurrencyPair), MarketState]], MarketStateRepository[IO])] =
    Ref.of[IO, Map[(UserId, CurrencyPair), MarketState]](initial.map(s => (s.userId, s.currencyPair) -> s).toMap).map { store =>
      store -> from(store)
    }

  def failingSave(delegate: MarketStateRepository[IO], fail: Ref[IO, Boolean]): MarketStateRepository[IO] =
    new MarketStateRepository[IO]:
      override def save(state: MarketState): IO[Option[MarketState]] =
        fail.get.flatMap(f => if f then IO.raiseError(new RuntimeException("database is unreachable")) else delegate.save(state))
      export delegate.{delete, deleteAll, find, findAllWithPendingOrder, getAll}

  def suspendedFindPending(
      delegate: MarketStateRepository[IO],
      entered: Deferred[IO, Unit],
      release: Deferred[IO, Unit]
  ): MarketStateRepository[IO] =
    new MarketStateRepository[IO]:
      export delegate.{delete, deleteAll, find, getAll, save}
      override def findAllWithPendingOrder: IO[List[MarketState]] =
        delegate.findAllWithPendingOrder.flatTap(_ => entered.complete(()) *> release.get)
