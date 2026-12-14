package currexx.core.common.action

import cats.data.NonEmptyList
import currexx.core.signal.SignalBatch
import currexx.core.monitor.MonitorId
import currexx.core.trade.{PendingOrder, TradeOrderPlacement}
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData}
import currexx.domain.monitor.Limits
import currexx.domain.user.UserId

import java.time.Instant
import scala.concurrent.duration.FiniteDuration

enum Action:
  case RescheduleAllMonitors
  case ScheduleMonitor(uid: UserId, mid: MonitorId, period: FiniteDuration)
  case FetchMarketData(uid: UserId, cps: NonEmptyList[CurrencyPair], interval: Interval, candleCount: CandleCount)
  case AssertProfit(uid: UserId, cps: NonEmptyList[CurrencyPair], limits: Limits)
  case ProcessMarketData(uid: UserId, data: MarketTimeSeriesData)
  case ProcessSignals(uid: UserId, currencyPair: CurrencyPair, batch: SignalBatch)
  case ProcessMarketStateUpdate(uid: UserId, currencyPair: CurrencyPair)
  // A partially completed flip applies its exit and stores only the remaining entry in the same write.
  case ProcessTradeOrderPlacement(
      order: TradeOrderPlacement,
      pendingOrderId: Option[Instant] = None,
      remainingEntry: Option[PendingOrder] = None
  )
  case CloseOpenOrders(uid: UserId, currencyPair: CurrencyPair)
  case CloseAllOpenOrders(uid: UserId)
  case StorePendingOrder(uid: UserId, currencyPair: CurrencyPair, order: PendingOrder)
  // `requestedAt` names the stored order these retries belong to; they stop once the state holds another order or none
  case RetryPendingOrder(uid: UserId, currencyPair: CurrencyPair, requestedAt: Instant, attempt: Int)
  // Removes a stored order that will not be sent again and that no placement settles
  case DiscardPendingOrder(uid: UserId, currencyPair: CurrencyPair, requestedAt: Instant)
  // Dispatches ResumePendingOrder for every order that was stored when the application stopped
  case ResumePendingOrders
  case ResumePendingOrder(uid: UserId, currencyPair: CurrencyPair, requestedAt: Instant)
  case SetupNewUser(uid: UserId)
  case Retried(action: Action, attempt: Int)

  // Placement payloads carry broker credentials. Never interpolate a whole action into the logs.
  def logName: String =
    def pair(uid: UserId, cp: CurrencyPair): String                 = s"$productPrefix($uid/$cp)"
    def batch(uid: UserId, cps: NonEmptyList[CurrencyPair]): String = s"$productPrefix($uid/${cps.toList.mkString("[", ",", "]")})"

    this match
      case RescheduleAllMonitors | ResumePendingOrders => productPrefix
      case ScheduleMonitor(uid, mid, _)                => s"$productPrefix($uid/$mid)"
      case FetchMarketData(uid, cps, _, _)             => batch(uid, cps)
      case AssertProfit(uid, cps, _)                   => batch(uid, cps)
      case ProcessMarketData(uid, data)                => pair(uid, data.currencyPair)
      case ProcessSignals(uid, cp, _)                  => pair(uid, cp)
      case ProcessMarketStateUpdate(uid, cp)           => pair(uid, cp)
      case ProcessTradeOrderPlacement(top, _, _)       => pair(top.userId, top.order.currencyPair)
      case CloseOpenOrders(uid, cp)                    => pair(uid, cp)
      case CloseAllOpenOrders(uid)                     => s"$productPrefix($uid)"
      case StorePendingOrder(uid, cp, _)               => pair(uid, cp)
      case RetryPendingOrder(uid, cp, _, _)            => pair(uid, cp)
      case DiscardPendingOrder(uid, cp, _)             => pair(uid, cp)
      case ResumePendingOrder(uid, cp, _)              => pair(uid, cp)
      case SetupNewUser(uid)                           => s"$productPrefix($uid)"
      case Retried(action, _)                          => action.logName
