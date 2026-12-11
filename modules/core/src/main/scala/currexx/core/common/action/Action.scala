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
  // `settles` names the pending order that the placement was made for when a retry made it. No other pending order is cleared by it.
  case ProcessTradeOrderPlacement(order: TradeOrderPlacement, settles: Option[Instant] = None)
  case CloseOpenOrders(uid: UserId, currencyPair: CurrencyPair)
  case CloseAllOpenOrders(uid: UserId)
  // An order the broker did not confirm: stored on the market state, then sent again by RetryPendingOrder until it is confirmed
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
