package currexx.core.signal

import currexx.domain.user.UserId
import currexx.domain.market.{CurrencyPair, Interval}
import currexx.domain.signal.{Condition, Indicator}
import io.circe.Codec

import java.time.Instant

/** What a stored signal was read from: the market-data feed, the number of candles in the window, and the configuration revision.
  *
  * It is recorded with the signal when the signal is saved, and is not part of the signal that is processed or returned.
  */
final case class SignalOrigin(
    feed: String,
    candleCount: Int,
    configRevision: Long
) derives Codec.AsObject

final case class Signal(
    userId: UserId,
    currencyPair: CurrencyPair,
    interval: Interval,
    condition: Condition,
    triggeredBy: Indicator,
    time: Instant
) derives Codec.AsObject
