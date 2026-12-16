package currexx.clients.data.oanda

import cats.data.NonEmptyList
import cats.effect.Temporal
import cats.effect.std.KeyedMutex
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.clients.data.{MarketDataClient, MarketDataHttpClient, SignalCandles}
import kirill5k.common.cats.{Cache, Clock}
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange}
import org.typelevel.log4cats.Logger
import io.circe.Codec
import sttp.capabilities.fs2.Fs2Streams
import sttp.client4.*
import sttp.client4.circe.asJson
import sttp.client4.WebSocketStreamBackend
import sttp.model.StatusCode

import java.time.Instant
import scala.concurrent.duration.*

private[clients] trait OandaDataClient[F[_]] extends MarketDataClient[F] with MarketDataHttpClient[F]:
  def timeSeriesData(pair: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData]

final private class LiveOandaDataClient[F[_]](
    override protected val backend: WebSocketStreamBackend[F, Fs2Streams[F]],
    private val config: OandaDataConfig,
    private val cache: Cache[F, OandaDataClient.CacheKey, MarketTimeSeriesData],
    private val requestMutex: KeyedMutex[F, OandaDataClient.CacheKey]
)(using
    F: Temporal[F],
    logger: Logger[F],
    C: Clock[F]
) extends OandaDataClient[F] {
  import OandaDataClient.*

  override protected val name: String                                    = "oanda-data"
  override protected val delayBetweenConnectionFailures: FiniteDuration  = 5.seconds
  override protected val additionalRetryableStatusCodes: Set[StatusCode] = Set(StatusCode.Unauthorized)

  override def timeSeriesData(pair: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData] =
    for
      now            <- C.now
      timeSeriesData <- fetchTimeSeriesData(pair, interval, candleCount.value + 1)
      result         <- SignalCandles.prepare(timeSeriesData, interval, now, candleCount)
    yield result

  // Always fetch a fresh quote rather than serving a cached candle up to 3 minutes old.
  override def latestPrice(pair: CurrencyPair): F[PriceRange] =
    requestTimeSeriesData(pair, Interval.M1, 1).map(_.prices.head)

  private def fetchTimeSeriesData(pair: CurrencyPair, interval: Interval, numOfTicks: Int): F[MarketTimeSeriesData] =
    val key: CacheKey = (pair, interval, numOfTicks)
    requestMutex.lock(key).surround {
      cache.evalPutIfNew(key)(requestTimeSeriesData(pair, interval, numOfTicks))
    }

  private def requestTimeSeriesData(
      pair: CurrencyPair,
      interval: Interval,
      numOfTicks: Int
  ): F[MarketTimeSeriesData] = {
    val instrument  = s"${pair.base}_${pair.quote}"
    val granularity = interval match
      case Interval.M1  => "M1"
      case Interval.M5  => "M5"
      case Interval.M15 => "M15"
      case Interval.M30 => "M30"
      case Interval.H1  => "H1"
      case Interval.D1  => "D"

    dispatchMarketData {
      basicRequest
        .get(uri"${config.baseUri}/v3/instruments/$instrument/candles?granularity=$granularity&count=$numOfTicks&alignmentTimezone=UTC")
        .auth
        .bearer(config.apiKey)
        .response(asJson[CandlesResponse])
    }.map(res => MarketTimeSeriesData(pair, interval, res.prices, name))
  }
}

private[clients] object OandaDataClient {

  type CacheKey = (CurrencyPair, Interval, Int)

  final case class CandleMid(
      o: String,
      h: String,
      l: String,
      c: String
  ) derives Codec.AsObject

  final case class Candle(
      complete: Boolean,
      volume: Int,
      time: String,
      mid: CandleMid
  ) derives Codec.AsObject

  final case class CandlesResponse(
      instrument: String,
      granularity: String,
      candles: NonEmptyList[Candle]
  ) derives Codec.AsObject {
    def prices: NonEmptyList[PriceRange] =
      candles.map { c =>
        PriceRange(
          open = c.mid.o.toDouble,
          high = c.mid.h.toDouble,
          low = c.mid.l.toDouble,
          close = c.mid.c.toDouble,
          volume = c.volume.toDouble,
          time = Instant.parse(c.time)
        )
      }.reverse
  }

  def make[F[_]: {Temporal, Logger, Clock}](
      config: OandaDataConfig,
      fs2Backend: WebSocketStreamBackend[F, Fs2Streams[F]]
  ): F[OandaDataClient[F]] =
    for
      cache        <- Cache.make[F, CacheKey, MarketTimeSeriesData](3.minutes, 15.seconds)
      requestMutex <- KeyedMutex[F, CacheKey]
    yield LiveOandaDataClient(fs2Backend, config, cache, requestMutex)
}
