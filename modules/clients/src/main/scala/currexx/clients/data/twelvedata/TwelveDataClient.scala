package currexx.clients.data.twelvedata

import cats.data.NonEmptyList
import cats.effect.Temporal
import cats.effect.std.KeyedMutex
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.clients.data.{MarketDataClient, MarketDataHttpClient, SignalCandles}
import kirill5k.common.cats.{Cache, Clock}
import kirill5k.common.syntax.time.*
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange}
import org.typelevel.log4cats.Logger
import io.circe.Codec
import sttp.capabilities.fs2.Fs2Streams
import sttp.client4.*
import sttp.client4.circe.asJson
import sttp.client4.WebSocketStreamBackend

import java.time.temporal.ChronoUnit
import java.time.{Instant, LocalDate, ZoneOffset}
import scala.concurrent.duration.*

private[clients] trait TwelveDataClient[F[_]] extends MarketDataClient[F] with MarketDataHttpClient[F]:
  def timeSeriesData(pair: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData]

final private class LiveTwelveDataClient[F[_]](
    override protected val backend: WebSocketStreamBackend[F, Fs2Streams[F]],
    private val config: TwelveDataConfig,
    private val delayBetweenClientFailures: FiniteDuration,
    private val cache: Cache[F, TwelveDataClient.CacheKey, MarketTimeSeriesData],
    private val requestMutex: KeyedMutex[F, CurrencyPair]
)(using
    F: Temporal[F],
    logger: Logger[F],
    C: Clock[F]
) extends TwelveDataClient[F] {
  import TwelveDataClient.*

  override protected val name: String                                   = "twelve-data"
  override protected val delayBetweenConnectionFailures: FiniteDuration = 5.seconds

  override protected def isRateLimited(error: ResponseException[String]): Boolean = error match
    case ResponseException.DeserializationException(body, _, _) => body.matches(".*\"code\":( )?429.*")
    case other                                                  => super.isRateLimited(other)

  override def timeSeriesData(pair: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData] =
    for
      now            <- C.now
      timeSeriesData <- fetchTimeSeriesData(pair, interval, candleCount.value + 1, now)
      result         <- SignalCandles.prepare(timeSeriesData, interval, now, candleCount)
    yield result

  override def latestPrice(pair: CurrencyPair): F[PriceRange] =
    C.now.flatMap { now =>
      fetchTimeSeriesData(pair, Interval.M1, 1, now).map(_.prices.head)
    }

  private def fetchTimeSeriesData(pair: CurrencyPair, interval: Interval, numOfTicks: Int, now: Instant): F[MarketTimeSeriesData] =
    requestMutex.lock(pair).surround {
      cache.evalPutIfNew((pair, interval, numOfTicks))(requestTimeSeriesData(pair, interval, numOfTicks, now))
    }

  private def requestTimeSeriesData(
      pair: CurrencyPair,
      interval: Interval,
      numOfTicks: Int,
      now: Instant
  ): F[MarketTimeSeriesData] = {
    val sym = s"${pair.base}/${pair.quote}"
    val int = s"${interval.number}${if (interval.unit == "hour") "h" else interval.unit.slice(0, 3)}"
    val uri = uri"${config.baseUri}/time_series?symbol=$sym&interval=$int&apikey=${config.apiKey}&outputsize=$numOfTicks&timezone=UTC"
    dispatchMarketData(basicRequest.get(uri).response(asJson[TimeSeriesResponse]), delayBetweenClientFailures)
      .map(res => MarketTimeSeriesData(pair, interval, res.toPriceRanges(now), name))
  }

  extension (ts: TimeSeriesResponse)
    private def toPriceRanges(now: Instant): NonEmptyList[PriceRange] =
      ts.values.zipWithIndex.map((v, i) => PriceRange(v.open, v.high, v.low, v.close, 0d, v.datetime.toInstant(i, now)))

  extension (dateString: String)
    private def toInstant(i: Int, now: Instant): Instant =
      if (dateString.length == 10 && i == 0)
        val currentTime = now.atZone(ZoneOffset.UTC).toLocalTime.truncatedTo(ChronoUnit.MINUTES)
        LocalDate.parse(dateString).atTime(currentTime).toInstant(ZoneOffset.UTC)
      else if (dateString.length == 10)
        LocalDate.parse(dateString).toInstantAtStartOfDay
      else
        Instant.parse(s"${dateString.replaceFirst(" ", "T")}Z")
}

private[clients] object TwelveDataClient {

  type CacheKey = (CurrencyPair, Interval, Int)

  final case class TimeSeriesMeta(
      symbol: String,
      interval: String
  ) derives Codec.AsObject

  final case class TimeSeriesValue(
      datetime: String,
      open: Double,
      high: Double,
      low: Double,
      close: Double
  ) derives Codec.AsObject

  final case class TimeSeriesResponse(
      meta: TimeSeriesMeta,
      values: NonEmptyList[TimeSeriesValue]
  ) derives Codec.AsObject

  def make[F[_]: {Temporal, Logger, Clock}](
      config: TwelveDataConfig,
      fs2Backend: WebSocketStreamBackend[F, Fs2Streams[F]],
      delayBetweenClientFailures: FiniteDuration
  ): F[TwelveDataClient[F]] =
    Cache
      .make[F, CacheKey, MarketTimeSeriesData](3.minutes, 15.seconds)
      .flatMap(cache => make(config, fs2Backend, cache, delayBetweenClientFailures))

  def make[F[_]: {Temporal, Logger, Clock}](
      config: TwelveDataConfig,
      fs2Backend: WebSocketStreamBackend[F, Fs2Streams[F]],
      cache: Cache[F, CacheKey, MarketTimeSeriesData],
      delayBetweenClientFailures: FiniteDuration
  ): F[TwelveDataClient[F]] =
    KeyedMutex[F, CurrencyPair].map(requestMutex =>
      LiveTwelveDataClient(fs2Backend, config, delayBetweenClientFailures, cache, requestMutex)
    )
}
