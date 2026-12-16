package currexx.clients.data

import cats.effect.Temporal
import cats.syntax.applicative.*
import cats.syntax.applicativeError.*
import currexx.clients.data.twelvedata.TwelveDataClient
import currexx.clients.data.oanda.OandaDataClient
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange}

import scala.concurrent.duration.*

trait MarketDataClient[F[_]]:
  def timeSeriesData(currencyPair: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData]
  def latestPrice(currencyPair: CurrencyPair): F[PriceRange]

final private class LiveMarketDataClient[F[_]](
    private val twelveDataClient: TwelveDataClient[F],
    private val oandaDataClient: OandaDataClient[F],
    private val primaryQuoteTimeout: FiniteDuration
)(using F: Temporal[F])
    extends MarketDataClient[F] {
  def latestPrice(cp: CurrencyPair): F[PriceRange] =
    F.timeout(oandaDataClient.latestPrice(cp), primaryQuoteTimeout)
      .handleErrorWith(_ => twelveDataClient.latestPrice(cp))

  def timeSeriesData(cp: CurrencyPair, interval: Interval, candleCount: CandleCount): F[MarketTimeSeriesData] =
    oandaDataClient
      .timeSeriesData(cp, interval, candleCount)
      .handleErrorWith(_ => twelveDataClient.timeSeriesData(cp, interval, candleCount))
}

object MarketDataClient:
  def make[F[_]: Temporal](
      twelveDataClient: TwelveDataClient[F],
      oandaDataClient: OandaDataClient[F],
      primaryQuoteTimeout: FiniteDuration = 5.seconds
  ): F[MarketDataClient[F]] =
    LiveMarketDataClient[F](twelveDataClient, oandaDataClient, primaryQuoteTimeout).pure[F]
