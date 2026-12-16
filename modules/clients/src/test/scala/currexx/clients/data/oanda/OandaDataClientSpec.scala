package currexx.clients.data.oanda

import cats.effect.{Deferred, IO, Ref, Temporal}
import cats.effect.std.KeyedMutex
import cats.syntax.parallel.*
import currexx.clients.data.oanda.OandaDataClient.CacheKey
import currexx.domain.errors.AppError
import currexx.domain.market.Currency.{EUR, USD}
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange}
import kirill5k.common.sttp.test.Sttp4WordSpec
import kirill5k.common.cats.{Cache, Clock}
import org.typelevel.log4cats.Logger
import org.typelevel.log4cats.slf4j.Slf4jLogger
import sttp.capabilities.fs2.Fs2Streams
import sttp.client4.WebSocketStreamBackend
import sttp.client4.testing.ResponseStub
import sttp.model.StatusCode

import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.duration.*

class OandaDataClientSpec extends Sttp4WordSpec {

  given Logger[IO] = Slf4jLogger.getLogger[IO]

  val config = OandaDataConfig("http://oanda.com", "api-key")
  val pair   = CurrencyPair(EUR, USD)

  "An OandaDataClient" should {
    "reuse one successful fetch for overlapping requests with the same pair and interval" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T22:00:00Z"))

      val response = readJson("oanda/instruments-rud-usd-success-response.json")
      val result   = for
        started <- Deferred[IO, Unit]
        release <- Deferred[IO, Unit]
        calls   <- Ref.of[IO, Int](0)
        backend = fs2BackendStub.whenAnyRequest.thenRespondF {
          calls.update(_ + 1) >> started.complete(()) >> release.get.as(ResponseStub.adjust(response))
        }
        dataClient <- makeClient(backend)
        results    <- dataClient
          .timeSeriesData(pair, Interval.H1, CandleCount.Default)
          .start
          .bracket { first =>
            for
              _   <- started.get
              all <- List
                .fill(12)(dataClient.timeSeriesData(pair, Interval.H1, CandleCount.Default))
                .parSequence
                .start
                .bracket { waiting =>
                  for
                    _      <- IO.sleep(100.millis)
                    _      <- release.complete(())
                    head   <- first.joinWithNever
                    others <- waiting.joinWithNever
                  yield head :: others
                }(_.cancel)
            yield all
          }(_.cancel)
        count <- calls.get
      yield (results, count)

      result.timeout(5.seconds).asserting { case (results, count) =>
        results must have size 13
        results.distinct must have size 1
        results.head.prices must have size 100
        count mustBe 1
      }
    }

    List(
      (
        "retrieve the latest 100 completed candles in reverse chronological order",
        Instant.parse("2026-02-06T22:00:00Z"),
        PriceRange(1.18222, 1.18241, 1.18134, 1.18168, 1859.0, Instant.parse("2026-02-06T21:00:00Z")),
        PriceRange(1.18002, 1.18013, 1.17777, 1.17796, 9007.0, Instant.parse("2026-02-02T18:00:00Z"))
      ),
      (
        "exclude the incomplete current candle before keeping the latest 100 candles",
        Instant.parse("2026-02-06T21:03:00Z"),
        PriceRange(1.18195, 1.18229, 1.18184, 1.18222, 2336.0, Instant.parse("2026-02-06T20:00:00Z")),
        PriceRange(1.18066, 1.18125, 1.17949, 1.18000, 10070.0, Instant.parse("2026-02-02T17:00:00Z"))
      )
    ).foreach { case (description, now, expectedFirst, expectedLast) =>
      description in {
        given Clock[IO] = Clock.mock[IO](now)

        val requestParams = Map(
          "granularity"       -> "H1",
          "count"             -> "101",
          "alignmentTimezone" -> "UTC"
        )

        val testingBackend = fs2BackendStub
          .whenRequestMatchesPartial {
            case r if r.isGet && r.isGoingTo("oanda.com/v3/instruments/EUR_USD/candles") && r.hasParams(requestParams) =>
              ResponseStub.adjust(readJson("oanda/instruments-rud-usd-success-response.json"))
            case _ => throw new RuntimeException()
          }

        val result = makeClient(testingBackend).flatMap(_.timeSeriesData(pair, Interval.H1, CandleCount.Default))

        result.asserting { timeSeriesData =>
          timeSeriesData.currencyPair mustBe pair
          timeSeriesData.interval mustBe Interval.H1
          timeSeriesData.prices must have size 100
          timeSeriesData.prices.head mustBe expectedFirst
          timeSeriesData.prices.last mustBe expectedLast
          val times = timeSeriesData.prices.toList.map(_.time)
          times mustBe times.sortWith(_.isAfter(_))
        }
      }
    }

    "request one extra candle before returning the requested signal window" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T21:03:00Z"))

      val requestParams = Map(
        "granularity"       -> "H1",
        "count"             -> "81",
        "alignmentTimezone" -> "UTC"
      )
      val response = io.circe.parser
        .parse(readJson("oanda/instruments-rud-usd-success-response.json"))
        .toOption
        .get
        .hcursor
        .downField("candles")
        .withFocus(_.mapArray(_.takeRight(81)))
        .top
        .get
        .noSpaces

      val testingBackend = fs2BackendStub
        .whenRequestMatchesPartial {
          case r if r.isGet && r.isGoingTo("oanda.com/v3/instruments/EUR_USD/candles") && r.hasParams(requestParams) =>
            ResponseStub.adjust(response)
          case _ => throw new RuntimeException()
        }

      val result = makeClient(testingBackend).flatMap(_.timeSeriesData(pair, Interval.H1, CandleCount.from(80).toOption.get))

      result.asserting { timeSeriesData =>
        timeSeriesData.prices must have size 80
        timeSeriesData.prices.head mustBe PriceRange(1.18195, 1.18229, 1.18184, 1.18222, 2336.0, Instant.parse("2026-02-06T20:00:00Z"))
        timeSeriesData.prices.last mustBe PriceRange(1.17966, 1.18068, 1.17926, 1.17961, 8804.0, Instant.parse("2026-02-03T13:00:00Z"))
      }
    }

    "cache different candle counts separately and reuse matching windows" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T21:03:00Z"))

      def response(count: Int): String = io.circe.parser
        .parse(readJson("oanda/instruments-rud-usd-success-response.json"))
        .toOption
        .get
        .hcursor
        .downField("candles")
        .withFocus(_.mapArray(_.takeRight(count)))
        .top
        .get
        .noSpaces

      val result = for
        calls <- Ref.of[IO, Int](0)
        backend = fs2BackendStub
          .whenRequestMatches(_.hasParams(Map("count" -> "81")))
          .thenRespondF(calls.update(_ + 1).as(ResponseStub.adjust(response(81))))
          .whenRequestMatches(_.hasParams(Map("count" -> "126")))
          .thenRespondF(calls.update(_ + 1).as(ResponseStub.adjust(response(126))))
        client <- makeClient(backend)
        small  <- client.timeSeriesData(pair, Interval.H1, CandleCount.from(80).toOption.get)
        large  <- client.timeSeriesData(pair, Interval.H1, CandleCount.from(125).toOption.get)
        cached <- client.timeSeriesData(pair, Interval.H1, CandleCount.from(80).toOption.get)
        count  <- calls.get
      yield (small, large, cached, count)

      result.asserting { case (small, large, cached, count) =>
        small.prices must have size 80
        large.prices must have size 125
        cached mustBe small
        count mustBe 2
      }
    }

    "retry unauthorized responses and cache the successful response" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T22:00:00Z"))

      val requests       = AtomicInteger(0)
      val response       = readJson("oanda/instruments-rud-usd-success-response.json")
      val testingBackend = fs2BackendStub.whenAnyRequest.thenRespond {
        if requests.incrementAndGet() == 1 then ResponseStub.adjust("Unauthorized", StatusCode.Unauthorized)
        else ResponseStub.adjust(response)
      }

      val result = for
        client <- makeClient(testingBackend)
        res    <- client.timeSeriesData(pair, Interval.H1, CandleCount.Default)
        cached <- client.timeSeriesData(pair, Interval.H1, CandleCount.Default)
      yield (res, cached)

      result.asserting { case (timeSeriesData, cached) =>
        timeSeriesData.currencyPair mustBe pair
        timeSeriesData.interval mustBe Interval.H1
        timeSeriesData.prices must have size 100
        cached mustBe timeSeriesData
        requests.get mustBe 2
      }
    }

    "fail after exhausting unauthorized retries" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T22:00:00Z"))

      val requests       = AtomicInteger(0)
      val testingBackend = fs2BackendStub.whenAnyRequest.thenRespond {
        requests.incrementAndGet()
        ResponseStub.adjust("Unauthorized", StatusCode.Unauthorized)
      }

      val result = makeClient(testingBackend).flatMap(_.timeSeriesData(pair, Interval.H1, CandleCount.Default).attempt)

      result.asserting { res =>
        res mustBe Left(AppError.AccessDenied("oanda-data authentication has expired or is invalid"))
        requests.get mustBe 7
      }
    }

    "fail immediately on forbidden responses" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T22:00:00Z"))

      val requests       = AtomicInteger(0)
      val testingBackend = fs2BackendStub.whenAnyRequest.thenRespond {
        requests.incrementAndGet()
        ResponseStub.adjust("Forbidden", StatusCode.Forbidden)
      }

      val result = makeClient(testingBackend).flatMap(_.timeSeriesData(pair, Interval.H1, CandleCount.Default).attempt)

      result.asserting { res =>
        res mustBe Left(AppError.AccessDenied("oanda-data authentication has expired or is invalid"))
        requests.get mustBe 1
      }
    }

    "retry an unauthorized response when retrieving the latest price" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T22:00:00Z"))

      val requests       = AtomicInteger(0)
      val response       = readJson("oanda/instruments-rud-usd-success-response.json")
      val testingBackend = fs2BackendStub.whenAnyRequest.thenRespond {
        if requests.incrementAndGet() == 1 then ResponseStub.adjust("Unauthorized", StatusCode.Unauthorized)
        else ResponseStub.adjust(response)
      }

      val result = makeClient(testingBackend).flatMap(_.latestPrice(pair))

      result.asserting { price =>
        price mustBe PriceRange(1.18222, 1.18241, 1.18134, 1.18168, 1859.0, Instant.parse("2026-02-06T21:00:00Z"))
        requests.get mustBe 2
      }
    }

    "retrieve the current quote without filtering an incomplete candle" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T21:00:30Z"))

      val requestParams = Map(
        "granularity"       -> "M1",
        "count"             -> "1",
        "alignmentTimezone" -> "UTC"
      )
      val response = """{
        "instrument": "EUR_USD",
        "granularity": "M1",
        "candles": [{
          "complete": false,
          "volume": 10,
          "time": "2026-02-06T21:00:00Z",
          "mid": {"o": "1.18222", "h": "1.18241", "l": "1.18134", "c": "1.18168"}
        }]
      }"""

      val testingBackend = fs2BackendStub
        .whenRequestMatchesPartial {
          case r if r.isGet && r.isGoingTo("oanda.com/v3/instruments/EUR_USD/candles") && r.hasParams(requestParams) =>
            ResponseStub.adjust(response)
          case _ => throw new RuntimeException()
        }

      val result = makeClient(testingBackend).flatMap(_.latestPrice(pair))

      result.asserting { price =>
        price mustBe PriceRange(1.18222, 1.18241, 1.18134, 1.18168, 10.0, Instant.parse("2026-02-06T21:00:00Z"))
      }
    }

    "fetch fresh quotes on consecutive latestPrice calls without serving cached values" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T21:00:30Z"))

      val calls                        = AtomicInteger(0)
      def quote(close: String): String = s"""{
        "instrument": "EUR_USD",
        "granularity": "M1",
        "candles": [{
          "complete": false,
          "volume": 10,
          "time": "2026-02-06T21:00:00Z",
          "mid": {"o": "1.18222", "h": "1.18241", "l": "1.18134", "c": "$close"}
        }]
      }"""

      val testingBackend = fs2BackendStub.whenAnyRequest.thenRespond {
        val n = calls.incrementAndGet()
        ResponseStub.adjust(quote(if n == 1 then "1.18168" else "1.18210"))
      }

      val result = for
        client <- makeClient(testingBackend)
        first  <- client.latestPrice(pair)
        second <- client.latestPrice(pair)
      yield (first, second)

      result.asserting { case (first, second) =>
        first.close mustBe 1.18168
        second.close mustBe 1.18210
        calls.get mustBe 2
      }
    }

    "fail immediately on non-retryable HTTP client errors without looping" in {
      given Clock[IO] = Clock.mock[IO](Instant.parse("2026-02-06T22:00:00Z"))

      val requests       = AtomicInteger(0)
      val testingBackend = fs2BackendStub.whenAnyRequest.thenRespond {
        requests.incrementAndGet()
        ResponseStub.adjust("Bad Request", StatusCode.BadRequest)
      }

      val result = makeClient(testingBackend).flatMap(_.timeSeriesData(pair, Interval.H1, CandleCount.Default).attempt)

      result.timeout(2.seconds).asserting { res =>
        res mustBe Left(AppError.MarketDataUnavailable("oanda-data", "HTTP 400: Bad Request"))
        requests.get mustBe 1
      }
    }
  }

  private def makeClient(
      backend: WebSocketStreamBackend[IO, Fs2Streams[IO]],
      clientConfig: OandaDataConfig = config
  )(using marketClock: Clock[IO]): IO[OandaDataClient[IO]] =
    for
      // Cache expiry uses real time; the scenario clock controls candle completion.
      cache        <- Cache.make[IO, CacheKey, MarketTimeSeriesData](3.minutes, 15.seconds)(using Temporal[IO], Clock.make[IO])
      requestMutex <- KeyedMutex[IO, CacheKey]
    yield LiveOandaDataClient[IO](backend, clientConfig, cache, requestMutex)
}
