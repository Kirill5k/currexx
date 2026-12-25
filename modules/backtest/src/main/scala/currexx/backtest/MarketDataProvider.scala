package currexx.backtest

import cats.data.NonEmptyList
import cats.effect.Async
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import cats.syntax.monadError.*
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange}
import fs2.io.readClassResource
import fs2.{Stream, text}

import java.security.MessageDigest
import java.time.{DayOfWeek, Instant, OffsetDateTime, YearMonth, ZoneId, ZoneOffset}
import java.util.HexFormat

/** Oanda hourly prices for six US dollar pairs, and which dates each program may read. */
object MarketDataProvider:

  /** A half-open span of calendar months, `[from, until)`, used to carve one export into disjoint segments.
    *
    * Months rather than instants because everything downstream counts calendar months: a mid-month boundary would hand the segments either
    * side of it a stub month, scored as though it had been offered a full month's trading.
    */
  final case class DateRange(from: YearMonth, until: YearMonth) {
    val start: Instant = from.atDay(1).atStartOfDay(ZoneOffset.UTC).toInstant
    val end: Instant   = until.atDay(1).atStartOfDay(ZoneOffset.UTC).toInstant

    def last: YearMonth                     = until.minusMonths(1)
    def months: List[YearMonth]             = Iterator.iterate(from)(_.plusMonths(1)).takeWhile(_.isBefore(until)).toList
    def contains(time: Instant): Boolean    = !time.isBefore(start) && time.isBefore(end)
    def overlaps(other: DateRange): Boolean = from.isBefore(other.until) && other.from.isBefore(until)

    /** Consecutive parts of so many months each. */
    def split(partMonths: Int): List[DateRange] =
      months.grouped(partMonths).map(part => DateRange(part.head, part.last.plusMonths(1))).toList

    override def toString: String = s"$from..$last"
  }

  object DateRange {

    /** A period the way it is written and printed, by its first and its last month. */
    def inclusive(first: String, last: String): DateRange = DateRange(YearMonth.parse(first), YearMonth.parse(last).plusMonths(1))
  }

  /** One pair's chronological exports, optionally narrowed to a segment of their combined history.
    *
    * The segment travels with the path rather than being applied by the caller: a bare `List[String]` cannot express which part of a file a
    * run is entitled to, so nothing would stop a search seeing the data its champion is judged on.
    */
  final case class Dataset(filePaths: NonEmptyList[String], range: Option[DateRange]) {
    def currencyPair: CurrencyPair = currencyPairOf(filePaths.head)
    def interval: Interval         = intervalOf(filePaths.head)
    override def toString: String  = {
      val paths = filePaths.toList.mkString(" + ")
      range.fold(paths)(r => s"$paths[$r]")
    }
  }

  object Dataset {
    def apply(filePath: String, range: Option[DateRange] = None): Dataset = Dataset(NonEmptyList.one(filePath), range)
    def apply(filePaths: NonEmptyList[String]): Dataset                   = Dataset(filePaths, None)
  }

  /** Raw trading-bar availability; this metadata contains no prices, strategy results or sliding windows. */
  final case class HistoryCoverage(
      currencyPair: CurrencyPair,
      interval: Interval,
      firstBar: Instant,
      lastBar: Instant,
      perMonth: Map[YearMonth, Long]
  ) {
    def countBefore(month: YearMonth): Long = perMonth.iterator.collect { case (observed, count) if observed.isBefore(month) => count }.sum

    def countIn(range: DateRange): Long =
      perMonth.iterator.collect {
        case (month, count) if !month.isBefore(range.from) && month.isBefore(range.until) => count
      }.sum
  }

  /** The data one search is entitled to: the segments it may score against, and the one segment its finalists are ranked on.
    *
    * The two travel together because the split between them is the only thing that makes a champion's validation figure mean anything, and
    * a caller holding them as separate arguments can pass the same segments twice — a search scored on its own ranking data, then reported
    * as though it had been held out.
    *
    * The years that decide whether a finalist is kept are deliberately not here. Anything a search is handed is something it can fit.
    */
  final case class Corpus(searchFolds: List[List[Dataset]], validationFold: List[Dataset] = Nil) {
    def foldCount: Int = searchFolds.size

    /** How a round's corpus is written into its report, so the shape of a split is described where the split is defined. */
    def describe: List[String] =
      searchFolds.zipWithIndex.map { case (fold, index) =>
        s"Searched fold ${index + 1} of $foldCount, ${fold.size} dataset(s): ${fold.mkString(", ")}"
      } :+ s"Ranked finalists on ${validationFold.size} dataset(s): ${validationFold.mkString(", ")}"
  }

  /** The years that decide whether a strategy has an edge. Only the long-history test may read them: once a search has seen them, they can
    * no longer tell whether what it found was luck.
    */
  val testYears: DateRange = DateRange.inclusive("2005-01", "2021-06")

  /** What the optimiser searches. */
  val searchedYears: DateRange = DateRange.inclusive("2021-07", "2025-06")

  /** What the optimiser ranks its finalists on. The first month of that export is left out, so that it can fill the first candle window. */
  val rankingMonths: DateRange = DateRange.inclusive("2025-08", "2025-11")

  private val majorPairs = List("aud-usd", "eur-usd", "gbp-usd", "nzd-usd", "usd-cad", "usd-chf")

  /** The months held by each export. */
  private val exports: List[DateRange] = List(
    "2005-01" -> "2005-06",
    "2005-07" -> "2006-06",
    "2006-07" -> "2007-06",
    "2007-07" -> "2008-06",
    "2008-07" -> "2009-06",
    "2009-07" -> "2010-06",
    "2010-07" -> "2011-06",
    "2011-07" -> "2012-06",
    "2012-07" -> "2013-06",
    "2013-07" -> "2014-06",
    "2014-07" -> "2015-06",
    "2015-07" -> "2015-12",
    "2016-01" -> "2016-06",
    "2016-07" -> "2017-06",
    "2017-07" -> "2018-06",
    "2018-07" -> "2019-06",
    "2019-07" -> "2020-06",
    "2020-07" -> "2021-06",
    "2021-07" -> "2022-06",
    "2022-07" -> "2023-06",
    "2023-07" -> "2024-06",
    "2024-07" -> "2025-06",
    "2025-07" -> "2026-06",
    "2026-07" -> "2026-11"
  ).map(DateRange.inclusive(_, _))

  private def exportsWith(period: DateRange): List[Dataset] = {
    val dates = NonEmptyList.fromListUnsafe(exports.filter(_.overlaps(period)))
    majorPairs.map(pair => Dataset(dates.map(d => s"oanda-historic-data/$pair-1h-${d.from}-${d.last}.csv")))
  }

  /** One series per pair. Windows stay filled and positions are carried from one export to the next. The first windows are filled with the
    * candles that the first export holds from before the period.
    */
  def majors1h(period: DateRange): List[Dataset] = exportsWith(period).map(_.copy(range = Some(period)))

  /** Everything a walk-forward schedule can be cut from. */
  val majors1hHistory: List[Dataset] = exportsWith(DateRange.inclusive("2023-07", "2026-11"))

  /** What a search reads. Every fold lies within one export, whose earlier months fill its first windows. The first fold of a searched year
    * has no earlier months and opens without them.
    */
  val majors1hCorpus: Corpus = Corpus(searchedYears.split(partMonths = 4).map(majors1h), majors1h(rankingMonths))

  /** Every window of `candleCount` candles whose newest candle falls within the dataset's dates, oldest window first. */
  def read[F[_]: Async](dataset: Dataset, candleCount: CandleCount): Stream[F, MarketTimeSeriesData] =
    Stream.eval(candles[F](dataset)).flatMap(windows(dataset, _, candleCount))

  /** A dataset's traded candles in time order, from the start of its first export to the end of its dates. Candles from before those dates
    * are kept because they fill the first windows. Weekend quotes are left out.
    */
  def candles[F[_]: Async](dataset: Dataset): F[Vector[PriceRange]] =
    for
      _    <- Async[F].delay(validateDataset(dataset)).rethrow
      rows <- Stream
        .emits(dataset.filePaths.toList)
        .flatMap(readCsv[F])
        .takeWhile(candle => dataset.range.forall(range => candle.time.isBefore(range.end)))
        .compile
        .toVector
      _ <- Async[F].fromEither(validateOrder(dataset, rows))
      traded = rows.filter(candle => candle.volume > 0 && !isWeekendQuote(candle.time))
      _ <- Async[F].fromEither(validateCoverage(dataset, traded))
    yield traded

  /** Windows are built one at a time, so years of them never have to fit in memory together. */
  def windows[F[_]](dataset: Dataset, candles: Vector[PriceRange], candleCount: CandleCount): Stream[F, MarketTimeSeriesData] =
    Stream
      .range(candleCount.value - 1, candles.size)
      .filter(newest => dataset.range.forall(_.contains(candles(newest).time)))
      .map { newest =>
        // Newest candle first, as every calculation expects
        val older = List.tabulate(candleCount.value - 1)(n => candles(newest - 1 - n))
        MarketTimeSeriesData(dataset.currencyPair, dataset.interval, NonEmptyList(candles(newest), older), "csv")
      }

  /** SHA-256 of the unmodified CSV bytes, independent of parsing and selected date ranges. */
  def fingerprint[F[_]: Async](filePath: String): F[String] =
    Async[F].delay(MessageDigest.getInstance("SHA-256")).flatMap { digest =>
      readClassResource[F, MarketDataProvider.type](s"/$filePath").chunks
        .evalMap(chunk => Async[F].delay(digest.update(chunk.toArray)))
        .compile
        .drain
        .flatMap(_ => Async[F].delay(HexFormat.of().formatHex(digest.digest())))
    }

  /** How many candles each month of a history holds. */
  def inspectHistory[F[_]: Async](dataset: Dataset): F[HistoryCoverage] =
    candles[F](dataset).flatMap { traded =>
      val coverage = for
        first <- traded.headOption
        last  <- traded.lastOption
      yield HistoryCoverage(
        dataset.currencyPair,
        dataset.interval,
        first.time,
        last.time,
        traded.groupMapReduce(candle => monthOf(candle.time))(_ => 1L)(_ + _)
      )
      Async[F].fromOption(coverage, new IllegalArgumentException(s"History contains no trading bars: $dataset"))
    }

  private val newYork: ZoneId           = ZoneId.of("America/New_York")
  private val weekendQuotesEnd: Instant = Instant.parse("2014-01-01T00:00:00Z")

  /** Until 2013 Oanda also quoted between Friday and Sunday 17:00 New York, when the market is closed. Live trading no longer sees such
    * candles, and they would fill the windows with hours in which nothing happened.
    */
  private def isWeekendQuote(time: Instant): Boolean =
    time.isBefore(weekendQuotesEnd) && {
      val local = time.atZone(newYork)
      local.getDayOfWeek match {
        case DayOfWeek.FRIDAY   => local.getHour >= 17
        case DayOfWeek.SATURDAY => true
        case DayOfWeek.SUNDAY   => local.getHour < 17
        case _                  => false
      }
    }

  private def monthOf(time: Instant): YearMonth = YearMonth.from(time.atOffset(ZoneOffset.UTC))

  private def fileNameOf(filePath: String): String = filePath.substring(filePath.lastIndexOf('/') + 1)

  private def currencyPairOf(filePath: String): CurrencyPair = {
    val cpStr = fileNameOf(filePath).take(7).replaceAll("-", "").toUpperCase()
    CurrencyPair.from(cpStr).toOption.getOrElse(throw new IllegalArgumentException(s"Invalid currency pair in file path: $filePath"))
  }

  private def intervalOf(filePath: String): Interval = if (fileNameOf(filePath).contains("1h")) Interval.H1 else Interval.D1

  private def validateDataset(dataset: Dataset): Either[IllegalArgumentException, Unit] =
    if (dataset.filePaths.exists(path => currencyPairOf(path) != dataset.currencyPair))
      Left(new IllegalArgumentException(s"Dataset mixes currency pairs: $dataset"))
    else if (dataset.filePaths.exists(path => intervalOf(path) != dataset.interval))
      Left(new IllegalArgumentException(s"Dataset mixes intervals: $dataset"))
    else if (dataset.range.exists(range => !range.from.isBefore(range.until)))
      Left(new IllegalArgumentException(s"Dataset range must be nonempty and increasing: $dataset"))
    else Right(())

  private def validateOrder(dataset: Dataset, rows: Vector[PriceRange]): Either[IllegalArgumentException, Unit] =
    rows
      .zip(rows.drop(1))
      .collectFirst { case (previous, next) if !previous.time.isBefore(next.time) => next.time }
      .map(time => new IllegalArgumentException(s"Dataset timestamps must be strictly increasing: $dataset at $time"))
      .toLeft(())

  private def validateCoverage(dataset: Dataset, traded: Vector[PriceRange]): Either[IllegalArgumentException, Unit] = {
    val covered = traded.map(candle => monthOf(candle.time)).toSet
    val missing = dataset.range.toList.flatMap(_.months).filterNot(covered)
    Either.cond(
      missing.isEmpty,
      (),
      new IllegalArgumentException(s"Dataset has no trading bars in requested month(s) ${missing.mkString(", ")}: $dataset")
    )
  }

  private def readCsv[F[_]: Async](filePath: String): Stream[F, PriceRange] =
    readClassResource[F, MarketDataProvider.type](s"/$filePath")
      .through(text.utf8.decode)
      .through(text.lines)
      .drop(1)
      .filter(_.nonEmpty)
      .map { line =>
        val vals = line.split(",")
        PriceRange(
          open = vals(1).toDouble,
          high = vals(2).toDouble,
          low = vals(3).toDouble,
          close = vals(4).toDouble,
          volume = vals(5).toDouble,
          time = OffsetDateTime.parse(vals(0)).toInstant
        )
      }
