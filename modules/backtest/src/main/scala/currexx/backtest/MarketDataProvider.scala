package currexx.backtest

import cats.data.NonEmptyList
import cats.effect.{Async, Ref}
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import currexx.domain.market.{CandleCount, CurrencyPair, Interval, MarketTimeSeriesData, PriceRange}
import fs2.io.readClassResource
import fs2.{Pipe, Stream, text}

import java.time.format.DateTimeFormatter
import java.time.{Instant, OffsetDateTime, YearMonth, ZoneOffset, ZonedDateTime}
import java.security.MessageDigest
import java.util.HexFormat

final class MarketDataProvider(provider: DataProvider):
  import MarketDataProvider.{Corpus, Dataset, DateRange, majorPairs}

  val name: String       = provider.name
  val segmentMonths: Int = 4

  private def datasetsFor(suffix: String): List[Dataset] =
    majorPairs.map(pair => Dataset(provider.filePath(pair, suffix)))

  val majors1h_202307_202406: List[Dataset]         = datasetsFor(provider.july2023)
  val majors1h_202407_202506: List[Dataset]         = datasetsFor(provider.july2024)
  val majors1h_202507_202606: List[Dataset]         = datasetsFor(provider.july2025)
  val majors1h_202607_202611: Option[List[Dataset]] = provider.july2026.map(datasetsFor)

  private def continuous(suffixes: NonEmptyList[String]): List[Dataset] =
    majorPairs.map(pair => Dataset(suffixes.map(suffix => provider.filePath(pair, suffix))))

  /** The original search dates as one chronological series per pair. The candle window stays filled and an open position is carried across
    * the boundary between the two annual exports, so the 24 months run as one account would have traded them.
    */
  val majors1hSearched: List[Dataset] = continuous(NonEmptyList.of(provider.july2023, provider.july2024))

  /** One chronological series per pair, with prior bars available to warm up a selected range. */
  val majors1hHistory: List[Dataset] =
    continuous(NonEmptyList(provider.july2023, List(provider.july2024, provider.july2025) ++ provider.july2026))

  private def within(datasets: List[Dataset], range: DateRange): List[Dataset] =
    datasets.map(_.copy(range = Some(range)))

  /** Start each search year with its own export so later folds can warm up on preceding bars from that year. */
  private def segmentsOf(datasets: List[Dataset], from: YearMonth, until: YearMonth): List[List[Dataset]] =
    Iterator
      .iterate(from)(_.plusMonths(segmentMonths))
      .takeWhile(start => !start.plusMonths(segmentMonths).isAfter(until))
      .map(start => within(datasets, DateRange(start, start.plusMonths(segmentMonths))))
      .toList

  val majors1hSearchFolds: List[List[Dataset]] =
    segmentsOf(majors1h_202307_202406, YearMonth.of(2023, 7), YearMonth.of(2024, 7)) :::
      segmentsOf(majors1h_202407_202506, YearMonth.of(2024, 7), YearMonth.of(2025, 7))

  /** The four months used to rank finalists, with July 2025 available for warm-up. */
  val majors1hValidationFold: List[Dataset] = {
    val start = YearMonth.of(2025, 8)
    within(majors1h_202507_202606, DateRange(start, start.plusMonths(segmentMonths)))
  }

  val majors1hCorpus: Corpus = Corpus(majors1hSearchFolds, majors1hValidationFold)

  /** Evaluation dates later reused for s10_v2 development. */
  val majors1h_202512_202606: List[Dataset] =
    within(majors1h_202507_202606, DateRange(YearMonth.of(2025, 12), YearMonth.of(2026, 7)))

object MarketDataProvider:

  /** A half-open span of calendar months, `[from, until)`, used to carve one export into disjoint segments.
    *
    * Months rather than instants because everything downstream counts calendar months: a mid-month boundary would hand the segments either
    * side of it a stub month, scored as though it had been offered a full month's trading.
    */
  final case class DateRange(from: YearMonth, until: YearMonth) {
    private val fromTime  = from.atDay(1).atStartOfDay(ZoneOffset.UTC).toInstant
    private val untilTime = until.atDay(1).atStartOfDay(ZoneOffset.UTC).toInstant

    def contains(time: Instant): Boolean = !time.isBefore(fromTime) && time.isBefore(untilTime)
    override def toString: String        = s"$from..${until.minusMonths(1)}"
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
    def apply(filePath: String, range: Option[DateRange] = None): Dataset =
      new Dataset(NonEmptyList.one(filePath), range)

    def apply(filePaths: NonEmptyList[String]): Dataset = new Dataset(filePaths, None)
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
    * The holdout is deliberately not here. Anything a search is handed is something a search can read, and the holdout is only worth having
    * for as long as nothing has selected against it.
    */
  final case class Corpus(searchFolds: List[List[Dataset]], validationFold: List[Dataset] = Nil) {
    def foldCount: Int = searchFolds.size

    /** How a round's corpus is written into its report, so the shape of a split is described where the split is defined. */
    def describe: List[String] =
      searchFolds.zipWithIndex.map { case (fold, index) =>
        s"Searched fold ${index + 1} of $foldCount, ${fold.size} dataset(s): ${fold.mkString(", ")}"
      } :+ s"Ranked finalists on ${validationFold.size} dataset(s): ${validationFold.mkString(", ")}"
  }

  private val majorPairs = List("aud-usd", "eur-usd", "gbp-usd", "nzd-usd", "usd-cad", "usd-chf")

  lazy val dukascopy: MarketDataProvider = new MarketDataProvider(DataProvider.Dukascopy)
  lazy val oanda: MarketDataProvider     = new MarketDataProvider(DataProvider.Oanda)

  /** `Legacy` uses UK local timestamps, zero-volume padding for closed hours, and volumes in millions of base-currency units. `Utc` uses
    * ISO-8601 timestamps and raw volume, recorded as whole base-currency units in the previous exports and price counts in Oanda exports.
    */
  private enum CsvFormat:
    case Legacy, Utc

  private def csvFormatOf(dateTimeStr: String): CsvFormat =
    if (dateTimeStr.contains(' ')) CsvFormat.Legacy else CsvFormat.Utc

  private val legacyFormatter = DateTimeFormatter.ofPattern("dd.MM.yyyy HH:mm:ss.SSSXXX")

  // Keep the scale used by legacy volumes. Scaling Oanda price counts by the same constant preserves volume ratios.
  private val utcVolumeToLegacyScale = 1_000_000.0

  final private case class ReadProgress(months: Set[YearMonth] = Set.empty, reachedCutoff: Boolean = false) {
    def observe(price: PriceRange): ReadProgress = copy(months = months + monthOf(price.time))
  }

  def read[F[_]: Async](dataset: Dataset, candleCount: CandleCount): Stream[F, MarketTimeSeriesData] =
    Stream.eval(Ref.of[F, ReadProgress](ReadProgress())).flatMap { progress =>
      val prices = rawPrices[F](dataset)
        .through(beforePeriodEnd(dataset, progress))
        .through(orderedTradingPrices(dataset))
        .evalTap(price => progress.update(_.observe(price)))
      val checkCoverage = Stream.eval(progress.get).map(state => validateCoverage(dataset, state.months)).rethrow.drain

      (prices ++ checkCoverage).through(priceWindows(dataset, progress, candleCount))
    }

  private def rawPrices[F[_]: Async](dataset: Dataset): Stream[F, PriceRange] =
    Stream
      .eval(Async[F].delay(validateDataset(dataset)))
      .rethrow
      .flatMap(_ => Stream.emits(dataset.filePaths.toList).flatMap(readPrices[F]))

  private def beforePeriodEnd[F[_]: Async](dataset: Dataset, progress: Ref[F, ReadProgress]): Pipe[F, PriceRange, PriceRange] =
    val end = dataset.range.map(_.until.atDay(1).atStartOfDay(ZoneOffset.UTC).toInstant)
    _.evalMap { price =>
      if (end.forall(price.time.isBefore)) Async[F].pure(Option(price))
      else progress.update(_.copy(reachedCutoff = true)).as(Option.empty[PriceRange])
    }.unNoneTerminate

  private def orderedTradingPrices[F[_]: Async](dataset: Dataset): Pipe[F, PriceRange, PriceRange] =
    _.zipWithPrevious
      .map { case (previous, price) =>
        Either.cond(
          previous.forall(_.time.isBefore(price.time)),
          price,
          new IllegalArgumentException(s"Dataset timestamps must be strictly increasing: $dataset at ${price.time}")
        )
      }
      .rethrow
      .filter(_.volume > 0)

  private def priceWindows[F[_]: Async](
      dataset: Dataset,
      progress: Ref[F, ReadProgress],
      candleCount: CandleCount
  ): Pipe[F, PriceRange, MarketTimeSeriesData] =
    _.sliding(candleCount.value)
      // Preserve short exports, but do not invent a partial window when a date cutoff interrupts warm-up.
      .evalFilter(prices => if (prices.size == candleCount.value) Async[F].pure(true) else progress.get.map(!_.reachedCutoff))
      .map(_.toNel.map(prices => MarketTimeSeriesData(dataset.currencyPair, dataset.interval, prices.reverse, "csv")))
      .unNone
      .filter(data => dataset.range.forall(_.contains(data.latestTime)))

  /** SHA-256 of the unmodified CSV bytes, independent of parsing and selected date ranges. */
  def fingerprint[F[_]: Async](filePath: String): F[String] =
    Async[F].delay(MessageDigest.getInstance("SHA-256")).flatMap { digest =>
      readClassResource[F, MarketDataProvider.type](s"/$filePath").chunks
        .evalMap(chunk => Async[F].delay(digest.update(chunk.toArray)))
        .compile
        .drain
        .flatMap(_ => Async[F].delay(HexFormat.of().formatHex(digest.digest())))
    }

  /** Inspect the unranged history supplied by preflight. Only timestamps and positive-volume bar counts are retained. */
  def inspectHistory[F[_]: Async](dataset: Dataset): F[HistoryCoverage] =
    rawPrices[F](dataset)
      .through(orderedTradingPrices(dataset))
      .compile
      .fold(Option.empty[HistoryCoverage])((coverage, price) => Some(recordCoverage(dataset, coverage, price.time)))
      .flatMap(coverage => Async[F].fromOption(coverage, new IllegalArgumentException(s"History contains no trading bars: $dataset")))

  private def recordCoverage(dataset: Dataset, coverage: Option[HistoryCoverage], time: Instant): HistoryCoverage =
    val month = monthOf(time)
    coverage match
      case None           => HistoryCoverage(dataset.currencyPair, dataset.interval, time, time, Map(month -> 1L))
      case Some(previous) =>
        previous.copy(lastBar = time, perMonth = previous.perMonth.updated(month, previous.perMonth.getOrElse(month, 0L) + 1L))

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

  private def validateCoverage(dataset: Dataset, observedMonths: Set[YearMonth]): Either[IllegalArgumentException, Unit] =
    val missing = dataset.range.toList.flatMap { range =>
      Iterator.iterate(range.from)(_.plusMonths(1)).takeWhile(_.isBefore(range.until)).filterNot(observedMonths).toList
    }
    Either.cond(
      missing.isEmpty,
      (),
      new IllegalArgumentException(s"Dataset has no trading bars in requested month(s) ${missing.mkString(", ")}: $dataset")
    )

  private def readPrices[F[_]: Async](filePath: String): Stream[F, PriceRange] =
    readClassResource[F, MarketDataProvider.type](s"/$filePath")
      .through(text.utf8.decode)
      .through(text.lines)
      .drop(1)
      .filter(_.nonEmpty)
      .map { line =>
        val vals   = line.split(",")
        val format = csvFormatOf(vals(0))
        PriceRange(
          vals(1).toDouble,
          vals(2).toDouble,
          vals(3).toDouble,
          vals(4).toDouble,
          parseVolume(vals(5), format),
          parseDateTime(vals(0), format)
        )
      }

  private def parseDateTime(dateTimeStr: String, format: CsvFormat): Instant =
    format match
      case CsvFormat.Utc =>
        OffsetDateTime.parse(dateTimeStr).toInstant
      case CsvFormat.Legacy =>
        val withIsoOffset = dateTimeStr.replace(" GMT-0000", "Z").replace(" GMT+0100", "+01:00")
        ZonedDateTime.parse(withIsoOffset, legacyFormatter).toInstant

  private def parseVolume(volStr: String, format: CsvFormat): Double =
    format match
      case CsvFormat.Utc    => volStr.toDouble / utcVolumeToLegacyScale
      case CsvFormat.Legacy => volStr.toDouble
