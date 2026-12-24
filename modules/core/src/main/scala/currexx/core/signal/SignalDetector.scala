package currexx.core.signal

import com.github.benmanes.caffeine.cache.{Cache, Caffeine}
import currexx.domain.market.{CurrencyPair, Interval, MarketTimeSeriesData}
import currexx.domain.signal.Indicator

import java.time.Instant
import currexx.domain.user.UserId

import scala.annotation.unused

trait SignalDetector:
  def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal]

  /** The detector for each window of a run that reads these indicators, by the position of the window in the series. A detector that can
    * share work between runs over the same windows overrides it.
    */
  def forRun(@unused series: WindowSeries, @unused indicators: List[Indicator]): Int => SignalDetector = _ => this

final private class PureSignalDetector extends SignalDetector {
  override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] =
    IndicatorReader.make(indicator, IndicatorLines.of(NumericalWindow.of(data))).read(uid, data, window = 0)
}

final private case class CacheKey(
    currencyPair: CurrencyPair,
    interval: Interval,
    latestTime: Instant,
    candleCount: Int,
    indicator: Indicator
)

final private class CachedSignalDetector(
    private val cache: Cache[CacheKey, List[Signal]]
) extends SignalDetector {
  private val detector = new PureSignalDetector()

  override def detect(uid: UserId, data: MarketTimeSeriesData)(indicator: Indicator): List[Signal] =
    val key = CacheKey(data.currencyPair, data.interval, data.latestTime, data.candleCount, indicator)
    cache.get(key, _ => detector.detect(uid, data)(indicator)).map(_.copy(userId = uid))
}

object SignalDetector:
  def pure: SignalDetector = PureSignalDetector()

  /** Detects the same signals as `pure`, sharing indicator lines between runs over the same candle windows. */
  def shared(maxBytes: Long): SignalDetector = SharedSignalDetector(maxBytes)

  def cached: SignalDetector = cached(maxSizeMB = 1024)

  def cached(maxSizeMB: Int): SignalDetector =
    // Use entry-count eviction: accurately sizing an Indicator/Signal object graph
    // requires a heap-walking tool. A flat byte estimate ignores the key (which contains
    // a deep Indicator ADT) and the Signal's own Indicator + Condition fields, so
    // maximumWeight would give a false bound. Instead, cap by entry count.
    // Each entry is (CurrencyPair, Interval, Instant, candle count, Indicator) → Option[Signal].
    // In practice there are O(monitors × indicators) distinct keys per time tick,
    // so 100 000 entries comfortably covers real-world loads within a few hundred MB.
    val maxEntries = (maxSizeMB * 1024L * 1024L) / 1024 // ~1 KB per entry as a rough heuristic
    val cache      = Caffeine
      .newBuilder()
      .maximumSize(maxEntries)
      .build[CacheKey, List[Signal]]()
    CachedSignalDetector(cache)
