package currexx.backtest

import java.time.{Instant, YearMonth, ZoneOffset}

private[backtest] object EquityCurve {

  /** Values are chronological, with one account value per timestamp. The starting balance is the first high-water mark. */
  def fromValues(values: List[(Instant, BigDecimal)], initialBalance: BigDecimal): List[EquityPoint] =
    val curve = Builder(initialBalance)
    values.foreach((time, equity) => curve.add(time, equity))
    curve.result()

  /** Collects chronological account values while keeping track of their high-water mark. */
  final class Builder(initialBalance: BigDecimal) {
    private var peak   = initialBalance
    private val points = List.newBuilder[EquityPoint]

    def add(time: Instant, equity: BigDecimal): Unit =
      peak = peak.max(equity)
      points += EquityPoint(time, equity, peak)

    def result(): List[EquityPoint] = points.result()
  }

  /** Sum changes at the same instant before measuring portfolio drawdown. Between observations a member retains its last equity; before its
    * first observation it contributes its initial balance, and after its last it retains its terminal balance.
    */
  def combine(stats: List[OrderStats], initialBalance: BigDecimal): List[EquityPoint] = {
    // Every member's curve is chronological, so they are merged rather than sorted together
    val members = stats.iterator.map(Member(_)).toArray
    val curve   = Builder(initialBalance)
    var equity  = initialBalance
    var time    = earliest(members)
    while (time != null) {
      var change: BigDecimal = null
      var i                  = 0
      while (i < members.length) {
        val member = members(i)
        if (member.nextTime == time) {
          val own = member.advance()
          change = if (change == null) own else change + own
        }
        i += 1
      }
      equity = equity + change
      curve.add(time, equity)
      time = earliest(members)
    }
    curve.result()
  }

  final private class Member(stats: OrderStats) {
    private var previous  = stats.initialBalance
    private var remaining = stats.equityCurve

    def nextTime: Instant = if (remaining.isEmpty) null else remaining.head.time

    /** Moves to the next point and returns the change in equity that it brings. */
    def advance(): BigDecimal =
      val equity = remaining.head.equity
      val change = equity - previous
      previous = equity
      remaining = remaining.tail
      change
  }

  private def earliest(members: Array[Member]): Instant = {
    var result: Instant = null
    var i               = 0
    while (i < members.length) {
      val time = members(i).nextTime
      if (time != null && (result == null || time.isBefore(result))) result = time
      i += 1
    }
    result
  }

  /** The largest falls from a high-water mark, as an amount and as a percentage. While the mark stands, both are largest where equity is
    * lowest, so only the lowest point under each mark is measured.
    */
  def maxDrawdown(curve: List[EquityPoint]): (BigDecimal, BigDecimal) =
    lowestUnderEachPeak(curve) match
      case Nil    => (BigDecimal(0), BigDecimal(0))
      case points => (points.map(_.drawdown).max, points.map(_.drawdownPercent).max)

  private def lowestUnderEachPeak(curve: List[EquityPoint]): List[EquityPoint] =
    curve
      .foldLeft(List.empty[EquityPoint]) {
        case (lowest :: rest, point) if lowest.peak eq point.peak => (if (point.equity < lowest.equity) point else lowest) :: rest
        case (lowest, point)                                      => point :: lowest
      }
      .reverse

  /** Calendar profit is the change between successive month-end equity values, including open P&L. Months with no observations carry the
    * previous equity forward. A partial first or last month uses the supplied data window without extrapolating returns.
    */
  def monthlyProfits(
      curve: List[EquityPoint],
      initialBalance: BigDecimal,
      window: Option[DataWindow]
  ): Map[String, BigDecimal] = {
    val bounds = curve.headOption.map(_.time).toList ::: curve.lastOption.map(_.time).toList :::
      window.toList.flatMap(w => List(w.from, w.to))
    bounds match {
      case Nil   => Map.empty
      case times =>
        profitsFromMonthEndEquity(closingEquity(curve), initialBalance, monthOf(times.min), monthOf(times.max))
          .map { case (month, profit) => month.toString -> profit }
    }
  }

  /** The last equity in every month that has a point. The calendar is only consulted when a month has ended. */
  private def closingEquity(curve: List[EquityPoint]): Map[YearMonth, BigDecimal] = {
    var months            = Map.empty[YearMonth, BigDecimal]
    var month: YearMonth  = null
    var monthEnd: Instant = null
    var last: BigDecimal  = null
    curve.foreach { point =>
      if (monthEnd == null || !point.time.isBefore(monthEnd)) {
        if (month != null) months = months.updated(month, last)
        month = monthOf(point.time)
        monthEnd = month.plusMonths(1).atDay(1).atStartOfDay(ZoneOffset.UTC).toInstant
      }
      last = point.equity
    }
    if (month != null) months.updated(month, last) else months
  }

  private def monthOf(time: Instant): YearMonth = YearMonth.from(time.atZone(ZoneOffset.UTC))

  def profitsFromMonthEndEquity(
      closingEquity: Map[YearMonth, BigDecimal],
      initialBalance: BigDecimal,
      first: YearMonth,
      last: YearMonth
  ): Map[YearMonth, BigDecimal] =
    Iterator
      .iterate(first)(_.plusMonths(1))
      .takeWhile(!_.isAfter(last))
      .foldLeft((initialBalance, Map.empty[YearMonth, BigDecimal])) { case ((previous, profits), month) =>
        val equity = closingEquity.getOrElse(month, previous)
        (equity, profits.updated(month, equity - previous))
      }
      ._2
}
