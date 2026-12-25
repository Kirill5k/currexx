# Backtesting and optimisation

## The long-history test

A strategy found by searching a few years looks good on those years whether or not
it has an edge. `LongHistoryTest` therefore judges it on years that no search reads.
`MarketDataProvider` decides which months are used for what:

| Months | Use |
|---|---|
| 2005-01..2021-06 | The test years. Only the long-history test reads them |
| 2021-07..2025-06 | The searched years, twelve folds of four months |
| 2025-08..2025-11 | The optimiser ranks its finalists on them |
| 2025-12..2026-06 | Used to develop s10_v2 and shown in every batch since |

The files hold one mid price per candle and no spread, so a round trip is charged the same
1.6 pips in every year. Weekend quotes, which Oanda gave until 2013, are left out.

A strategy passes only if all of these hold across the six pairs, after costs:

| Rule | Requirement |
|---|---|
| `t-statistic` | The average month is at least 2 standard errors above zero |
| `higher-costs` | It still makes money when every trade costs 50% more |
| `random-prices` | It does as well on at most 1 of 40 random copies of these years |
| `net-improvement` | It earns more than the strategy the search started from (optimiser only) |

`RandomPrices` makes the copies. Each candle keeps its time, volume, body, wicks and
gap, and a coin decides whether it goes the way it went or the other way. One coin is
tossed per hour for all pairs, so they move with or against each other as they really
did. Nobody can predict such prices, so whatever a strategy scores on them is luck.

The 23 strategies that were in the catalogue on 2026-12-23 got to a t-statistic of 1.19 at
best on random prices, in 10 tries each. About one strategy in 500 would reach 2 by luck.
With 27 rounds a night that is one lucky approval in about 20 nights, so try an approved
strategy on a demo account first.

`Optimiser` tests one strategy per round: the best finalist that scored above zero in the
selection months and is neither the base nor a seed, which are known already.
`LongHistoryTester` tests the strategies in `StrategyCatalogue`, about two seconds each. The
random copies are only tried once the other rules are met, which takes about a minute for
each such strategy. Results are stored nowhere.

Keep the test years out of everything that is looked at while tuning, such as
`BatchBacktester`, `StrategyAnalyser` and the search corpora. Nothing counts how often a
strategy is tried. One that is adjusted until it passes has been fitted to these years as
well, and passing says nothing any more.

## Optimisation reports

`Optimiser` runs its rounds one after another and writes to `optimisation-results/`.
`summary-<start>.md` has one row per round: approved, base retained with the rules that
failed, or the error that stopped the round. A failed round does not stop the others.
Every GA and SCGA round also writes a report of its own. Diagnostics in it measure what
changed relative to the round's starting parameters. They observe completed selection;
they do not supply candidate state or feed measurements back into search.

The default target is `Both`. `OptimisationRounds` lists the scheduled GA and SCGA
rounds; its name lookup contains these rounds only.

`Format version: 4` is the first in which the long-history test decides
(`"version":"long-history-v2"` in the `Upgrade policy` line; `v1` tested on
2016-01..2021-06 only). Earlier versions, and
walk-forward searches still, compare the finalists with the base on the selection months
(`trial-v1`). Such an approval says which candidate looked best there, not that it has
an edge.

## Candle history size

Market-data monitors and backtests use the same `CandleCount` type. Entries in
`StrategyCatalogue` are all included in batch runs and start with a single window
of `CandleCount.Default` (100 candles).
To compare window sizes for one strategy, set its entry's
`batchCandleCounts = List(150, 250).map(CandleCount.fromUnsafe)`. Every batch
period prints one row per configured count, in list order.

`StrategyAnalyser.candleCount` defaults to 100 and `OptimisationRound.candleCount`
to 250. A strategy found by a round belongs in the catalogue with that round's count,
which is the one it was tested with.

```scala
import currexx.domain.market.CandleCount

val count = CandleCount.from(250).toOption.get
val configuredRound = round.copy(candleCount = count)
```

`CandleCount.from` accepts integers from 1 through 4999 and returns `Left` for
invalid values; unwrap only known valid constants as in the example above.

Walk-forward experiments inherit their round's count for preflight, search,
selection and paired forward evaluation. Reports and manifests record the count.
It is not evolved as a strategy parameter. Recreate a run to compare another
count; its prepared history, indicator lines and fitness caches belong to that run.

A search reads its indicators through `SignalDetector.shared`. An indicator line,
such as one moving average of one pair and fold, is computed once and kept for the
other candidates that read it, within an eighth of the maximum heap. The signals are
those of `SignalDetector.pure`, which the other programs use.

`MarketDataProvider.read(dataset, candleCount)` emits newest-first sliding
windows of the requested size. Earlier files can supply warm-up bars for a dated
period. Larger counts can delay the first scored bar; simulations reject histories
that cannot provide a priming window and a following execution window. A history
shorter than one window emits nothing.

## Batch and analyser figures

`BatchBacktester` simulates each pair on its own 10,000 balance and pools the
results, so `net`, `DD`, `PF` and `Sharpe` describe six accounts added together.
A pooled drawdown percentage is therefore several times smaller than one account
trading the same pairs would see.

`acctDD` at the end of each row is the drawdown of one 10,000 balance making the
same trades, at the same sizes, on every pair of the section. That account's net
is the pooled `net`, so it has no column of its own. `StrategyAnalyser` prints the
same figure under `one account`. It comes from `OrderStats.combineAsAccount`;
upgrade thresholds use the pooled `OrderStats.combine`, and the search score does not
depend on the balance.

The batch section with all the searched years reads one continuous series per pair. The
candle window stays filled and an open position is carried from one export to the next.
The sections with a single year each start with fresh state.

Batch, analyser, optimisation and walk-forward reports print
`PeriodSimulation.simulationVersion`. Raise it when a change makes the same
strategy produce different results on the same data, including new default costs, and
compare figures only between reports with the same value. Its doc comment lists what
each version changed; reports without a version are version 1.

## Package layout

- `currexx.backtest` contains the programs to run, strategy definitions, market data,
  and shared backtest statistics.
- `currexx.backtest.longhistory` contains the long-history test and the random prices it
  compares with.
- `currexx.backtest.optimizer` contains round settings, complete candidate operators,
  shared evaluation, caches, selection, scoring, and the `Optimisation` factory.
- `currexx.backtest.optimizer.indicator` contains indicator search spaces and
  operators. Its `bounds` package holds indicator parameter limits.
- `currexx.backtest.optimizer.strategy` contains rule parameter paths, explicit
  bounds and their research defaults, input checks, and rule operators.
- `currexx.backtest.optimizer.reporting` contains shared reports and diagnostics.
- `currexx.backtest.services` contains simulation services and their pools. `Sim` is
  the effect that pooled simulations run in: every step runs at once on one thread.
- `currexx.backtest.walkforward` contains chronological search, frozen selection,
  forward evaluation, and experiment reporting.

## Finalist selection

Each run reserves places for the canonical target and every distinct compatible
effective seed within its configured shortlist size (normally 25). Fixed-input
aliases share one place; incompatible seeds are excluded. A nonpositive shortlist
size or more distinct baselines than places fails before search. Baselines can
occupy the entire shortlist. In every target mode, the requested initial
population must also hold the base and all distinct accepted seeds. A smaller
initial population fails before it draws candidates.

A separate bounded search archive retains the strongest distinct candidates by
all-fold fitness, including candidates later lost from the population. Its capacity
equals the shortlist size. Successful search evaluations, including generation 0,
update the archive using stored fold scores, without additional simulations.
The archive is fresh for each optimisation invocation and is never reinserted into
the evolving population. Archive fitness ties use the complete
`TestStrategy.toString`, independently of the discovery-generation tie break used
by diagnostics.

After evolution, GA fills unreserved places from the archive and final population
by all-fold fitness. SCGA first reserves representatives of species not already
covered by a protected baseline within the representative's configured radius,
where capacity permits, then fills remaining places by all-fold fitness. Forced
assignment to a species at the species cap does not establish that proximity.
Archive membership does not guarantee validation.
Baselines missing an all-fold score are rescored through the search cache.
Each shortlisted candidate is validated once after evolution finishes.

Validation uses a positive-fitness gate, validation-first ordering, and a 5% tie
band. Before validation, training-fitness ties favour the target, then seeds in
configured order, then discoveries by complete candidate text. The champion block
identifies whether the base, a supplied seed, or a searched candidate was selected.
A seed win can improve upon the target; it is not automatically a new strategy or a lack of
improvement. Previously promoted seeds may already have been selected on the same
validation period, so these comparisons do not supply independent evidence of
out-of-sample performance.

Indicator mode uses indicator operators and their seed order and random draws.
All targets use the same scoring formulas. Search archive and finalist assembly failures propagate
as selection failures rather than incomplete diagnostics.

## Fitness and candidate identity

The score of a fold is the t-statistic of its months: the average monthly profit of all
pairs together, after costs, divided by its standard error (`ScoringFunction.TStatistic`).
A fold counts for at most 3 and at least -3, because a few similar months can give any
value. A positive score is reduced in proportion when there were fewer than 5 trades per
pair and month. The fitness is the average over the folds, and a losing fold counts with
its negative score. A fold without trades scores -3, because at 0 doing nothing would beat
every losing strategy. A candidate that cannot be judged scores -3 as well, for example when
it needs more candles than the round reads. Scores in reports with `scoringVersion=2` were
made with other rules and cannot be compared.

The long-history test uses the same formula, but over all of its months at once, which puts
its t on another scale: a steady strategy that just reaches the 2 it asks for scores only
about 0.6 here.

Generation progress uses rotating search folds: one fold is excluded from each
generation's selection score. Compare the separately labelled **all-fold fitness**
across generations. Candidates lost from the final population can remain eligible
through the bounded archive. Equal-score ties can retain a different candidate
from the one identified as best-seen by diagnostics. Reporting a candidate does
not select it or guarantee a shortlist place.

The champion verdict follows the configured validation policy.
When every finalist fails validation, the first finalist is recorded for
diagnostics only. A higher training score does not establish better validation
performance, and neither establishes fresh out-of-sample performance.

Named seeds contain complete strategies. The round target selects the active
components and restores the base for inactive components. Fixed parameters are
restored before duplicate checks. The baseline section records every supplied
seed and explains exclusions. Complete candidates identify cached measurements.
Catalogue component matches are labelled separately from complete strategies.
Indicator mode can match indicators from an entry with different rules; Strategy
mode can match rules from an entry with different indicators. In Both mode, an
entry that uses the base-rule fallback is also an indicator-only match. The
baseline report retains the reason for accepted seeds that use this fallback.

First appearance means the first successful search evaluation of a canonical
candidate. Generation 0 includes oversampled initial candidates. Rescoring,
validation, and report-only backtests cannot create a first appearance. A baseline
first evaluated during final assembly is reported as `not observed` in search.

## Measurement and overhead

After selection finishes, reporting replays only distinct effective candidates
from the target, compatible seeds, leading finalist, shortlist training leader, and
best all-fold candidate seen during search, including one lost from the final
population. Baseline comparisons show fitness and per-fold net differences;
training and validation comparisons remain separate.
The shortlist training leader may come from the final population, archive, or
protected baselines; it need not be the final population's training leader.
Each fold is reduced immediately to fitness, net profit, trade and forced-closure
counts, costs, drawdown, and constraint breaches. Full trade and equity histories
are not retained in the search cache.

Fold measurements keep each fold's resets and terminal liquidations. They are
not a replacement for a continuous multi-year portfolio backtest. Missing
validation measurements and percentage changes from a baseline of zero or less
are shown as unavailable, not zero.

Workload is split into search plus rescoring, validation, reporting, and direct
backtests. Both validation for selection and explicit validation replays belong
to validation; raw `backtest` calls belong to direct backtests. Only diagnostic
inspection belongs to reporting. Evaluation requests include reused candidates;
final rescore requests include any missing baseline evaluations. Computation
attempts count actual cache fills, including retries. Cache reuse
includes callers waiting on an in-flight
computation. Fold and pair simulation counts are measured at execution, rather
than estimated from population size. Started and completed counts can differ
after a failure.

Search counters are frozen before diagnostic replays. Diagnostic duration and
workload are reported separately. If diagnostics fail, the already-written final
results remain available, an incomplete-diagnostics note is attempted, and the
completed finalists are returned so later rounds can continue. Missing metrics
are never replaced with fabricated measurements. Search and selection failures
still propagate; recovery applies only to reporting after selection finishes.

## Maintaining the implementation

- Register strategy names once in `StrategyCatalogue`. `BatchBacktester` evaluates
  every entry, and the optimiser uses the same list for duplicate detection. A completeness test checks the catalogue against every
  public `TestStrategy` definition, including newly added ones.
- Supply extra seeds as `NamedStrategy(name, strategy)` values. Seed resolution
  belongs to `OptimisationSearchSpace`, shared by search, finalist assembly, and reporting.
- Keep bounded candidate retention in `SearchArchive` and baseline reservation,
  merging, and species-aware shortlisting in `FinalistAssembler`. Neither depends
  on reporting state. `Validator.shortlisted` owns validation and consensus ordering.
- Keep observation and counters in `RunDiagnostics`, pooled simulation execution
  in `OptimisationBacktest`, evaluation and diagnostic inspection in
  `OptimisationObjective`, report assembly in `OptimisationReportBuilder`, and text
  formatting, including failure-note wording, in `OptimisationReportRenderer`.
  `ReportingTracker` writes completed reports and explicit failure notes through
  the output interface; it neither builds reports nor recovers failures.
  `Optimisation` owns recovery after selection, so diagnostic failures
  leave completed finalists available and let subsequent rounds continue.
- Reporting must never consume randomness, consult historical holdout data, or
  feed measurements back into selection. Reports retain complete candidate JSON in the `Base candidate` and
  `Recorded decision` records, plus the configured rule bounds.

## Chronological walk-forward evaluation

Edit the settings at the top of `WalkForwardEvaluator`, then run the object from
the IDE with no program arguments. It repeats a search on successive periods and
measures what each choice earned in the months after it. Its searches are decided on
their selection months, not with the long-history test.
