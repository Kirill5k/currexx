---
name: promote-ga-champions
description: Process the reports of an Optimiser run - say what every round came to, and add the strategies that passed the long-history test to TestStrategy and StrategyCatalogue. Use when asked to process optimisation reports or results, promote champions, or add optimised strategies to the catalogue.
---

# Promote GA Champions

`Optimiser` usually runs overnight and leaves a summary and one report per round in
`optimisation-results/`. Tell the user what the run found, and add the strategies that passed to
the catalogue. The user then compares them with `BatchBacktester` and decides which one to try on
a demo account. Adding a strategy to the catalogue does not deploy it.

**Only `UPGRADE APPROVED` under the policy `long-history-v1` counts.** It means that the strategy
passed the long-history test: in the test years, which no search has read, it earned more than
luck gives. `modules/backtest/README.md` explains the test and lists which months are used for what.

Most runs approve nothing. That is a normal result and the answer to report, not a reason to offer
the next best candidate. A search on random prices also ends with a leading finalist that looks good
in its report.

| Role | Path |
|---|---|
| Summary of a run | `optimisation-results/summary-<start>.md` |
| Report of a round | `optimisation-results/<ga or scga>-optimisation-<start>-<round>.md` |
| Strategy definitions and lineage | `modules/backtest/src/main/scala/currexx/backtest/TestStrategy.scala` |
| Registry and batch order | `modules/backtest/src/main/scala/currexx/backtest/StrategyCatalogue.scala` |
| Rounds, their base strategies and seeds | `modules/backtest/src/main/scala/currexx/backtest/optimizer/OptimisationRounds.scala` |
| Indicator types | `modules/domain/src/main/scala/currexx/domain/signal/Indicator.scala` |
| Rule types | `modules/core/src/main/scala/currexx/core/trade/TradeStrategy.scala` |

## Step 1 — Read the summary

```bash
find . -path '*optimisation-results/summary-*.md' -print0 | xargs -0 ls -t | head -1 | xargs cat
```

Runs from the IDE write to `optimisation-results/` in the project folder, runs from sbt to the folder of the
same name in `modules/backtest/`. Every figure in the summary is from the test years, not from the years that
were searched.

| Decision | Meaning | What to do |
|---|---|---|
| `UPGRADE APPROVED` | The round's best new strategy passed the test and earned more than the round's base | Steps 2 to 6 |
| `BASE RETAINED` | `Reason` names the rules the best new strategy failed, or says that nothing new scored above zero | Report it |
| `FAILED` | The round stopped with the error in `Reason` | Report the error and its likely cause. Do not run the round again unless asked |

`Luckier copies` is empty when another rule had already failed. If there are fewer rows than
`Optimiser.rounds`, the run was stopped. Name the rounds that are missing.

## Step 2 — Take the approved strategy from its report

Read the section `Upgrade decision` of the round's report:

- `Upgrade policy:` must have `"version":"long-history-v1"`.
- `Recorded decision:` is JSON. `candidate` is the complete strategy, indicator and rules.
  `comparison.longHistoryTest` has the figures of the test, and `comparison.base` what the base
  strategy earned in the same years.

Use this candidate and no other. The search leader, the leading finalist and the best candidate ever
searched are often different strategies.

`Parameter changes` lists what each finalist changed. Rounds search rule parameters too by default, so
look for changed rules and not only for changed indicators. The changes are relative to `Base candidate:`,
the strategy the round started from, whose definition in the source may have changed since.

## Step 3 — Skip duplicates and pick a name

A strategy is a duplicate only if both its indicator and its rules match one in the catalogue. In
`Finalist provenance`:

- `catalogue strategies=<name> (exact)` is a duplicate. Do not add it again.
- `after restoring fixed inputs` and `parameter-only catalogue matches` are not duplicates by themselves.

Follow the naming of the family, usually `<family>_optimized_v<n>`, with a number that is not in use.
Suffixes such as `_ga_explore` belong to the round, not to the strategy. Numbers do not rank strategies.

## Step 4 — Translate it into Scala

Copy the base's `rules = TradeStrategy(...)` block with its comments and apply the changed rule
parameters. Translate the indicator from `Approved candidate:`, which prints case classes without
argument names, or from the JSON. **Copy every number with all its digits**: step 6
checks that the copy earns exactly what the report says.

`Indicator`:

| Printed | Scala |
|---|---|
| `Composite(NonEmptyList(a, b, c),Any)` | `Indicator.compositeAnyOf(a, b, c)` |
| `Composite(NonEmptyList(a, b, c),All)` | `Indicator.compositeAllOf(a, b, c)` |
| `Named(id,x)` | `Indicator.Named(id, indicator)` |
| `TrendChangeDetection(src,vt)` | `Indicator.TrendChangeDetection(source, transformation)` |
| `ThresholdCrossing(src,vt,u,l)` | `Indicator.ThresholdCrossing(source, transformation, upperBoundary, lowerBoundary)` |
| `LinesCrossing(src,vt1,vt2)` | `Indicator.LinesCrossing(source, line1Transformation, line2Transformation)` |
| `KeltnerChannel(src,vt,n,m)` | `Indicator.KeltnerChannel(source, middleBand, atrLength, atrMultiplier)` |
| `BollingerBands(src,vt,n,m)` | `Indicator.BollingerBands(source, middleBand, stdDevLength, stdDevMultiplier)` |
| `VolatilityRegimeDetection(n,vt)` | `Indicator.VolatilityRegimeDetection(atrLength, smoothingType)` |
| `ValueTracking(role,src,vt)` | `Indicator.ValueTracking(role, source, transformation)` |
| `PriceLineCrossing(src,role,vt)` | `Indicator.PriceLineCrossing(source, role, transformation)` |

`ValueTransformation`, all prefixed `ValueTransformation.`:

| Printed | Named arguments |
|---|---|
| `SMA(n)` `EMA(n)` `WMA(n)` `HMA(n)` `ATR(n)` `RSI(n)` `JRSX(n)` `STOCH(n)` `ADX(n)` `WilliamsR(n)` `CCI(n)` `IchimokuKijunSen(n)` `CMF(n)` `StandardDeviation(n)` | `length = n` |
| `JMA(l,p,w)` | `length = l, phase = p, power = w` |
| `NMA(l,s,λ,ma)` | `length = l, signalLength = s, lambda = λ, maCalc = MovingAverage.<ma>` |
| `Kalman(g,m)` `KalmanVelocity(g,m)` | `gain = g, measurementNoise = m` |
| `ParabolicSAR(a,b,c)` | `afStart = a, afMax = b, afStep = c` |
| `Sequenced(List(a, b))` | `ValueTransformation.sequenced(a, b)` |

Enums: `HLC3`/`Close`/`Open`/`HL2` are `ValueSource.X`; `Momentum`/`Volatility`/`Velocity`/
`ChannelMiddleBand`/`TrendStrength`/`Price` are `ValueRole.X`; `Exponential`/`Simple`/`Weighted`/
`Hull` are `MovingAverage.X`.

## Step 5 — Add it and register it

Put the definition after its base or the last related one, with a comment that says where it came from:

```scala
  // Found by <report file name> (<GA or SCGA>, starting from <base>). Changed: <parameters>.
  // Passed the long-history test on <test years>: t=X.XX, luck did as well on N/40 random copies,
  // net X (X with costs x1.5), base net X.
  // <searched years>, searched: <figures from step 6>
  // <months of the last batch section>, used to develop s10_v2: <figures from step 6>
  val <name> = TestStrategy(
```

Append it to `StrategyCatalogue.entries` with the `Candle count:` of the report. The test holds for that
count only:

```scala
Entry("<name>", TestStrategy.<name>, batchCandleCounts = optimisation250CandleCounts)
```

```bash
sbt --batch ';backtest/scalafmt;backtest/testOnly *StrategyCatalogueSpec;backtest/compile'
```

## Step 6 — Check the copy and measure it

```bash
sbt --batch 'backtest/runMain currexx.backtest.LongHistoryTester'
```

The line of every new strategy must say `PASSED` and show the same `t`, `net` and `closed` as the line
`Long-history test:` in its report. Any difference means that the copy is not the strategy that was tested: a
number, a rule or the candle count is wrong. Correct the copy.

```bash
sbt --batch 'backtest/runMain currexx.backtest.BatchBacktester'
```

Fill in the two lines with figures (`net`, `closed`, `forced`, `win`, `exp`, `PF`, `DD`, `Sharpe`) and format
again. These years were used for searching and choosing, so good figures there confirm nothing. A loss in
the last batch section is worth telling the user.

## Step 7 — Report the result

- First, how many rounds approved a strategy, out of how many. If none did, say so plainly.
- For each approved strategy: its name, base and changed parameters, t-statistic, luckier copies, net with
  normal and with 50% higher costs, net per year, and the base's net in the same years.
- For the other rounds, one table: round, t, and the rules that failed. A t of 1.5 is not a near miss: luck
  reaches it too.
- Failed and missing rounds with their cause.
- The batch rows of the approved strategies next to their bases.

A pass says that luck is an unlikely explanation of what the strategy earned in the test years. It does not
promise profit. The next step is some months on a demo account, which the user decides.

## If the user asks for more

**Other candidates**, such as every leading finalist: add them as described, with the comment `Reference only:
failed the long-history test (t=X.XX)` or `Reference only: not tested`. Do not call them upgrades, and do not
test several of them to find one that passes: with enough tries one will, by luck.

**Reports from before the long-history test** have a `Format version` below 4, the policy `trial-v1`, or no
decision at all. Their approvals and rankings rest on four months or less and do not count. If the user picks a
strategy from one, add it with its original candle count, run `LongHistoryTester`, and keep it only if it passes.

**Why a round ended the way it did**: the other sections of its report describe the search. They explain a
result and cannot change the decision.

| Section | What it says |
|---|---|
| Search ranking | The leading finalist's fitness in the searched folds and in the selection months, and the limits it breached |
| Baseline measurements | The same for the round's base and seeds. A seed is evaluated with this round's fixed inputs, not with its own |
| Baseline comparisons | Differences in net, trades, costs and drawdown from the base, fold by fold. Better fitness can come with a lower net |
| Leader fold diagnostics | Separate simulations that each close their positions at the end. Their nets do not add up to a continuous run |
| Finalist provenance | In which generation a finalist was found, and whether it is already known |
| Search observations and workload | The best candidate ever searched, whether it reached the final ranking, and how much was computed |

`Stable progress` uses all folds and can be compared across generations. `Top Members` uses rotating folds and
cannot.
