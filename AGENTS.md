# AGENTS.md

This file provides guidance to AI agents when working with code in this repository.

## Project Overview

**Currexx** is an event-driven automated trading platform built with Scala 3. It analyzes currency markets, generates trading signals using technical indicators, executes trades, and optimizes strategies through genetic algorithms and backtesting.

## Build Commands

### Essential Commands
- `sbt compile` - Compile all modules
- `sbt test` - Run all tests
- `sbt "testOnly *ClassName*"` - Run specific test class
- `sbt "project core" run` - Run the core application
- `sbt "project backtest" "runMain currexx.backtest.BatchBacktester"` - Run backtesting
- `sbt docker:publishLocal` - Build Docker image locally

### Module-Specific Commands
- `sbt "project domain" test` - Test domain module
- `sbt "project algorithms" compile` - Compile algorithms module
- `sbt "project calculations" test` - Test calculations module
- `sbt "project clients" test` - Test clients module
- `sbt "project core" test` - Test core module

## Architecture Overview

### Multi-Module Structure

The project follows a modular architecture with clear separation of concerns:

1. **domain** - Pure domain types and business entities
    - No infrastructure code
    - Contains value objects, enums, and domain logic
    - Shared across all modules

2. **algorithms** - Genetic algorithm implementation
    - Uses Free Monad pattern with `cats-free`
    - Defines GA operators: initializers, crossover, mutation, selection, elitism
    - Infrastructure-agnostic algorithm definitions

3. **calculations** - Financial indicators and statistics
    - Pure Scala functions using Breeze library
    - Moving averages (SMA, EMA, WMA, HMA, JMA, NMA)
    - Momentum oscillators (RSI, JRSX, STOCH, ADX, Williams %R, CCI)
    - Filters (Kalman, KalmanVelocity)
    - Volatility measures (ATR, Standard Deviation)
    - Price-level indicators (Ichimoku Kijun-Sen, Parabolic SAR)
    - Volume indicators (Chaikin Money Flow)

4. **clients** - External API integrations
    - HTTP clients for market data providers (Oanda, TwelveData)
    - Uses sttp4 for HTTP communication
    - Implements broker interfaces for trade execution

5. **core** - Application heart
    - Business logic and orchestration
    - HTTP server (Tapir + Http4s)
    - Authentication and session management (JWT)
    - Database layer (MongoDB via mongo4cats)
    - Action dispatching and event processing

6. **backtest** - Historical simulation and optimization
    - Strategy backtesting against historical data
    - The long-history test, which decides whether a strategy has an edge
    - Genetic algorithm implementation for parameter optimization
    - Test services that simulate market conditions

### Event-Driven Pipeline

The core application follows a sequential pipeline triggered by scheduled monitors:

1. **Scheduling** - `MonitorService` triggers monitors based on Schedule (cron/interval)
2. **Data Fetching** - `Action.FetchMarketData` dispatched → clients fetch OHLCV time-series
3. **Signal Detection** - `SignalDetector` applies `Indicator` calculations to detect conditions
4. **State Management** - `Signal` events update semantic `MarketState` (trend, momentum, volatility)
5. **Strategy Evaluation** - `TradeStrategy` rules evaluated against `MarketState`
6. **Trade Execution** - `TradeAction` (OpenLong/OpenShort/ClosePosition) sent to broker

### Action System

The `Action` enum (modules/core/src/main/scala/currexx/core/common/action/Action.scala) defines all system events:
- `RescheduleAllMonitors` - Restart all active monitor schedules
- `ScheduleMonitor` - Sleep for a monitor's next query delay and dispatch `TriggerMonitor` carrying a monotonic generation
- `TriggerMonitor` - Run a scheduled monitor if its generation is still current and schedule the next generation; retried persistently on transient failures
- `FetchMarketData` - Retrieve market data from external APIs
- `ProcessMarketData` - Process fetched data through signal detection
- `ProcessSignals` - Handle detected signals, update market state, and evaluate trading rules immediately under the same pair lock. If evaluation fails transiently, queue a delayed `ProcessMarketStateUpdate` retry outside the lock.
- `ProcessMarketStateUpdate` - Delayed retry of rule evaluation. Evaluates entries only for the current candle; a delayed update can still close the same position using the original candle's readings if the interval and configuration have not changed.
- `ProcessTradeOrderPlacement` - Apply the broker result and clear the matching pending order in one state write.
- `SaveOrderStatus` / `SaveTradeOrder` - Retry failed order status or trade order persistence persistently on transient errors after a confirmed broker response, deduplicated by deterministic `_id`.
- `StorePendingOrder` - Store a market-closed order or an unconfirmed close with its account, trade IDs, signal candle and configuration revision. An exit also keeps its original reference quote when available.
- `RetryPendingOrder` - Recheck the account, original trade IDs and signal validity before retrying under the pair lock. Pure closes use the original reference quote without calling market-data feeds. A held flip may close only its original trades. Already reversed positions are adopted, and a flat pair settles only its close. A settled retry is applied before releasing the lock.
- `ResumePendingOrders` - Queued once at startup and retried persistently on failure. Mark stored entries for reconciliation before allowing signal processing or scheduling monitors. Broker checks run separately for each pair.
- `ResumePendingOrder` - Check the broker position for a possible fill before resuming. A flip can resume only under its original candle and configuration and against its original trades; an expired flip resumes only its guarded close. Uncertain entries are never resubmitted.

The `ActionDispatcher` queues actions and the `ActionProcessor` handles them asynchronously. Services communicate by dispatching actions, not by calling each other directly.

`BrokerClient.enter` opens a position and closes an opposite one first, live and in the backtest (`ReversingBrokerClient`). It reads the broker position, sends the close, and sends the entry only once the close has filled. If the requested side is already open, it sends nothing. `BrokerClient.close` closes a pair. Both take optional `allowedTradeIds`, which limit a close to those trades. After the close has filled, `enter` raises nothing: `EntryResult` reports both steps. `TradeService` records the exit and the entry as separate orders, with the entry dated 1 ms after the exit. If the entry then fails, the pair is left flat and the entry is not retried; if its outcome is unknown, the broker position decides.

`POST /trade/orders` behaves the same way, so a `buy` or `sell` reverses an opposite position. It returns 409 if that side is already open, if the order is refused, or if the opposite position was closed but the new one is not confirmed open. Refused manual orders are not queued; an unconfirmed close is held and checked. The `closePendingOrders` option on market-state clearing controls whether clearing also queues exits.

`DELETE /trade/orders` queues `CloseOpenOrders` or `CloseAllOpenOrders`. A 204 confirms queuing, not execution. Log actions with `logName`, not their full payloads.

`TradeService` owns the per-user, per-pair mutex. `ActionProcessor` uses `withPairLock` before reading or updating market state. It applies a confirmed rule placement or stores its pending retry before releasing the lock. If any persistence write fails after a broker confirmation, retry only the write, never the broker request or trading decision. Manual orders, direct closes and profit checks lock internally; do not wrap them again.

Oanda broker reads retry once in the HTTP client. Ordinary broker outages get up to five action retries, with the delay outside the lock. A failed account or position read does not discard a pending exit.

Oanda checks uncertain entries by the original client order ID after 5 seconds and twice more at 15-second intervals. Ordinary automated entries also check the broker position and never repeat an uncertain POST. Retry an uncertain close only for the remaining original trades; unidentified or hedged positions require manual attention.

`GET /market/state` exposes only the pending action and request time.

## Trading Strategy System

### Indicators (`Indicator`)

Indicators define what to detect in market data: (Defined in `modules/domain/src/main/scala/currexx/domain/signal/Indicator.scala`)
- **Composite** - Combine multiple indicators with All/Any logic
- **Named** - Wrap a leaf indicator with an explicit `IndicatorId` when multiple indicators would share a derived default id
- **TrendChangeDetection** - Detect trend reversals
- **ThresholdCrossing** - Value crossing upper/lower boundaries (e.g., RSI overbought/oversold)
- **LinesCrossing** - Two moving averages crossing (e.g., fast EMA crossing slow EMA)
- **KeltnerChannel** / **BollingerBands** - Price crossing channel bands
- **VolatilityRegimeDetection** - High vs Low volatility states
- **ValueTracking** - Track specific calculated values (momentum, velocity, volatility)
- **PriceLineCrossing** - Price crossing a calculated line

A signal is either an event (something happened on this candle) or a level (what an indicator currently reads, restated on a candle where nothing happened to it). `VolatilityRegimeDetection` reports on every closed candle: `VolatilityRegimeChange` when the regime differs from the previous candle's, `VolatilityLevel` otherwise. `ThresholdCrossing` does the same with `ThresholdLevel`, which names the boundary the value stands at or beyond. `TrendChangeDetection` does the same with `TrendLevel`, which reports the prevailing line direction on candles without a confirmed turn so the stored trend stays aligned across missed candles. Levels (`Condition.isLevel`) update the market state, are not saved to `signals`, and pass through an `All` composite without counting as fired. Both `MomentumEntered` and `TrendChangedTo` need a known previous reading: a zone or direction read for the first time has not changed, and after the indicator's source changes neither the condition nor its negation fires until it has been read twice.

When a market-data feed returns zero volume on all candles in a window, `SignalService` skips volume-dependent indicators (and any `All` composite containing one, marking all of its leaves unavailable) and lists them in `SignalBatch.missingVolume` so rules reading them do not fire on stale or synthetic readings and `MarketService` warns once with the true reason.

`Indicator.requiredCandles` is the shortest candle window a volatility regime or Kijun-Sen indicator can be read from: for a regime, the candles before its first ATR value, the values its average reads, and one more to compare the regime with the previous candle's (a recursive average reads no fixed number of values and is counted as reading none); for an `IchimokuKijunSen` indicator (directly or in a `Sequenced` chain unless reset by an OHLC/volume stage), its `length - 1` warm-up bars plus the 1 value (`ValueTracking`/`ThresholdCrossing`) or 2 values (`TrendChangeDetection`/crossings/channels) needed to produce a reading. With a shorter window the reading is listed in `SignalBatch.unavailable` and withdrawn from the market state: rules that read it do not fire, exits that do not read it still do, and the optimiser gives such a candidate the lowest score. `MarketService` warns when a window is first found too short; `MarketState.unreadable` holds the readings already reported. A monitor's `candleCount` must cover it (S4 v20 needs 103 and is run at 104).

### Value Transformations (`ValueTransformation`)

Mathematical functions applied to price data to calculate indicators: (Defined in `modules/domain/src/main/scala/currexx/domain/signal/Indicator.scala`)
- Moving Averages: SMA, EMA, WMA, HMA, NMA (Nyquist), JMA (Jurik)
- Oscillators: RSI (Wilder), JRSX (Jurik RSX), STOCH (Stochastic), ADX (trend strength), WilliamsR (fast oscillator), CCI (deviation from mean)
- JSON uses `rsi` for Wilder's RSI and `jrsx` for Jurik RSX. Existing JSON with `rsx` decodes as Wilder's RSI.
- Filters: Kalman (smoothing), KalmanVelocity (momentum)
- Statistical: StandardDeviation, ATR
- Price-level lines: IchimokuKijunSen (midpoint of N-period range), ParabolicSAR (trailing stop/reversal)
- Volume-based: CMF (Chaikin Money Flow, requires volume data)

### Price Sources
- Close, Open, HL2, HLC3.

### Trading Rules

Strategies are defined in `TradeStrategy` (modules/core/src/main/scala/currexx/core/trade/TradeStrategy.scala) with semantic conditions:
- **Logical**: AllOf, AnyOf, Not
- **Position**: NoPosition, PositionIs, PositionOpenFor
- **Trend**: TrendIs, TrendChangedTo, TrendActiveFor
- **Crossover**: CrossoverOccurred, UpperBandCrossed, LowerBandCrossed, PriceCrossedLine
- **Momentum**: MomentumIs, MomentumIsIn, MomentumEntered
- **Volatility**: VolatilityIs, PreviousVolatilityIs
- **Velocity**: VelocityIs, VelocityIsBelow, VelocityCrossedLevel
- **Value**: ValueIs (compare tracked values)

Rule conditions can select an indicator with an optional `of` reference. Without it, they use the derived default id for that condition. `PriceMovedAgainstEntry` has separate `priceOf` and `atrOf` references. `StrategyCheck` validates ids, reading kinds and tracker roles against the configured indicators.

## Strategy Optimization

The `backtest` module provides a genetic algorithm for discovering optimal strategy parameters:
1. **Population** - Generate random parameter sets
2. **Evaluation** - Evaluate each parameter set against historical data
3. **Selection** - Keep best-performing strategies
4. **Crossover** - Breed new strategies from successful ones
5. **Mutation** - Introduce random variations
6. **Evolution** - Repeat for hundreds of generations

### The long-history test

Only a pass of this test counts as evidence that a strategy has an edge. It simulates the strategy on the test years, 2016-01..2021-06, and asks whether its profit after costs is more than luck gives. `modules/backtest/README.md` explains the rules, and `MarketDataProvider` decides which months are used for what.

Good results on later years are not evidence: they were searched, used to rank finalists or used to develop s10_v2. An approval in a report with a format version below 4 was made on four months and does not count.

Test a strategy once, when its tuning is finished, and never use the test years while tuning. Nothing counts how often a strategy is tried, and one that is adjusted until it passes has been fitted to these years as well.

`StrategyCatalogue` is the only list of strategies. Test results are worked out when they are needed and stored nowhere; do not add a file for them.

### Programs

All of them run from the IDE without arguments. Settings are `val`s at the top of each object.
- `Optimiser` - runs its rounds one after another, usually overnight, and tests the best new strategy of each. `optimisation-results/summary-*.md` has a row per round; every round has its own report beside it
- `BatchBacktester` - compares all catalogue strategies on the years after the test years
- `LongHistoryTester` - tells which catalogue strategies pass the long-history test
- `StrategyAnalyser` - explains how one strategy earned its result
- `WalkForwardEvaluator` - compares search settings on a chronological schedule. It decides on selection months, not with the long-history test

With sbt: `sbt "backtest/runMain currexx.backtest.Optimiser"`

## Key Technologies

- **Language**: Scala 3.8
- **Effect System**: Cats Effect 3, FS2 streams
- **Functional**: Cats Free (Free Monad for algorithms)
- **HTTP**: Tapir (endpoint definitions) + Http4s (server) + Sttp4 (clients)
- **Database**: MongoDB (mongo4cats)
- **JSON**: Circe for ADT and JSON serialization
- **Configuration**: PureConfig
- **Math**: Breeze
- **Auth**: JWT (jwt-circe), BCrypt
- **Scheduling**: cron-utils

## Testing

- Tests use **common-scala** test utilities (common-http4s-test, common-sttp-test)
- MongoDB tests extend `MongoSpec` trait which provides `EmbeddedMongo`
- Test fixtures in modules/core/src/test/scala/currexx/core/fixtures/
- Example test pattern:
  ```scala
  class ServiceSpec extends MongoSpec {
    "Service" should {
      "do something" in {
        // test using IOWordSpec from common-scala
      }
    }
  }
  ```

## Code Style

- Scalafmt configured with Scala 3 dialect (maxColumn=140)
- Use `sbt scalafmtAll` to format code
- Follows functional programming principles with pure functions
- Extensive use of Scala 3 enums for domain types
- JSON codecs use pure Circe for ADT serialization
- Do not use `require` to check preconditions. Use `refined`, `Either`, or effect error helpers such as `F.raiseUnless` and `F.raiseWhen`. Keep effectful validation deferred.
- Do not use `import cats.syntax.all.*`. Use individual imports where necessary.

## Database Schema

MongoDB collections (database name: "currexx"):
- **users** - User accounts with authentication
- **sessions** - Active user sessions
- **monitors** - Scheduled market monitoring jobs
- **signals** - Detected trading signals (events only, not levels)
- **market-state** - Current semantic market state per currency pair
- **trade-orders** - Executed trade orders
- **order-statuses** - The broker's answer to every order sent, whether or not it was placed
- **settings** - Signal and trade configuration per user
- **log-events** - Application logs

Audit fields, all optional so that older documents still decode, and none returned by an endpoint:
- A stored signal has an `origin`: the market-data feed, the number of candles in the window and the configuration revision it was read from. `SignalRepository.saveAll` takes it with the signals; it is not part of `Signal`.
- An order status has a `trigger` when a trading rule made the order: the trade action, the signal candle and the configuration revision. A pending order keeps them, so a retried order has the trigger of the order it retries, and a flip that was reduced to its close is still recorded as the flip. Manual orders, profit-limit closes, their retries and positions found already open at the broker have no trigger.
- An order status has a `build` when the `VERSION` environment variable is set and nonempty. The health endpoint also reports it.

## Application Startup

Main entry point: `modules/core/src/main/scala/currexx/core/Application.scala`

Startup sequence:
1. Load configuration from PureConfig
2. Initialize MongoDB connection and HTTP backend
3. Create ActionDispatcher
4. Initialize clients, services (auth, signals, monitors, markets, trades, settings)
5. Create HTTP endpoints (Health, Auth, Signals, Monitors, Markets, Trades, Settings)
6. Dispatch `ResumePendingOrders`, then start ActionProcessor, LogEventProcessor and the HTTP server in parallel. Signal processing waits for preparation outside the pair lock.
7. `ResumePendingOrders` marks stored entries for reconciliation, queues per-pair `ResumePendingOrder` checks, and dispatches `RescheduleAllMonitors`.

## File Naming Conventions

- Domain types: CamelCase files matching type name (User.scala, Monitor.scala)
- Database entities: *Entity.scala (UserEntity.scala)
- Database repositories: *Repository.scala (UserRepository.scala)
- HTTP controllers: *Controller.scala (AuthController.scala)
- Services: *Service.scala (MonitorService.scala)
- Test specs: *Spec.scala (MonitorServiceSpec.scala)
- Package-level definitions: lowercase.scala (json.scala, types.scala, effects.scala)
