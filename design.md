ML Momentum Trading System: Implementation Guide
21 Oct 2026 · @Dean Chapman
Purpose and principles

Build a Clojure system that ranks FTSE 100 shares by momentum each night, trains an XGBoost model monthly, and backtests every model against a plain momentum baseline after spread-bet costs. It is written for Agents to implement step by step; each section states what to build and how to check it.
The system produces signals only. It never places trades, and it never stores or sends IG credentials except through AWS Secrets Manager.
These rules come from the research discussion and apply to every component:
• Baseline first. A model ships only if it beats 12-minus-1 momentum out of sample, after costs.
• No look-ahead. Every feature on date t uses data dated t or earlier; targets use data after t only.
• Point-in-time universe. Train on the stocks that were in the index on each date, not today's list. Until that data exists, label all results as survivorship-biased.
• Split by time, never by row. Walk-forward splits with a purge gap equal to the target horizon.
• Costs are part of the return. Spreads and overnight funding on longs are charged in every backtest.
• Relative, not absolute. Features are ranked across stocks per date; the target is return versus that date's median.

#### Architecture

One Polylith workspace holds all logic as components; two thin Lambda bases expose it, and a third base deploys the Step Functions state machines. Research and backtests run from the development project at the REPL, using exactly the same components as production.
Workspace layout (top namespace momentum, deps.edn based, managed with the poly tool):

```text
workspace.edn
deps.edn ; :dev and :test aliases for the development project
components/
  config/
  ig-client/
  yahoo-client/
  price-store/
  universe/
  panel/
  features/
  model/
  backtest/
  costs/
  signals/
bases/
  signals-lambda/
  training-lambda/
  workflows/
projects/
  signals-lambda/
  training-lambda/
  workflows/
development/src/ ; REPL scratch, research notebooks (Clay)
```

| Brick           | Kind      | Responsibility                                                                          | Key dependencies                            |
| :-------------- | :-------- | :-------------------------------------------------------------------------------------- | :------------------------------------------ |
| config          | component | Env vars, S3 bucket names, IG secret ARN, model parameters as EDN aero or plain EDN     |                                             |
| ig-client       | component | IG REST session, market search, daily prices, allowance tracking                        | hato or clj-http, jsonista                  |
| yahoo-client    | component | Daily adjusted history for research backfill                                            | hato, jsonista                              |
| price-store     | component | Read and write the raw daily price table on S3 as Parquet, one file per source per year | tech.ml.dataset Parquet support, AWS SDK v2 |
| universe        | component | Point-in-time index membership and the ticker-to-IG-epic map                            | tablecloth                                  |
| panel           | component | Month-end resampling into one row per ticker per month                                  | tablecloth                                  |
| features        | component | Momentum features, volatility scaling, cross-sectional ranks, targets                   | tablecloth, dtype-next                      |
| model           | component | Walk-forward splits, XGBoost training, model save and load                              | metamorph.ml, scicloj.ml.xgboost            |
| costs           | component | Spread and overnight funding charges per position                                       | none                                        |
| backtest        | component | Portfolio construction, net returns, metrics, baseline comparison                       | tablecloth                                  |
| signals         | component | Score the latest month with the current model, write ranked signal file                 | model, features                             |
| signals-lambda  | base      | Lambda handler for the nightly fetch and score steps                                    | all of the above                            |
| training-lambda | base      | Lambda handler for the monthly retrain and backtest gate                                | model, backtest                             |
| workflows       | base      | Stepwise state-machine definitions and a deploy entry point                             | ai.motiva/stepwise                          |

Every component exposes only an interface namespace. Components hold pure functions over datasets wherever possible; I/O lives in ig-client, yahoo-client and price-store so everything else can be tested from fixtures.
The nightly run writes prices and reads the current model; the monthly run reads prices and replaces the model only when it beats the baseline.

#### Data acquisition

Use Yahoo for the one-off historical backfill and IG for the nightly update, because IG's API caps historical data at about 10,000 price points per week (node-ig-api docs). One daily close for 100 stocks is 100 points a night, which fits easily; 20 years of history for 100 stocks (about 500,000 points) does not.

###### Raw price table

Both clients write the same long-format table to S3 as Parquet, partitioned by source and year (s3://<bucket>/prices/source=ig/year=2026/part.parquet).
| Column | Type | Notes
| :--- | :--- | :---
| :date | LocalDate | Trading date, London time
| :ticker | string | Canonical LSE ticker without suffix, e.g. BARC
| :close | double | In pounds, never pence
| :adj-close | double | Adjusted for splits and dividends (Yahoo); equal to :close for IG
| :volume | double | Optional
| :source | keyword | :yahoo or :ig
| :fetched-at | Instant | For audit and de-duplication

###### Yahoo client (research backfill)

• Yahoo has no official API. Call the unofficial daily chart endpoint over HTTP with the .L suffix (BARC.L), or call the Python yfinance package through libpython-clj if the endpoint changes. Wrap either behind yahoo-client/interface/fetch-daily.
• London prices come back in pence (GBp), so divide by 100. Yahoo has also had periods where a stock's history silently switched between pence and pounds (example report). Add a quality check that flags any one-day move between 95x and 105x or between 1/105 and 1/95, and fails the load until it is fixed.
• Throttle to about one request per second and cache responses locally during development.

###### IG client (nightly update and tradeable universe)

• Authenticate with POST /session using the API key, username and password from Secrets Manager. Keep the returned CST and X-SECURITY-TOKEN headers for the run only; never log them.
• Start against the demo gateway (https://demo-api.ig.com/gateway/deal) and switch to live by config.
• Map each ticker to an IG epic once with the market search endpoint, then store the map in the universe component. Review the map by hand; search results can match the wrong line of stock.
• Fetch the previous session's daily bar with GET /prices/{epic} (version 3, resolution DAY, max 1). IG returns bid, ask and last prices; store the mid as :close and the bid-ask difference in a separate spreads table for the cost model.
• Read the allowance block in each response and stop the run with a clear error if remaining points fall below 500.
• IG prices are not dividend-adjusted. Before appending IG closes to Yahoo history, compute returns from each source separately and join on returns, not price levels.

##### Universe

Store index membership as [:ticker :from :to] rows. The first version may use today's constituents with :from set to the start of history, but every backtest report must then print a survivorship warning. Replace it with a point-in-time membership file from a paid provider before trusting any result.
Features and targets
The model sees one row per stock per month-end, with momentum features ranked across that month's stocks and a target of whether the stock beats that month's median over the next 1 or 3 months.

##### Monthly panel

Resample daily prices to the last trading day of each month per ticker, keeping only tickers that are index members on that date. Compute daily volatility before resampling, since monthly returns give too few points for a stable estimate.

```clojure
(ns momentum.panel.core
(:require [tablecloth.api :as tc]))

(defn month-end [daily]
  (-> daily
    (tc/map-columns :month [:date] #(java.time.YearMonth/from %))
    (tc/order-by [:ticker :date])
    (tc/group-by [:ticker :month])
    (tc/last)
    (tc/ungroup)))
```

##### Features

All features at month t use prices dated t or earlier. p(t) is the adjusted month-end close.

| Feature                                          | Definition                                                         | Why                                                              |
| :----------------------------------------------- | :----------------------------------------------------------------- | :--------------------------------------------------------------- |
| :ret-1m                                          | p(t) / p(t-1) - 1                                                  | Short-term reversal, often negative                              |
| :ret-3m                                          | p(t) / p(t-3) - 1                                                  | Medium-term trend                                                |
| :ret-6m                                          | p(t) / p(t-6) - 1                                                  | Medium-term trend                                                |
| :mom-12-1                                        | p(t-1) / p(t-12) - 1                                               | Classic momentum, skips the last month; also the baseline signal |
| :vol-60d                                         | Std of daily log returns over the last 60 trading days, annualised | Risk scaling                                                     |
| :ret-3m-scaled, :ret-6m-scaled, :mom-12-1-scaled | Each return divided by :vol-60d                                    | Comparable across quiet and volatile stocks                      |
| :dist-52w-high                                   | p(t) / max close over 252 days - 1                                 | Trend strength                                                   |

Compute lags inside each ticker's group, ordered by month, and drop rows that lack 13 months of history. Then group by :month and replace each feature with its percentile rank in [0, 1]. Train only on the ranked columns.

##### Targets

• :fwd-ret-1m = p(t+1) / p(t) - 1, and :fwd-ret-3m = p(t+3) / p(t) - 1.
• :excess-1m = :fwd-ret-1m minus that month's cross-sectional median; same for 3m.
• :label-1m = 1 when :excess-1m > 0, else 0. Train a classifier on this first; a regressor on the excess return is a later variant.
• Rows without a forward price (the latest 1 or 3 months) are dropped from training but kept for scoring.
Leakage checks (unit tests in the features component)
• Shuffle all prices after month t and assert every feature at t is unchanged.
• Assert no column name containing fwd or excess reaches the model's feature list.
• Assert ranks are computed per month: the rank of a stock at t must not change when another month's rows are removed.

##### Model training

Train one pooled XGBoost classifier across all stocks and months, inside a metamorph.ml pipeline, and evaluate it only on walk-forward test years it never saw.

##### Pipeline

```clojure
(ns momentum.model.core
(:require
  [scicloj.metamorph.core :as mm]
  [scicloj.metamorph.ml :as ml]
  [tech.v3.dataset.metamorph :as ds-mm]
  [scicloj.ml.xgboost])) ; registers the :xgboost/\* model types

(def feature-cols
[:ret-1m :ret-3m-scaled :ret-6m-scaled :mom-12-1-scaled :vol-60d :dist-52w-high])

(defn pipeline [target params]
  (mm/pipeline
    (ds-mm/select-columns (conj feature-cols target))
    (ds-mm/set-inference-target target)
    {:metamorph/id :model}
    (ml/model (merge {:model-type :xgboost/classification} params))))

(defn fit [train-ds target params]
  (mm/fit-pipe train-ds (pipeline target params)))

(defn predict [fitted test-ds target params]
  (mm/transform-pipe test-ds (pipeline target params) fitted))
```

Start with shallow trees and strong regularisation, because the signal is weak and the data small (about 100 stocks x 240 months = 24,000 rows): max depth 2 to 3, learning rate 0.05, 200 to 400 rounds, row and column subsampling around 0.8. Check the exact option keys in the scicloj.ml.xgboost docs rather than guessing them. Use the predicted probability of class 1 as the score.

##### Walk-forward splits

• Expanding window: train on all months up to the end of year Y, test on year Y+1, then roll forward a year.
• Purge gap: drop the last h months of each training window, where h is the target horizon (1 or 3). Overlapping 3-month targets otherwise leak the test period into training.
• First test year: at least 8 years after the data starts.
• Tune parameters only inside the training window (an inner walk-forward), never on test years.
metamorph.ml's evaluation functions accept custom train/test splits, so build the splits as a sequence of {:train ds :test ds} maps from the month column.

##### Evaluation per test year

| Metric                  | How                                                                       | Pass bar (initial)                      |
| :---------------------- | :------------------------------------------------------------------------ | :-------------------------------------- |
| Rank IC                 | Spearman correlation of score vs :excess return, per month, then averaged | Mean above 0.02, positive in most years |
| Top-minus-bottom spread | Mean excess return of top quintile minus bottom quintile                  | Above the 12-1 momentum baseline        |
| Hit rate                | Share of months with a positive spread                                    | Reported, no bar                        |
| Feature importance      | XGBoost gain per feature                                                  | Reported; flag if one feature dominates |

##### Persistence

Save each production model to S3 as models/<yyyy-mm>/model.bin with a sidecar meta.edn (feature list, params, training window, metrics, git SHA). Add a round-trip test: a saved and reloaded model must give identical scores on a fixture dataset.

##### Backtesting

Every backtest compares three portfolios on identical walk-forward test months, net of spread-bet costs: the XGBoost model, the plain 12-minus-1 momentum baseline, and an equal-weight portfolio of all members.

##### Portfolio construction

• Rebalance at each month-end close, using only that month's scores.
• Long-only first: hold the top quintile (about 20 stocks). A long-short variant (short the bottom quintile) is a later option.
• Weight positions by inverse :vol-60d, scaled so the portfolio targets a fixed annual volatility (default 15%), with a cap of 10% of capital per stock.
• For the 3-month horizon, run three overlapping sleeves, each rebalanced every third month and staggered by one month, so a third of the book turns over monthly.
• Track positions and weights explicitly, so turnover and costs come from actual trades rather than assumptions.

# Cost model (costs component)

IG's published formula for daily-funded share spread bets charges each night: bet size x price x (admin fee +/- SONIA) / 365 (IG overnight funding). Longs pay SONIA plus the fee; shorts receive SONIA minus the fee and may also pay a borrow charge.

| Cost            | Rule                                                              | Config key, default                                                          |
| :-------------- | :---------------------------------------------------------------- | :--------------------------------------------------------------------------- |
| Spread          | Half the bid-ask spread on every buy and sell, on traded notional | :spread-bps, 10 per side until IG spreads are recorded, then measured values |
| Funding, longs  | Notional x (SONIA + fee) / 365 per calendar night held            | :funding-fee, 0.025 (confirm against IG's current rate)                      |
| Funding, shorts | Notional x (SONIA - fee) / 365, a credit when positive            | Same fee                                                                     |
| Borrow, shorts  | Flat annual rate on short notional                                | :borrow-rate, 0.005                                                          |
| Slippage        | Extra cost on top of the spread                                   | :slippage-bps, 5                                                             |

Load daily SONIA from the Bank of England's published series into a small table; do not hard-code one rate across history. Weekend nights count, so a month held costs about 30 nights of funding.

##### Metrics and the promotion gate

Report per year and overall: annual return, volatility, Sharpe ratio, maximum drawdown, monthly turnover, and cost drag (gross minus net return). Also report the share of months the model beat the baseline.
A new model is promoted to production only if, over the full walk-forward period, its net Sharpe beats the baseline's and its maximum drawdown is no more than 1.25 times the baseline's. Otherwise the nightly job keeps scoring with the previous model, or with the baseline if no model has passed.

##### Sanity tests

• Zero costs plus a perfect-foresight score (the actual :excess return) must produce implausibly high returns; if not, the plumbing is broken.
• Random scores must produce returns close to the equal-weight portfolio minus costs.
• Doubling :spread-bps must lower net returns by roughly turnover x the extra spread.

##### Deployment

Two state machines run on a schedule: a nightly one that updates prices and scores stocks, and a monthly one that retrains, backtests and promotes a model only if it passes the gate. Each step is a Lambda function; Stepwise defines the state machines in EDN and points their task states at the Lambda ARNs.

##### Lambda packaging

• Build one uberjar per Polylith project with tools.build, then package it as a container image on the AWS Lambda Java 21 base image. Container images avoid the zip size limit, which XGBoost's native libraries and the scicloj dependency tree can exceed.
• XGBoost4j loads native code at runtime; if the image lacks OpenMP, install libgomp in the Dockerfile. Add a smoke test that trains a tiny model inside the built image before pushing.
• Each base exposes one handler class via gen-class implementing RequestStreamHandler, reading JSON input and dispatching on a :step key, so one image serves several steps.
• Memory and time: signal steps 1,024 MB, 2-minute timeout; training 4,096 MB, 15-minute timeout (the Lambda maximum). If walk-forward training outgrows 15 minutes, move only that step to an ECS Fargate task and keep the rest unchanged.
• Pass S3 keys between steps, never datasets. Step Functions payloads are small, and S3 keeps every intermediate file for auditing.
• IG credentials live in Secrets Manager; only the signals Lambda's IAM role can read them.

##### State machines with Stepwise

Stepwise's README notes that a task :resource can be a Lambda ARN string as well as one of its own activity keywords (Stepwise), so no long-running activity workers are needed. The workflows base holds the definitions and a -main that calls ensure-state-machine for each.

```clojure
(ns momentum.workflows.core
  (:require [stepwise.core :as stepwise]))

(defn task [arn step next-state]
(cond-> {:type :task
:resource arn
:parameters {:step step :run-date.$ "$.run-date"}
           :result-path (keyword (str "$." step))
:retry [{:error-equals [:States.TaskFailed] :max-attempts 2
:interval-seconds 60 :backoff-rate 2.0}]}
next-state (assoc :next next-state)
(nil? next-state) (assoc :end true)))

(defn nightly [signals-arn]
{:start-at :fetch-prices
:states {:fetch-prices (task signals-arn "fetch-prices" :check-quality)
:check-quality (task signals-arn "check-quality" :score)
:score (task signals-arn "score" :publish)
:publish (task signals-arn "publish" nil)}})

(defn -main [& _]
(let [arn (System/getenv "SIGNALS_LAMBDA_ARN")]
(stepwise/ensure-state-machine :momentum-nightly (nightly arn))))
```

Check the exact EDN keys (:parameters, :result-path, the .$ suffix) against Stepwise's specs before relying on them, since it validates against its own spec of the States Language.

##### Workflows

| State machine     | Steps                                                                                                                      | Schedule (Europe/London)            |
| :---------------- | :------------------------------------------------------------------------------------------------------------------------- | :---------------------------------- |
| momentum-nightly  | fetch-prices from IG, check-quality, score with the current model, publish ranks to S3 (and a rebalance file on month-end) | Weekdays 21:00                      |
| momentum-training | build-panel, walk-forward-train, backtest, gate, promote (copy model to models/current/)                                   | First Saturday of each month, 06:00 |

Create the schedules with EventBridge Scheduler, which supports a time zone, and keep Lambdas, IAM roles, the S3 bucket and schedules in Terraform or CDK. Stepwise owns only the state-machine definitions. Send failures to an SNS topic that emails you.

##### Implementation order

Build research first and deployment last: nothing goes to AWS until the baseline backtest runs end to end at the REPL. Finish each phase with poly test passing and poly check clean.

##### Phase 1: research loop at the REPL

[ ] Create the Polylith workspace (poly create workspace), the development project with Noj, and empty components with interface namespaces.
[ ] yahoo-client and price-store: backfill FTSE 100 daily history to local Parquet. Accept when the pence check passes for every ticker.
[ ] universe: current constituents as the first membership file, with the survivorship warning wired into reports.
[ ] panel and features: month-end panel, features, ranks, targets. Accept when all three leakage tests pass.
[ ] costs and backtest: baseline 12-1 momentum and equal-weight portfolios. Accept when the three sanity tests pass.

##### Phase 2: model

[ ] model: walk-forward splits with the purge gap, XGBoost pipeline, metrics table. Accept when a split test confirms no test month or purged month appears in its training set.
[ ] Compare model against baseline on 1-month and 3-month targets; write results to a Clay notebook in development.
[ ] Persistence round-trip test passes.

##### Phase 3: production path

[ ] ig-client against the IG demo gateway: session, epic map, daily bar, allowance guard. Accept when an integration test fetches one bar per ticker and records spreads.
[ ] signals component and signals-lambda base; build the container image and run the image smoke test locally.
[ ] training-lambda base with the promotion gate.
[ ] workflows base: deploy both state machines with Stepwise to a dev AWS account; infrastructure in Terraform or CDK.
[ ] Run the nightly machine against the demo gateway for two weeks before pointing it at live prices.

##### Rules for Agents while implementing

• Keep components pure where possible and test them with small fixture datasets checked into each component's test folder.
• Never commit credentials, never log IG tokens, and never call IG's trading endpoints; this system produces signals only.
• When a library option or API field is uncertain (XGBoost option keys, Stepwise EDN keys, IG response fields), check the source or docs and add a test, rather than guessing.
• Record every backtest run with its config, git SHA and survivorship status, so results can be reproduced.
Open questions for the owner
• Which paid source will provide point-in-time FTSE membership and delisted prices?
• Long-only, or long-short once the long-only version works?
• 1-month or 3-month target as the primary model?
• Terraform or CDK for the infrastructure?

```

```
