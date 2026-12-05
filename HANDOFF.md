# Handoff: teeyaitu momentum signals

Last updated 2026-12-01. The full design is _ML Momentum Trading System Implementation Guide_, saved in the ./design .md. This file covers where implementation stands.

## What this is

A Clojure Polylith workspace (top namespace `com.p14n.teeyaitu`) that ranks FTSE 100 shares by momentum each month. It backtests against a 12-minus-1 momentum baseline after spread-bet costs, and trains an XGBoost model walk-forward. It produces signals only and never places trades.

## Status

| Phase                                            | State                                                                   |
| ------------------------------------------------ | ----------------------------------------------------------------------- |
| 1. Research loop at the REPL                     | **Done** — run record at `data/runs/2026-11-25T22-12-16.083904087Z.edn` |
| 2. Model (walk-forward XGBoost)                  | **Done** — 1m and 3m target comparisons recorded; no model variant beats the baseline (see below and the Clay notebook) |
| 3. Production path (IG, Lambdas, Step Functions) | Not started                                                             |

## Phase 2 outcome (2026-12-01)

The model loop (`dev.research/model-scored-rows` + `model-report`) trains an XGBoost regression per walk-forward split (60-month train, 6-month test, 1-month purge, target `:fwd-ret-1m`) and joins the out-of-sample predictions back onto the feature panel as `:score`. `backtest/compare-strategies` then simulates the XGBoost-scored top quintile, the 12-1 momentum baseline and equal weight over the model's 246 out-of-sample months (2006-08 to 2026-07, 41 splits, 21,690 scored rows) with the same costs/SONIA/portfolio config as the Phase 1 baseline. Run record: `data/runs/2026-12-01T08-08-09.158905295Z.edn`.

| Strategy (246 months, net of costs) | Annual return | Sharpe   | Max drawdown | Monthly turnover |
| ----------------------------------- | ------------- | -------- | ------------ | ---------------- |
| 12-1 momentum baseline              | 4.2%          | **0.53** | 28.9%        | 0.17             |
| XGBoost top quintile                | 1.5%          | 0.22     | 30.5%        | 0.32             |
| Equal weight                        | 3.8%          | 0.32     | 54.5%        | 0.03             |

The model's mean rank IC is 0.0055 (essentially no cross-sectional signal; R2 -0.016), it beats the baseline in only 42% of months, and the promotion gate rejects it (`:promote? false`: lower Sharpe and a larger drawdown). Over the full Phase 1 window the baseline made 3.2% p.a. with Sharpe 0.41. **Conclusion: the XGBoost model is not promoted; the 12-1 momentum baseline remains the reference strategy.** Obvious next experiments: 3-month target (`:fwd-ret-3m` is already wired through the model), rank-IC-aware feature work, and hyperparameter sweeps via `:model :xgb` in `config/defaults.edn`.

Survivorship warning: the FTSE 100 membership list is as of 2025-12-07 and is not point-in-time, so all of these returns are overstated and must not be trusted as investable.

## Classifier-first A/B (2026-12-04)

The design (§Model training) prefers a classifier on `:label-1m` scored by the predicted probability of class 1. `dev.research/model-comparison-report` A/Bs that against the shipped regression over their shared 246 out-of-sample months (same splits, costs, SONIA, portfolio config). Run record: `data/runs/2026-12-04T19-48-30.464272419Z.edn`. Select either variant via `:model :model-type` in `config/defaults.edn` (`:xgboost/classification` needs a 0/1 `:label-*` target; scicloj.ml.xgboost's `:xgboost/classification` is multi:softprob, so the target column carries a class->index table and the score is the class-1 probability column).

| Strategy (246 months, net of costs) | Annual return | Sharpe | Max drawdown | Monthly turnover | Rank IC vs fwd-ret-1m |
| ----------------------------------- | ------------- | ------ | ------------ | ---------------- | --------------------- |
| Classifier (P(class 1) score)        | 1.2%          | 0.18   | 28.4%        | 0.37             | 0.0055                |
| Regression (fwd-ret-1m score)       | 1.5%          | 0.22   | 30.5%        | 0.32             | 0.0055                |
| 12-1 momentum baseline              | 4.2%          | 0.53   | 28.9%        | 0.17             | —                     |
| Equal weight                        | 3.8%          | 0.32   | 54.5%        | 0.03             | —                     |

**Conclusion: the classifier-first recommendation does not beat the regression.** Their rank ICs against the realised forward return are identical to four decimal places (0.0055 both — essentially no cross-sectional signal); the classifier's higher turnover adds cost drag, so it nets slightly worse. Neither passes the promotion gate. The regression matches the 2026-12-01 run, confirming the comparison ran on the same footing.

## Walk-forward window modes (2026-12-04)

The design (§Walk-forward splits) specifies an expanding window: train on all months up to the split's train end, test on the following window, purge gap = target horizon, first test at least 8 years (96 months) after the data starts. `model/walk-forward` now takes `:window-mode` (`:rolling` default — the shipped fixed-size window — or `:expanding`) and `:min-history-months` (skips splits whose first test month falls earlier than that many months after the panel starts); both keep the purge-gap and no-overlap guarantees and are configured via `:model :walk-forward` in `config/defaults.edn`, which now carries the design values (`:window-mode :expanding`, `:min-history-months 96`). `dev.research/wf-mode-comparison-report` A/Bs the two modes over their shared out-of-sample months; both modes share the same anchors, step and test windows, so only the train windows differ. Run records: rolling `data/runs/2026-12-04T21-33-14.629841455Z.edn`, expanding `data/runs/2026-12-04T21-34-14.709377975Z.edn`, comparison `data/runs/2026-12-04T21-34-53.689224426Z.edn`.

Over the 210 shared out-of-sample months (from 2009-02; the rolling run alone starts 2006-02, 246 months):

| Model configuration (210 months, net of costs) | Annual return | Sharpe   | Max drawdown | Monthly turnover | Mean rank IC |
| --------------------------------------------- | ------------- | -------- | ------------ | ---------------- | ------------ |
| Expanding window, 96-month min history       | 3.6%          | **0.47** | 23.8%        | 0.36             | **0.0229**   |
| Rolling 60-month window                      | 3.5%          | 0.46     | 20.4%        | 0.32             | 0.0076       |
| 12-1 momentum baseline (same months)         | 6.3%          | 0.79   | 21.1%        | 0.18             | —            |
| Equal weight (same months)                   | 8.4%          | 0.64   | 27.4%        | 0.03             | —            |

**Conclusion: the expanding window is the better configuration, but neither beats the baseline.** Expanding edges rolling on Sharpe (0.47 vs 0.46) and annual return, and its mean rank IC is ~3x rolling's over identical months (0.0229 vs 0.0076) — more training history gives a materially better-ranked score — at the cost of slightly higher turnover and a larger drawdown. Both configurations still fail the promotion gate against the 12-1 baseline (`:promote? false` both). The expanding default in `defaults.edn` therefore follows the design and the evidence.

Survivorship warning: the FTSE 100 membership list is as of 2025-12-07 and is not point-in-time, so all of these returns are overstated and must not be trusted as investable.

## 3-month target comparison (2026-12-04)

The design (§Phase 2) asks for the model vs baseline comparison on the 3-month target as well as the 1-month one. The 3-month run trains the XGBoost regression on `:fwd-ret-3m` with a 3-month purge (`:label-horizon 3`) and simulates three staggered sleeves (`:portfolio :horizon 3`) — each sleeve rebalances every third month, so both the model and the 12-1 baseline (run with the same sleeve structure) hold positions for a quarter; realised returns stay monthly (`:fwd-ret-1m` mark-to-month). Configured via `:model :target` / `:walk-forward :label-horizon` and `:portfolio :horizon` in `config/defaults.edn`. Run records (same expanding window, 96-month minimum history as the current defaults): 1-month `data/runs/2026-12-04T22-59-34.000894070Z.edn`, 3-month `data/runs/2026-12-04T23-00-17.641017735Z.edn`. Run records now also carry `:model-config` and the per-month rank-IC series (string month keys, so the EDN still round-trips).

| Strategy (210 out-of-sample months, net of costs) | Annual return | Sharpe | Max drawdown | Monthly turnover | Mean rank IC |
| ------------------------------------------------- | ------------ | ------ | ------------ | ---------------- | ------------ |
| XGBoost 3m target, 3 staggered sleeves            | 4.2%         | 0.57   | 16.9%        | 0.11             | **0.0309**   |
| XGBoost 1m target (same config family)            | 3.6%         | 0.47   | 23.8%        | 0.36             | 0.0229       |
| 12-1 momentum baseline (3m sleeves)               | **5.7%**     | **0.70** | 16.4%      | 0.10             | —            |
| Equal weight                                      | 7.0%         | 0.56   | 27.4%        | 0.03             | —            |

**Conclusion: the 3-month target is the better model configuration, but it still does not pass the promotion gate.** Its rank IC is the best recorded (0.0309 vs 0.0229 for the same-window 1m model), its quarterly-rebalanced sleeves cut turnover from 0.36 to 0.11 and the drawdown to 16.9%, and its Sharpe (0.57) is the highest of any model variant so far — but the 12-1 baseline run on the same sleeve structure still beats it on Sharpe (0.70 vs 0.57, `:promote? false`).

The full comparison across every recorded run — model variants (1m/3m targets, rolling/expanding windows, regression/classifier), baselines, equal weight, per-month rank IC and the survivorship caveat, all read live from `data/runs/` — is the Clay notebook `development/src/dev/notebooks/model_comparison.clj`. Render it from the repo root:

```
clojure -M:dev:notebook -e "(require '[scicloj.clay.v2.api :as clay]) (clay/make! {:source-path \"development/src/dev/notebooks/model_comparison.clj\" :show false})"
```

That writes `docs/dev.notebooks.model_comparison.html`. The `:notebook` alias pins `org.scicloj/noj` `2-beta24`, verified against Clojars (latest at 2026-12-04).

Survivorship warning: the FTSE 100 membership list is as of 2025-12-07 and is not point-in-time, so all of these returns are overstated and must not be trusted as investable.

## Phase 2 addendum — accepted deviations from design.md (2026-12-04)

Deliberate divergences between the shipped implementation and the design, with the measured evidence behind each, so the design and the handoff no longer disagree silently:

1. **Regression-first, not classifier-first.** The design (§Model training) prefers a classifier on the binary label scored by P(class 1). The shipped default is the regression on the forward return; the classifier remains selectable via `:model :model-type :xgboost/classification`. Evidence: the A/B over the shared 246 out-of-sample months (`data/runs/2026-12-04T19-48-30.464272419Z.edn`) shows identical ranking quality (mean rank IC 0.0055 vs the realised forward return for both) but the classifier's higher turnover (0.37 vs 0.32) nets it worse (1.2% vs 1.5% p.a., Sharpe 0.18 vs 0.22). Neither passes the gate; the regression is kept as the simpler default with the same signal.
2. **Walk-forward window: rolling shipped first, expanding now the default.** The design (§Walk-forward splits) specifies an expanding window with the first test at least 96 months in. The first Phase 2 releases shipped a fixed 60-month rolling window; `defaults.edn` now carries the design values (`:window-mode :expanding`, `:min-history-months 96`), and `:rolling` stays selectable. Evidence: over the 210 shared out-of-sample months the expanding window edges rolling on Sharpe (0.47 vs 0.46) and triples the mean rank IC (0.0229 vs 0.0076) — more training history ranks better (records `data/runs/2026-12-04T21-33-14…`/`21-34-14…`, comparison `21-34-53…`).
3. **Local persistence layout.** The design assumes S3 from the start; the research phase persists locally under `data/` mirroring the planned S3 layout — Parquet prices under `data/prices/source=*/year=*/`, run records as EDN under `data/runs/`, SONIA under `data/sonia/`. Prices are gitignored (reproducible from the Yahoo backfill) while run records — which carry the backtest `:config`, the model `:model-config`, the git SHA and the survivorship status per the design's recording rule — are committed. A previous data commit was orphaned by a rebase, so price snapshots live in working copies, not the repo.



## Pick up here

1. Phase 3: `signals-lambda`, `training-lambda`, Step Functions workflows (design in the guide), IG price splicing.
2. Optional Phase 2 follow-ups above (feature engineering, hyperparameters — the 3-month target comparison is done, see the Clay notebook).

## Bricks

| Component    | Interface highlights                                                                           | Notes                                                                                                                                 |
| ------------ | ---------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------- |
| config       | `load-config`                                                                                  | `resources/config/defaults.edn`; env overrides `TEEYAITU_DATA_ROOT`, `TEEYAITU_BUCKET`, `IG_SECRET_ARN`, `IG_ENV`                     |
| yahoo-client | `fetch-daily`, `parse-chart`                                                                   | Unofficial v8 chart endpoint; GBp is divided by 100; 1 request/s; cache in `.cache/yahoo`                                             |
| price-store  | `write-prices!`, `read-prices`, `quality-issues`, `assert-quality!`                            | Local Parquet at `<root>/prices/source=*/year=*/part.parquet`; flags ~100x or ~1/100x one-day jumps                                   |
| universe     | `load-membership`, `member?`, `survivorship-warning`                                           | Bundled FTSE 100 list as of 2025-12-07, `:point-in-time? false`; `ig-epics.edn` is empty                                              |
| panel        | `monthly-panel`                                                                                | Daily vol-60d and 52-week high computed before month-end resampling                                                                   |
| features     | `build`, `model-feature-cols`                                                                  | Lags by calendar month, per-month percentile ranks, excess return versus the month's median; keeps `:vol-60d-raw` and `:mom-12-1-raw` |
| costs        | `trade-cost`, `funding-cost`, `parse-boe-csv`, `sonia-lookup`                                  | Defaults: 10 bps spread, 5 bps slippage, 2.5% funding fee, 0.5% borrow                                                                |
| backtest     | `run`, `compare-strategies`, `metrics`, `promote?`                                             | Long-only top quintile, inverse-vol weights, 15% target vol, 10% cap, staggered sleeves for horizon > 1                               |
| model        | `walk-forward`, `train`, `predict`, `run-walk-forward`, `metrics`, `save-model!`, `load-model` | metamorph.ml XGBoost regression, walk-forward with purge gap (rolling or expanding window modes, optional minimum history), rank-IC metrics, booster persistence                                    |

There are no bases or projects yet. Those arrive in Phase 3: `signals-lambda`, `training-lambda`, `workflows`.

## Tests (green under `clojure -M:poly test :dev`)

- **features:** shuffling future prices leaves features unchanged; no target columns in the feature list; ranks are computed per month
- **panel:** shuffling future daily prices leaves daily stats unchanged
- **backtest:** perfect foresight looks implausibly good; random scores match equal weight before costs; doubling the spread lowers returns by about traded notional times the extra spread; the gate; sleeves; caps
- **model:** walk-forward split geometry and option validation (purge-gap and no-overlap invariants in both window modes, minimum-history delay); training/prediction through walk-forward for the 1m and 3m targets; regression and rank-IC metrics; save/load round-trip
- **price-store:** pence/pounds check and Parquet round trip
- **yahoo-client:** parsing
- **costs:** formulas and SONIA CSV parsing
- **universe:** membership windows
- **config:** defaults and overrides
- **research (dev):** prediction join, report shapes, and `save-run!` round-trip (monthly series stripped; per-month rank-IC persisted with `YYYY-MM` string keys)

## Assumptions to revisit

- **Target vol:** scaling assumes perfect correlation (Σ w·σ), which is conservative, so realised vol will usually come in below target.
- **Funding nights:** counted from the month-end date to the end of the next month.
- **Missing returns:** a held stock with no forward return counts as 0% and is counted in `:missing-returns`.
- **Sharpe:** computed on net returns with no risk-free deduction, because funding already charges SONIA.
- **Equal-weight portfolio:** rebalances every month and also pays costs.
- **Backfill:** uses `:adj-close` from Yahoo only. Splicing IG closes onto Yahoo history (joining on returns) is Phase 3.
- **Noj:** sits under the `:notebook` alias (Clay notebooks); version `2-beta24`, verified against Clojars at 2026-12-04.

## Open questions (from the guide)

- Which paid source will provide point-in-time FTSE membership and delisted prices?
- Long-only, or long-short?
- 1-month or 3-month target as the primary model? (Measured 2026-12-04: the 3-month target ranks better — mean rank IC 0.031 vs 0.023, Sharpe 0.57 vs 0.47 under the same expanding window — and turns over far less, but neither passes the gate, so the baseline remains the reference.)
- Terraform or CDK?

## Housekeeping

- `.cpcache/teeyaitu-phase1.tgz` and `.cpcache/readme-section.md` were only used to transfer files and can be deleted.
- `.clj-kondo/` is untracked; add it to `.gitignore` or commit its config as you prefer.
- `tref/` is the 2013 Leiningen prototype, kept for reference.
