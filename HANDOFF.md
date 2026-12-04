# Handoff: teeyaitu momentum signals

Last updated 2026-12-01. The full design is _ML Momentum Trading System Implementation Guide_, saved in the ./design .md. This file covers where implementation stands.

## What this is

A Clojure Polylith workspace (top namespace `com.p14n.teeyaitu`) that ranks FTSE 100 shares by momentum each month. It backtests against a 12-minus-1 momentum baseline after spread-bet costs, and trains an XGBoost model walk-forward. It produces signals only and never places trades.

## Status

| Phase                                            | State                                                                   |
| ------------------------------------------------ | ----------------------------------------------------------------------- |
| 1. Research loop at the REPL                     | **Done** — run record at `data/runs/2026-11-25T22-12-16.083904087Z.edn` |
| 2. Model (walk-forward XGBoost)                  | **Done** — comparison run, model does not beat the baseline (see below) |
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


## Pick up here

1. Phase 3: `signals-lambda`, `training-lambda`, Step Functions workflows (design in the guide), IG price splicing.
2. Optional Phase 2 follow-ups above (3-month target, feature engineering, hyperparameters).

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

## Assumptions to revisit

- **Target vol:** scaling assumes perfect correlation (Σ w·σ), which is conservative, so realised vol will usually come in below target.
- **Funding nights:** counted from the month-end date to the end of the next month.
- **Missing returns:** a held stock with no forward return counts as 0% and is counted in `:missing-returns`.
- **Sharpe:** computed on net returns with no risk-free deduction, because funding already charges SONIA.
- **Equal-weight portfolio:** rebalances every month and also pays costs.
- **Backfill:** uses `:adj-close` from Yahoo only. Splicing IG closes onto Yahoo history (joining on returns) is Phase 3.
- **Noj:** sits under an optional `:notebook` alias; confirm the version (`2-beta18`) on Clojars.

## Open questions (from the guide)

- Which paid source will provide point-in-time FTSE membership and delisted prices?
- Long-only, or long-short?
- 1-month or 3-month target as the primary model?
- Terraform or CDK?

## Housekeeping

- `.cpcache/teeyaitu-phase1.tgz` and `.cpcache/readme-section.md` were only used to transfer files and can be deleted.
- `.clj-kondo/` is untracked; add it to `.gitignore` or commit its config as you prefer.
- `tref/` is the 2013 Leiningen prototype, kept for reference.
