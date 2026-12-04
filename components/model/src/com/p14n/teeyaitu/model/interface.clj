(ns com.p14n.teeyaitu.model.interface
  (:require [com.p14n.teeyaitu.model.core :as core]
            [com.p14n.teeyaitu.model.metrics :as metrics]
            [com.p14n.teeyaitu.model.persist :as persist]
            [com.p14n.teeyaitu.model.train :as train]))

(def default-opts
  "Five-year train window, two-quarter test window rolling by one test window,
  three-month purge for the 1m/3m forward-return labels."
  core/default-opts)

(defn walk-forward
  "Sorted panel months + opts {:train-months :test-months :step-months
  :purge-months :label-horizon :window-mode :min-history-months} -> vector of
  {:train-months [...] :test-months [...]}. The purge gap (default: the label
  horizon) guarantees no training month's forward-return label window overlaps
  a test month in either window mode. :window-mode :rolling (default) slides a
  fixed-size train window; :expanding (design §Walk-forward splits) grows each
  train window from the panel start. :min-history-months (optional positive
  integer) skips splits whose first test month falls earlier than that many
  months after the panel starts (the design's 96 = first test at least 8 years
  in). Too few months for one full split returns an empty vector."
  ([months] (core/walk-forward months))
  ([months opts] (core/walk-forward months opts)))

(def default-xgb-opts
  "XGBoost regression defaults for the monthly momentum panel. Option keys are
  scicloj.ml.xgboost's: :round is the number of boosting rounds (there is no
  :iterations option)."
  train/default-xgb-opts)

(defn train
  "panel (features dataset, or seq of row maps) + one walk-forward split + opts
  {:keys   :feature-cols :target :xgb-opts} -> {:keys :pipe-fn :ctx :model}, a fitted
  metamorph.ml XGBoost pipeline plus the underlying model map (for
  persistence and pipeline-free inference). Pass features/model-feature-cols as
  :feature-cols and :fwd-ret-1m / :fwd-ret-3m as :target. Only rows in the
  split's train months with every feature and a non-nil target are used."
  [panel split opts] (train/train panel split opts))

(defn predict
  "panel + one walk-forward split + fitted (from train) + opts {:keys
  :feature-cols :target} -> dataset of {:month :ticker :prediction <target>}
  for the split's test months, realised target kept for ranking and metrics."
  [panel split fitted opts] (train/predict panel split fitted opts))

(defn run-walk-forward
  "panel + splits (from walk-forward) + opts {:keys :feature-cols :target
  :xgb-opts} -> concatenated out-of-sample predictions over every split's test
  window, ordered by :month then :ticker. Trains a fresh pipeline per split."
  [panel splits opts] (train/run-walk-forward panel splits opts))

(defn metrics
  "predictions (dataset or seq of {:month :prediction <target>} rows, e.g. from
  run-walk-forward) + target column -> {:r2 :rmse :mae :mean-rank-ic :mean-ic
  :rank-ic-by-month :mean-quintile-spread :hit-rate :quintile-spread-by-month
  :n-rows :n-months :n-spread-months}. R2/RMSE/MAE are pooled over every row
  with a prediction and a realised target; :mean-rank-ic is the per-month
  Spearman correlation between predicted and realised forward returns, averaged
  across months — the primary metric for cross-sectional ranking;
  :mean-quintile-spread is the per-month mean target of the top prediction
  quintile minus the bottom one, averaged across months, and :hit-rate the
  share of months with a positive spread (design §Evaluation per test year).
  Months with fewer than two usable rows carry no ranking signal and are
  excluded from the IC means; months with fewer than five carry no quintiles
  and are excluded from the spread and hit rate."
  [preds target] (metrics/metrics preds target))

(defn feature-importance
  "fitted (from train, or a bare model map from load-model) + optional
  dominant-threshold (default 0.5) -> XGBoost gain importance per feature:
  {:gain {feature gain} :total-gain :dominant-feature :dominant-share
  :dominant?}. :dominant? flags when one feature's gain share exceeds the
  threshold (design §Evaluation per test year: 'flag if one feature
  dominates')."
  ([fitted-or-model] (train/feature-importance fitted-or-model))
  ([fitted-or-model dominant-threshold] (train/feature-importance fitted-or-model dominant-threshold)))

(defn save-model!
  "cfg + fitted (from train) + {:keys feature-cols target xgb-opts predictions
  run-at metrics split} -> writes <data root>/models/<yyyy-mm>/ (the month of
  run-at, an Instant / instant string / YearMonth, defaulting to now) with the
  booster bytes (model.xgb), run.edn (git sha, config, training opts, metrics,
  train window, feature importance) and predictions.edn. Returns the run
  directory path. Mirrors dev.research/save-run!."
  [cfg fitted opts] (persist/save-model! cfg fitted opts))

(defn load-model
  "run directory (path from save-model!) -> {:keys model run predictions}.
  The model's booster bytes load back byte-identically and the model is ready
  for predict-with-model; :run holds the recorded git sha, config and opts."
  [run-dir] (persist/load-model run-dir))

(defn predict-with-model
  "panel + one walk-forward split + model map (from train's :model or
  load-model) + opts {:keys :feature-cols :target} -> the same shape as
  predict, via metamorph.ml's predict directly on the model map. The inference
  path for models loaded back from disk."
  [panel split model opts] (train/predict-with-model panel split model opts))
