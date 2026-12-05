(ns dev.research
  "Phase 1 research loop at the REPL: Yahoo backfill -> Parquet -> monthly panel ->
  features -> baseline and equal-weight backtests. Start a REPL with `clj -M:dev:test`."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.pprint :as pp]
            [clojure.set :as set]
            [clojure.string :as str]
            [tablecloth.api :as tc]
            [tech.v3.dataset :as ds]
            [com.p14n.teeyaitu.backtest.interface :as backtest]
            [com.p14n.teeyaitu.config.interface :as config]
            [com.p14n.teeyaitu.costs.interface :as costs]
            [com.p14n.teeyaitu.features.interface :as features]
            [com.p14n.teeyaitu.model.interface :as model]
            [com.p14n.teeyaitu.panel.interface :as panel]
            [com.p14n.teeyaitu.price-store.interface :as store]
            [com.p14n.teeyaitu.universe.interface :as universe]
            [com.p14n.teeyaitu.yahoo-client.interface :as yahoo])
  (:import (java.time LocalDate)))

(defn git-sha []
  (let [{:keys [exit out]} (sh/sh "git" "rev-parse" "HEAD")]
    (when (zero? exit) (str/trim out))))

(defn backfill!
  "Fetches Yahoo history for every ticker, checks units, writes Parquet. Returns
  {:ok [...] :failed {ticker reason}}; a ticker that fails the pence check is not written."
  [cfg membership {:keys [from to] :or {from (LocalDate/of 2000 1 1)}}]
  (let [root (get-in cfg [:data :root])]
    (reduce
     (fn [acc ticker]
       (try
         (let [ds (yahoo/fetch-daily ticker (merge (:yahoo cfg) {:from from :to to}))]
           (store/assert-quality! ds)
           (store/write-prices! root ds)
           (println "ok" ticker (tc/row-count ds))
           (update acc :ok conj ticker))
         (catch Exception e
           (println "FAILED" ticker (ex-message e))
           (assoc-in acc [:failed ticker] (merge {:message (ex-message e)} (ex-data e))))))
     {:ok [] :failed {}}
     (universe/tickers membership))))

(defn load-sonia
  "Reads a Bank of England SONIA CSV export (DATE,IUDSOIA) saved under the data root."
  [cfg]
  (let [f (io/file (get-in cfg [:data :root]) "sonia" "IUDSOIA.csv")]
    (when-not (.exists f)
      (throw (ex-info "Download SONIA (series IUDSOIA) from the Bank of England database as CSV"
                      {:expected (.getPath f)})))
    (costs/sonia-lookup (costs/sonia-series (costs/parse-boe-csv (slurp f))))))

(defn feature-dataset [cfg membership]
  (let [daily (store/read-prices (get-in cfg [:data :root]) {:sources #{:yahoo}})]
    (features/build (panel/monthly-panel daily (:features cfg))
                    {:member? #(universe/member? membership %1 %2)})))

(defn- run-record
  [membership]
  {:at (str (java.time.Instant/now))
   :git-sha (git-sha)
   :survivorship-biased? (universe/survivorship-biased? membership)
   :membership (select-keys membership [:index :as-of :source])})

(defn baseline-report
  "Baseline 12-1 momentum vs equal weight, net of costs, with a reproducibility record."
  [cfg membership feature-ds sonia]
  (let [report (backtest/compare-strategies
                feature-ds
                (merge (:portfolio cfg)
                       {:costs    (:costs cfg)
                        :sonia    sonia
                        :warnings [(universe/survivorship-warning membership)]}))]
    (assoc report :run (run-record membership))))

(defn panel-months
  "Sorted distinct panel months (java.time.YearMonth) from the feature dataset."
  [feature-ds]
  (vec (sort (distinct (keep :month (tc/rows feature-ds :as-maps))))))

(defn model-scored-rows
  "Runs the walk-forward XGBoost over the panel and joins the out-of-sample
  predictions back onto the feature rows as :score. Only the model's
  out-of-sample months are kept, so every strategy in the comparison is
  simulated over identical months. The variant comes from (:model cfg):
  :model-type :xgboost/regression (score: predicted target) or
  :xgboost/classification (score: predicted probability of class 1)."
  [cfg feature-ds]
  (let [{:keys [target model-type walk-forward xgb]} (:model cfg)
        splits (model/walk-forward (panel-months feature-ds) walk-forward)
        opts   {:feature-cols features/model-feature-cols
                :target target
                :xgb-opts (assoc xgb :model-type (or model-type :xgboost/regression))}
        ;; trains each split directly (rather than run-walk-forward) so the
        ;; final split's fitted model is kept for the feature-importance report
        fitted+preds (mapv (fn [split]
                             (let [fitted (model/train feature-ds split opts)]
                               {:fitted fitted
                                :preds (model/predict feature-ds split fitted opts)}))
                           splits)
        preds  (if (empty? fitted+preds)
                 (ds/->dataset {:month [] :ticker [] :prediction [] target []})
                 (tc/order-by (ds/->dataset (mapcat #(tc/rows (:preds %) :as-maps) fitted+preds))
                              [:month :ticker]))
        score  (into {} (map (juxt (juxt :month :ticker) :prediction))
                     (tc/rows preds :as-maps))
        months (set (keep :month (tc/rows preds :as-maps)))]
    {:rows   (->> (tc/rows feature-ds :as-maps)
                  (filter #(months (:month %)))
                  (mapv #(assoc % :score (get score [(:month %) (:ticker %)]))))
      :splits splits
      :preds  preds
      :fitted (-> fitted+preds last :fitted)}))

(defn- scored-months
  "Sorted months of the rows a model-scored-rows result kept."
  [{:keys [rows]}]
  (vec (sort (distinct (map :month rows)))))

(defn- restrict-to-months
  "Keeps only the rows whose month is in months (a set)."
  [rows months]
  (filterv #(months (:month %)) rows))

(defn- variant-report
  "compare-strategies over one variant's scored rows, with the shared
  costs/SONIA/portfolio config and the survivorship warning."
  [cfg membership sonia rows]
  (backtest/compare-strategies
   rows
   (merge (:portfolio cfg)
          {:score-col :score
           :costs     (:costs cfg)
           :sonia     sonia
           :warnings [(universe/survivorship-warning membership)]})))

(defn- metrics-vs-fwd-ret
  "Rank metrics of a variant's scores against the realised 1m forward return,
  so both variants' ranking quality is comparable in one record. The rows carry
  :score and :fwd-ret-1m from the panel; metrics drops rows without either."
  [rows]
  (model/metrics (mapv #(assoc % :prediction (:score %)) rows) :fwd-ret-1m))

(defn model-report
  "Three-way comparison over the model's out-of-sample months: XGBoost-scored
  top quintile vs the 12-1 momentum baseline vs equal weight, net of costs, with
  the same costs/SONIA/portfolio config as the baseline report. Also records the
  walk-forward prediction metrics and the promotion gate outcome."
  ([cfg membership feature-ds sonia]
   (model-report cfg membership feature-ds sonia (model-scored-rows cfg feature-ds)))
  ([cfg membership feature-ds sonia {:keys [rows splits preds fitted]}]
   (let [target  (get-in cfg [:model :target])
         report  (variant-report cfg membership sonia rows)
         promote (backtest/promote? (get-in report [:model :overall])
                                    (get-in report [:baseline :overall])
                                    (get-in cfg [:gate :max-drawdown-multiple]))]
     (assoc report
             :model-config (select-keys (:model cfg) [:model-type :target :walk-forward :xgb])
             :model-metrics (model/metrics preds target)
             :feature-importance (when fitted (model/feature-importance fitted))
             :n-splits (count splits)
             :promote? promote
             :run (run-record membership)))))

(defn model-comparison-report
  "A/B: the design's classifier-first score (XGBoost :xgboost/classification on
  :label-1m, scored by the predicted probability of class 1) vs the regression
  variant (:model-type :xgboost/regression on the configured target), plus the
  12-1 momentum baseline and equal weight, over the months both variants score
  out-of-sample — identical months, costs, SONIA and portfolio config for all
  four. Records each variant's rank IC (own target and vs :fwd-ret-1m) and the
  promotion gate outcome per variant."
  [cfg membership feature-ds sonia]
  (let [reg-cfg (assoc-in cfg [:model :model-type] :xgboost/regression)
        clf-cfg (-> cfg
                    (assoc-in [:model :model-type] :xgboost/classification)
                    (assoc-in [:model :target] :label-1m))
        reg     (model-scored-rows reg-cfg feature-ds)
        clf     (model-scored-rows clf-cfg feature-ds)
        shared  (set/intersection (set (scored-months reg)) (set (scored-months clf)))
        gate    (get-in cfg [:gate :max-drawdown-multiple])
        reg-rep (variant-report cfg membership sonia (restrict-to-months (:rows reg) shared))
        clf-rep (variant-report cfg membership sonia (restrict-to-months (:rows clf) shared))
        baseline (get-in reg-rep [:baseline :overall])]
    {:classifier     (:model clf-rep)
     :regression     (:model reg-rep)
     :baseline       (:baseline reg-rep)
     :equal-weight   (:equal-weight reg-rep)
     :model-metrics  {:classifier (model/metrics (:preds clf) :label-1m)
                      :regression (model/metrics (:preds reg) (get-in cfg [:model :target]))}
     :rank-ic-fwd-ret {:classifier (metrics-vs-fwd-ret (restrict-to-months (:rows clf) shared))
                       :regression (metrics-vs-fwd-ret (restrict-to-months (:rows reg) shared))}
     :promote?       {:classifier (backtest/promote? (get-in clf-rep [:model :overall]) baseline gate)
                      :regression (backtest/promote? (get-in reg-rep [:model :overall]) baseline gate)}
     :n-splits       (count (:splits reg))
     :n-months       (count shared)
     :run            (run-record membership)}))

(defn wf-mode-comparison-report
  "A/B: the design's expanding walk-forward window (§Walk-forward splits —
  train on all months up to each split's train end, :min-history-months from
  :model :walk-forward delaying the first test) vs the shipped fixed-size
  rolling window (:window-mode :rolling, no minimum history), over the months
  both configurations score out-of-sample — identical months, costs, SONIA and
  portfolio config for the model legs, the 12-1 baseline and equal weight.
  Records each configuration's rank IC (own target and vs :fwd-ret-1m), split
  count and the promotion gate outcome."
  [cfg membership feature-ds sonia]
  (let [exp-cfg  (assoc-in cfg [:model :walk-forward :window-mode] :expanding)
        roll-cfg (-> cfg
                     (assoc-in [:model :walk-forward :window-mode] :rolling)
                     (assoc-in [:model :walk-forward :min-history-months] nil))
        exp      (model-scored-rows exp-cfg feature-ds)
        roll     (model-scored-rows roll-cfg feature-ds)
        shared   (set/intersection (set (scored-months exp)) (set (scored-months roll)))
        gate     (get-in cfg [:gate :max-drawdown-multiple])
        exp-rep  (variant-report cfg membership sonia (restrict-to-months (:rows exp) shared))
        roll-rep (variant-report cfg membership sonia (restrict-to-months (:rows roll) shared))
        baseline (get-in roll-rep [:baseline :overall])]
    {:expanding       (:model exp-rep)
     :rolling         (:model roll-rep)
     :baseline        (:baseline roll-rep)
     :equal-weight    (:equal-weight roll-rep)
     :model-metrics   {:expanding (model/metrics (:preds exp) (get-in cfg [:model :target]))
                       :rolling   (model/metrics (:preds roll) (get-in cfg [:model :target]))}
     :rank-ic-fwd-ret {:expanding (metrics-vs-fwd-ret (restrict-to-months (:rows exp) shared))
                       :rolling   (metrics-vs-fwd-ret (restrict-to-months (:rows roll) shared))}
     :promote?        {:expanding (backtest/promote? (get-in exp-rep [:model :overall]) baseline gate)
                       :rolling   (backtest/promote? (get-in roll-rep [:model :overall]) baseline gate)}
     :n-splits        {:expanding (count (:splits exp)) :rolling (count (:splits roll))}
     :n-months        (count shared)
     :run             (run-record membership)}))

(defn- edn-safe
  "Recursively converts java.time.YearMonth map keys to their string form:
  they pprint as unreadable #object forms, which would break the EDN
  round-trip. The monthly rank-IC and quintile-spread series are therefore
  kept in run records with \"YYYY-MM\" keys."
  [x]
  (if (map? x)
    (into {} (map (fn [[k v]] [(if (instance? java.time.YearMonth k) (str k) k)
                                (edn-safe v)]))
          x)
    x))

(defn save-run!
  "Writes a report (without the monthly series) under <root>/runs/ for reproducibility."
  [cfg report]
  (let [strip (fn [r k] (if (get r k) (update r k dissoc :monthly) r))
        report (reduce strip report [:baseline :equal-weight :model :classifier :regression
                                      :expanding :rolling])
        ;; YearMonth map keys pprint as unreadable #object forms; keep the
        ;; monthly rank-IC/quintile-spread series but stringify those keys
        report (cond-> report
                (:model-metrics report)  (update :model-metrics edn-safe)
                (:rank-ic-fwd-ret report) (update :rank-ic-fwd-ret edn-safe))
        f (io/file (get-in cfg [:data :root]) "runs" (str (str/replace (get-in report [:run :at]) ":" "-") ".edn"))]
    (io/make-parents f)
    (spit f (with-out-str (pp/pprint report)))
    (.getPath f)))

(comment
  (def cfg (config/load-config))
  (def membership (universe/load-membership))

  ;; 1. One-off backfill (about 100 requests at 1/s; responses cached under .cache/yahoo)
  (def result (backfill! cfg membership {:from (LocalDate/of 2000 1 1)}))
  (:failed result)

  ;; 2. Panel and features
  (def ds (feature-dataset cfg membership))
  (tc/info ds)

  ;; 3. Baseline backtest (needs data/sonia/IUDSOIA.csv)
  (def sonia (load-sonia cfg))
  (def report (baseline-report cfg membership ds sonia))
  (:warnings report)
  (get-in report [:baseline :overall])
  (get-in report [:equal-weight :overall])
  (save-run! cfg report)

  ;; 4. Walk-forward XGBoost vs baseline vs equal weight on the same months
  (def scored (model-scored-rows cfg ds))
  (:splits scored)
  (def mreport (model-report cfg membership ds sonia scored))
  (:warnings mreport)
  (get-in mreport [:model :overall])
  (get-in mreport [:baseline :overall])
  (get-in mreport [:equal-weight :overall])
  (:model-metrics mreport)
  (:promote? mreport)
  (save-run! cfg mreport)

  ;; 5. Walk-forward window-mode A/B: the design's expanding window vs rolling
  (def wfrep (wf-mode-comparison-report cfg membership ds sonia))
  (get-in wfrep [:expanding :overall])
  (get-in wfrep [:rolling :overall])
  (:promote? wfrep)
  (save-run! cfg wfrep))
