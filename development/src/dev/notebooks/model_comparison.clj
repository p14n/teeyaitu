(ns dev.notebooks.model-comparison
  "Model vs baseline vs equal weight across the recorded backtest runs
  (design §Phase 2: compare the model against the baseline on 1-month AND
  3-month targets and write the results to a Clay notebook in development).

  Every number below is read from a run record under data/runs/ at render
  time; nothing is embedded. Render from the repo root:

    clojure -M:dev:notebook -e \"(require '[scicloj.clay.v2.api :as clay])
      (clay/make! {:source-path \\\"development/src/dev/notebooks/model_comparison.clj\\\"
                   :show false})\""
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [tablecloth.api :as tc]
            [scicloj.kindly.v4.kind :as kind]))

(kind/md
 "# Model vs baseline vs equal weight — recorded runs

 FTSE 100 monthly momentum research, net of spread-bet costs with SONIA funding.
 The XGBoost model is trained walk-forward with a purge gap as wide as the label
 horizon; only its out-of-sample months are simulated, so every strategy in a
 run covers identical months. The 3-month runs hold three staggered sleeves,
 each rebalanced every third month, and the baseline is run with the same sleeve
 structure for a like-for-like horizon comparison; the 1-month runs rebalance
 monthly.")

(kind/hidden
 (do
   (def runs-dir (io/file "data/runs"))

   (def run-files
     (vec (sort (filter #(.endsWith ^String % ".edn")
                        (.list ^java.io.File runs-dir)))))

   (defn read-run [f]
     (edn/read-string (slurp (io/file runs-dir f))))

   (def runs
     "filename -> run record, for every record under data/runs/."
     (into {} (map (fn [f] [f (read-run f)])) run-files))

   (def variant-keys [:model :classifier :regression :expanding :rolling])

   (def variant-label {:model "XGBoost" :classifier "XGBoost classifier"
                       :regression "XGBoost regression"
                       :expanding "XGBoost (expanding)"
                       :rolling "XGBoost (rolling)"})

   ;; Records from 2026-12-04T22:59 onward carry their own :model-config; the
   ;; older ones predate it, so their setup labels come from the handoff notes.
   (def legacy-setup
     {"2026-12-01T08-08-09.158905295Z.edn"
      {:target "fwd-ret-1m" :window "rolling 60m" :sleeves "1"}

      "2026-12-04T19-48-30.464272419Z.edn"
      {:target "label-1m / fwd-ret-1m" :window "rolling 60m" :sleeves "1"}

      "2026-12-04T21-33-14.629841455Z.edn"
      {:target "fwd-ret-1m" :window "rolling 60m" :sleeves "1"}

      "2026-12-04T21-34-14.709377975Z.edn"
      {:target "fwd-ret-1m" :window "expanding, 96m min history" :sleeves "1"}

      "2026-12-04T21-34-53.689224426Z.edn"
      {:target "fwd-ret-1m" :window "expanding vs rolling" :sleeves "1"}})

   (defn setup-of
     "Target/window/sleeve labels for a run record, preferring the record's
     own :model-config over the handoff-derived legacy labels."
     [f rec]
     (if-let [mc (:model-config rec)]
       (let [wf (:walk-forward mc)]
         {:target (name (:target mc))
          :window (str (name (:window-mode wf))
                       (when-let [mh (:min-history-months wf)]
                         (str ", " mh "m min history")))
          :sleeves (str (get-in rec [:config :horizon] 1))})
       (legacy-setup f)))

   (defn variant-metrics
     "Rank-IC metrics for one variant: model-report records carry a flat
     :model-metrics for the :model variant; comparison records map the
     variant key to its metrics."
     [rec vk]
     (if (and (= vk :model) (contains? (:model-metrics rec) :mean-rank-ic))
       (:model-metrics rec)
       (get-in rec [:model-metrics vk])))

   (defn variant-promote? [rec vk]
     (let [p (:promote? rec)]
       (if (map? p) (get p vk) p)))

   (defn pct [x] (when x (format "%.1f%%" (* 100 (double x)))))
   (defn dec2 [x] (when x (format "%.2f" (double x))))
   (defn dec4 [x] (when x (format "%.4f" (double x))))

   (defn- run-id [f] (subs f 0 16))

   (def model-rows
     (vec
      (mapcat
       (fn [[f rec]]
         (keep
          (fn [vk]
            (when-let [o (get-in rec [vk :overall])]
              (let [s (setup-of f rec)
                    m (variant-metrics rec vk)]
                {:run (run-id f)
                 :variant (variant-label vk)
                 :target (:target s)
                 :window (:window s)
                 :sleeves (:sleeves s)
                 :months (:months o)
                 :annual-return (pct (:annual-return o))
                 :sharpe (dec2 (:sharpe o))
                 :max-drawdown (pct (:max-drawdown o))
                 :turnover (dec2 (:monthly-turnover o))
                 :mean-rank-ic (dec4 (:mean-rank-ic m))
                 :promoted (if (variant-promote? rec vk) "yes" "no")})))
          variant-keys))
       runs)))

   (def reference-rows
     (vec
      (mapcat
       (fn [[f rec]]
         (keep
          (fn [[k label]]
            (when-let [o (get-in rec [k :overall])]
              {:run (run-id f)
               :strategy label
               :months (:months o)
               :annual-return (pct (:annual-return o))
               :sharpe (dec2 (:sharpe o))
               :max-drawdown (pct (:max-drawdown o))
               :turnover (dec2 (:monthly-turnover o))}))
          [[:baseline "12-1 momentum baseline"]
           [:equal-weight "Equal weight"]]))
       runs)))

   (def diagnostics-rows
     (vec
      (mapcat
       (fn [[f rec]]
         (keep
          (fn [vk]
            (when-let [m (variant-metrics rec vk)]
              {:run (run-id f)
               :variant (variant-label vk)
               :mean-rank-ic (dec4 (:mean-rank-ic m))
               :mean-ic (dec4 (:mean-ic m))
               :hit-rate (pct (when-let [h (:hit-rate m)] (double h)))
               :mean-monthly-quintile-spread (pct (:mean-quintile-spread m))
               :r2 (dec4 (:r2 m))
               :scored-months (:n-months m)
               :scored-rows (:n-rows m)}))
          variant-keys))
       runs)))

   (def rank-ic-months
     "Per-month rank IC, for the records that carry the monthly series in
     their run record (only records saved after the 2026-12-04T22:59 run do;
     older ones predate persisting it)."
     (vec
      (mapcat
       (fn [[f rec]]
         (let [m (get-in rec [:model-metrics :rank-ic-by-month])]
           (when (map? m)
             (keep (fn [[month ic]]
                     (when (Double/isFinite (double ic))
                       {:month month
                        :target (:target (setup-of f rec))
                        :rank-ic ic}))
                   (sort-by key m)))))
       runs)))

   (def survivorship-warning
     (some (comp first :warnings) (reverse (vals runs))))

   nil))

(kind/md
 "## Recorded runs")

(kind/dataset
 (tc/dataset
  (vec (map (fn [[f rec]]
              {:run (run-id f)
               :recorded-at (subs (str (get-in rec [:run :at])) 0 10)
               :model-variants (str/join
                                ", "
                                (keep #(when (get-in rec [% :overall])
                                         (variant-label %))
                                      variant-keys))
               :months (get-in rec [:baseline :overall :months])
               :git-sha (subs (str (get-in rec [:run :git-sha])) 0 7)})
            runs))))

(kind/md
 "## Model variants vs the reference strategies

 Every row is a recorded model variant, measured net of costs over its own
 out-of-sample months. Equal weight always rebalances monthly.")

(kind/dataset (tc/dataset model-rows))

(kind/dataset (tc/dataset reference-rows))

(kind/md
 "## Model diagnostics

 Ranking quality of each variant's out-of-sample scores against its own target
 (regression: the forward return; classifier: the 0/1 label). The quintile
 spread is the mean monthly top-minus-bottom quintile forward return.")

(kind/dataset (tc/dataset diagnostics-rows))

(kind/md
 "## Rank IC by month

 Spearman rank IC of the score against the realised forward return, per
 out-of-sample month (thin lines); the thick lines are a trailing 12-month
 mean. Only the 1-month and 3-month runs saved on 2026-12-04T22:59 onward
 carry the monthly series in their run record.")

(kind/vega-lite
 {:width 720 :height 300
  :title "Monthly rank IC, 1-month vs 3-month target"
  :data {:values rank-ic-months}
  :transform [{:window [{:op "mean" :field :rank-ic :as :rolling-ic}]
               :groupby [:target] :frame [-11 0]}]
  :layer [{:mark {:type "line" :point false :strokeWidth 0.5 :opacity 0.35}
           :encoding {:x {:field :month :type "ordinal" :axis {:labelOverlap true}}
                      :y {:field :rank-ic :type "quantitative"}
                      :color {:field :target :type "nominal"
                              :sort ["fwd-ret-1m" "fwd-ret-3m"]}}}
          {:mark {:type "line" :point false :strokeWidth 2}
           :encoding {:x {:field :month :type "ordinal" :axis {:labelOverlap true}}
                      :y {:field :rolling-ic :type "quantitative" :title "rank IC"}
                      :color {:field :target :type "nominal"
                              :sort ["fwd-ret-1m" "fwd-ret-3m"]}}}]})

(kind/md
 (let [outcomes (keep identity
                      (mapcat (fn [rec]
                                (map #(variant-promote? rec %) variant-keys))
                              (vals runs)))]
   (if (and (seq outcomes) (every? false? outcomes))
     "**Promotion gate: no recorded model variant passes it.** The gate needs a
 higher Sharpe than the same-run 12-1 momentum baseline and a max drawdown no
 more than 1.25x the baseline's; every recorded variant fails (see the
 `promoted` column above). The 12-1 momentum baseline remains the reference
 strategy."
     "**Promotion gate:** see the `promoted` column above.")))

(kind/md
 (str "## Survivorship caveat\n\n"
      (or survivorship-warning "")
      " — every return recorded in these runs is **overstated and must not be
 trusted as investable**."))
