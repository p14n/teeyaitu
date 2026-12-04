(ns com.p14n.teeyaitu.model.train
  "XGBoost over the monthly feature panel, trained per walk-forward split via
  metamorph.ml. Option keys follow scicloj.ml.xgboost: boosting rounds are
  :round (there is no :iterations option), plus :eta, :max-depth, :lambda,
  :alpha, :subsample, :gamma, :min-child-weight, :early-stopping-round.
  :model-type selects the variant: :xgboost/regression (reg:squarederror, the
  default) or :xgboost/classification on a 0/1 target, scored by the predicted
  probability of class 1."
  (:require [scicloj.metamorph.core :as mm]
            [scicloj.metamorph.ml :as ml]
            [scicloj.ml.xgboost] ;; require for side effect: registers :xgboost/* model types
            [tablecloth.api :as tc]
            [tech.v3.dataset :as ds]
            [tech.v3.dataset.metamorph :as ds-mm]))

(def default-xgb-opts
  "Defaults for a monthly momentum panel. :model-type :xgboost/regression is
  XGBoost reg:squarederror; :round is the number of boosting rounds."
  {:model-type :xgboost/regression
   :round 50
   :eta 0.05
   :max-depth 3
   :subsample 0.8
   :lambda 1.0})

(def ^:private classification-model-type :xgboost/classification)

(def ^:private binary-label-map
  "scicloj.ml.xgboost's :xgboost/classification is multi:softprob and needs the
  target column to carry a class->index lookup table (for :num-class at training
  time); at prediction time metamorph.ml exposes one probability column per
  class, named by class index. Classes here are the 0/1 :label-* values."
  {:lookup-table {0.0 0, 1.0 1}})

(defn- classification?
  "True when the merged options select the classification variant."
  [xgb-opts]
  (= classification-model-type (:model-type (merge default-xgb-opts xgb-opts))))

(defn- class-1-column
  "Index of the P(class 1) probability column in a metamorph.ml classification
  prediction: the class-1 entry of the fitted model's target lookup table, or
  the canonical {0.0 0, 1.0 1} when the model map carries none."
  [model]
  (or (some #(get-in % [:lookup-table 1.0]) (vals (:target-categorical-maps model)))
      1))

(defn make-pipeline
  "metamorph pipeline that sets the inference target and trains/predicts an
  XGBoost model depending on :metamorph/mode."
  [target xgb-opts]
  (mm/pipeline
   (ds-mm/set-inference-target target)
   (ml/model (merge default-xgb-opts xgb-opts))))

(defn- rows
  "Accepts a dataset or a seq of row maps."
  [panel]
  (if (ds/dataset? panel) (tc/rows panel :as-maps) (vec panel)))

(defn- check-opts!
  [{:keys [feature-cols target]}]
  (when-not (and (seq feature-cols) (keyword? target))
    (throw (ex-info "train: opts need :feature-cols (seq of columns) and :target (keyword)"
                    {:feature-cols feature-cols :target target}))))

(defn- check-binary-target!
  "The classification variant only knows how to score P(class 1) for a 0/1
  target, so anything else is rejected before training rather than mis-trained."
  [target panel-rows]
  (doseq [r panel-rows
          :when (some? (get r target))]
    (when-not (contains? #{0 1 0.0 1.0} (get r target))
      (throw (ex-info "train: classification needs a binary 0/1 target"
                      {:target target :value (get r target)})))))

(defn- complete?
  "True when every feature column holds a value for the row."
  [fcols r]
  (every? #(some? (get r %)) fcols))

(defn- fitted-model
  "Pulls the metamorph.ml model map out of a fitted ctx. ml/model stores it
  under the pipeline step's generated uuid key, so find it by shape."
  [ctx]
  (some (fn [v]
          (when (and (map? v)
                     (contains? v :model-data)
                     (get-in v [:options :model-type]))
            v))
        (vals ctx)))

(defn feature-importance
  "fitted (from train, or a bare model map from load-model) -> XGBoost feature
  importance by gain, via metamorph.ml's explain (which asks the booster for
  its gain score per feature): {:gain {feature gain} :total-gain
  :dominant-feature :dominant-share :dominant?}. :dominant? is true when one
  feature's share of total gain exceeds the threshold (0.5 — the design's
  'flag if one feature dominates'), in which case :dominant-feature and
  :dominant-share name it."
  ([fitted-or-model] (feature-importance fitted-or-model 0.5))
  ([fitted-or-model dominant-threshold]
   (let [model  (if (contains? fitted-or-model :model)
                  (:model fitted-or-model) fitted-or-model)
         explained (ml/explain model {:importance-type "gain"})
         gains  (into {} (map (fn [r] [(:colname r) (double (:gain r))]))
                     (tc/rows explained :as-maps))
         total  (reduce + (vals gains))
         top    (first (sort-by val > gains))
         share  (when (pos? total) (/ (val top) total))
         dominant (and share (> share dominant-threshold))]
     {:gain gains
      :total-gain total
      :dominant-feature (when dominant (key top))
      :dominant-share share
      :dominant? (boolean dominant)})))

(defn train
  "panel + one walk-forward split {:train-months [...]} + opts {:keys
  :feature-cols :target :xgb-opts} -> {:keys :pipe-fn :ctx :model}, a fitted
  metamorph pipeline plus the underlying model map (for persistence and
  inference without the pipeline). Trains on the split's train-month rows that
  have every feature and a non-nil target. With :xgb-opts {:model-type
  :xgboost/classification} the target must be a 0/1 label column."
  [panel {:keys [train-months]} {:keys [feature-cols target xgb-opts] :as opts}]
  (check-opts! opts)
  (let [train-set    (set train-months)
        fcols        (vec feature-cols)
        panel-rows   (->> (rows panel) (filter #(train-set (:month %))))
        _            (when (classification? xgb-opts) (check-binary-target! target panel-rows))
        train-rows   (->> panel-rows
                          (filter #(and (some? (get % target)) (complete? fcols %)))
                          (mapv #(assoc (zipmap fcols (map % fcols))
                                        target
                                        (double (get % target)))))]
    (when (empty? train-rows)
      (throw (ex-info "train: no complete rows in the split's train months"
                      {:train-months train-months :target target})))
    (let [train-ds (if (classification? xgb-opts)
                     ;; :xgboost/classification reads the class->index table off
                     ;; the target column's metadata to set :num-class.
                     (ds/update-column (ds/->dataset train-rows) target
                                       #(vary-meta % assoc :categorical-map binary-label-map))
                     (ds/->dataset train-rows))
          pipe     (make-pipeline target xgb-opts)
          ctx      (pipe {:metamorph/data train-ds :metamorph/mode :fit})
          m        (fitted-model ctx)]
      (when (nil? m)
        (throw (ex-info "train: fitted context holds no metamorph.ml model" {})))
      {:pipe-fn pipe
       :ctx     ctx
       :model   m})))

(defn- prediction-column
  "The column of pred-ds holding the score: the target column for regression,
  the P(class 1) probability column for :xgboost/classification."
  [target model xgb-opts pred-ds]
  (if (classification? xgb-opts)
    (get pred-ds (class-1-column model))
    (get pred-ds target)))

(defn predict
  "panel + one walk-forward split {:test-months [...]} + fitted (from train) +
  opts {:keys :feature-cols :target} -> dataset of {:month :ticker
  :prediction <target>} for every test-month row with a complete feature set.
  The target column carries the realised forward return (regression) or 0/1
  label (classification), nil at the panel edge, kept for downstream ranking
  and metrics. :prediction is the model's score: the predicted target for
  regression, the predicted probability of class 1 for classification."
  [panel {:keys [test-months]} {:keys [pipe-fn ctx model]} {:keys [feature-cols target xgb-opts] :as opts}]
  (check-opts! opts)
  (let [test-set  (set test-months)
        fcols     (vec feature-cols)
        test-rows (vec (filter #(and (test-set (:month %))
                                     (complete? fcols %))
                               (rows panel)))
        empty-ds  (ds/->dataset {:month [] :ticker [] :prediction [] target []})]
    (if (empty? test-rows)
      empty-ds
      ;; The pipeline re-runs set-inference-target in :transform mode, so the
      ;; prediction data must carry the target column; metamorph.ml predicts on
      ;; the non-target (feature) columns only, so its values never matter.
      (let [feature-ds (ds/->dataset
                        (mapv (fn [r]
                                (assoc (zipmap fcols (map r fcols))
                                       target
                                       (double (or (get r target) 0.0))))
                              test-rows))
            pred-ds    (-> (mm/transform-pipe feature-ds pipe-fn ctx) :metamorph/data)
            preds      (vec (prediction-column target model xgb-opts pred-ds))]
        (ds/->dataset
         (mapv (fn [r p]
                 {:month (:month r)
                  :ticker (:ticker r)
                  :prediction (double p)
                  target (some-> (get r target) double)})
               test-rows preds))))))

(defn predict-with-model
  "panel + one walk-forward split {:test-months [...]} + model map (from train's
  :model or load-model) + opts {:keys :feature-cols :target} -> the same shape
  as predict, but runs metamorph.ml's predict directly on the model map, so no
  pipeline or dummy target column is needed. This is the inference path for
  models loaded back from disk."
  [panel {:keys [test-months]} model {:keys [feature-cols target xgb-opts] :as opts}]
  (check-opts! opts)
  (let [test-set  (set test-months)
        fcols     (vec feature-cols)
        test-rows (vec (filter #(and (test-set (:month %))
                                     (complete? fcols %))
                               (rows panel)))
        empty-ds  (ds/->dataset {:month [] :ticker [] :prediction [] target []})]
    (if (empty? test-rows)
      empty-ds
      ;; ml/predict selects (and orders) the model's own :feature-columns, so
      ;; the booster sees features in exactly the training order.
      (let [feature-ds (ds/->dataset (mapv #(zipmap fcols (map % fcols)) test-rows))
            pred-col   (vec (prediction-column target model xgb-opts
                                               (ml/predict feature-ds model)))]
        (ds/->dataset
         (mapv (fn [r p]
                 {:month (:month r)
                  :ticker (:ticker r)
                  :prediction (double p)
                  target (some-> (get r target) double)})
               test-rows pred-col))))))

(defn run-walk-forward
  "panel + splits (from walk-forward) + opts {:keys :feature-cols :target
  :xgb-opts} -> one dataset of out-of-sample predictions over every split's
  test window, ordered by :month then :ticker. Trains a fresh pipeline per
  split; an empty splits sequence yields an empty dataset."
  [panel splits {:keys [feature-cols target xgb-opts] :as opts}]
  (check-opts! opts)
  (let [pred-rows (mapcat #(tc/rows % :as-maps)
                          (mapv (fn [split]
                                  (let [fitted (train panel split opts)]
                                    (predict panel split fitted opts)))
                                splits))]
    (if (empty? pred-rows)
      (ds/->dataset {:month [] :ticker [] :prediction [] (:target opts) []})
      (tc/order-by (ds/->dataset pred-rows) [:month :ticker]))))
