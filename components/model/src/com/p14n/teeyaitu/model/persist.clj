(ns com.p14n.teeyaitu.model.persist
  "Saves a fitted XGBoost model (and its walk-forward predictions) under the
  data root, mirroring how dev.research/save-run! records runs: one directory
  per run holding the artefacts plus the git SHA and config that produced it.
  The booster is written as the raw xgboost save-model bytes, so loading it
  back is byte-identical; everything else is EDN."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [com.p14n.teeyaitu.model.train :as train]
            [tablecloth.api :as tc]
            [tech.v3.dataset :as ds])
  (:import (java.nio.file Files)
           (java.time Instant YearMonth ZoneOffset)
           (java.time.format DateTimeFormatter)
           (java.util.concurrent TimeUnit)))

(defn- rows
  "Accepts a dataset or a seq of row maps."
  [x]
  (if (ds/dataset? x) (tc/rows x :as-maps) (vec x)))

(defn git-sha
  "HEAD sha of the enclosing git repo, or nil (outside a repo, or git missing)."
  []
  (try
    (let [p (.start (doto (ProcessBuilder. ^java.util.List ["git" "rev-parse" "HEAD"])
                      (.directory (io/file "."))))]
      (when (and (.waitFor p 5 TimeUnit/SECONDS)
                 (zero? (.exitValue p)))
        (let [out (str/trim (slurp (.getInputStream p)))]
          (when (re-matches #"[0-9a-f]{40}" out) out))))
    (catch Exception _ nil)))

(defn- run-month
  "The <yyyy-mm> directory name (design §Persistence): an explicit YearMonth, or
  any Instant / parseable instant string (run-at) reduced to its UTC month."
  [run-at]
  (cond
    (instance? YearMonth run-at) (str run-at)
    (string? run-at)             (run-month (Instant/parse run-at))
    :else (.format (DateTimeFormatter/ofPattern "yyyy-MM")
                   (.atZone (or run-at (Instant/now)) ZoneOffset/UTC))))

(defn- edn-able-metrics
  "Metrics map with the per-month YearMonth keys of :rank-ic-by-month and
  :quintile-spread-by-month stringified to yyyy-MM, so run.edn stays readable
  EDN after a pprint round-trip."
  [m]
  (into {} (map (fn [[k v]]
                  [k (if (map? v)
                       (into {} (map (fn [[mk mv]] [(str mk) mv])) v)
                       v)]))
        m))

(defn save-model!
  "cfg + fitted (from model/train) + {:keys feature-cols target xgb-opts
  predictions run-at metrics split} -> writes <root>/models/<yyyy-mm>/
  (the month of run-at, an Instant / instant string / YearMonth, defaulting to
  now) containing model.xgb (the booster bytes), run.edn (git sha, config,
  feature columns, target and xgboost options, the metrics map, the training
  window (:split's train/test months), the feature-importance gain report, and
  the EDN-serialisable part of the model map) and, when :predictions is given,
  predictions.edn (:month stored as a yyyy-MM string). Returns the run
  directory path."
  [cfg fitted {:keys [feature-cols target xgb-opts predictions run-at metrics split]}]
  (let [model (:model fitted)
        data  (:model-data model)]
    (when-not (and (map? data) (bytes? (:model-data data)))
      (throw (ex-info "save-model!: expected an xgboost model map (byte-array booster)"
                      {:model-data (some-> data type)})))
    (let [run-dir    (io/file (get-in cfg [:data :root]) "models" (run-month run-at))
          model-file (io/file run-dir "model.xgb")]
      (io/make-parents model-file)
      (with-open [out (io/output-stream model-file)]
        (.write out ^bytes (:model-data data)))
      (spit (io/file run-dir "run.edn")
            (with-out-str
              (pp/pprint {:git/sha      (git-sha)
                          :config       cfg
                          :feature-cols (vec feature-cols)
                          :target       target
                          :xgb-opts     xgb-opts
                          :metrics      (some-> metrics edn-able-metrics)
                          :train-window (some-> split
                                                (update :train-months #(mapv str %))
                                                (update :test-months #(mapv str %)))
                          :feature-importance (train/feature-importance fitted)
                          :saved-at     (str (Instant/now))
                          ;; everything but the booster bytes, which are not
                          ;; EDN-printable; :model/edn is reassembled on load.
                          :model/edn    (update model :model-data dissoc :model-data)})))
      (when predictions
        (spit (io/file run-dir "predictions.edn")
              (with-out-str
                (pp/pprint (mapv #(update % :month str) (rows predictions))))))
      (.getPath run-dir))))

(defn load-model
  "run directory (path returned by save-model!) -> {:keys model run
  predictions}. :model is a model map whose booster bytes are byte-identical to
  the ones saved, ready for model/predict-with-model; :run holds the recorded
  git sha, config, training opts, metrics, train window and feature importance;
  :predictions (when saved) are the stored prediction rows with :month restored
  to a YearMonth."
  [run-dir]
  (let [run-dir  (io/file run-dir)
        run      (edn/read-string (slurp (io/file run-dir "run.edn")))
        booster  (Files/readAllBytes (.toPath (io/file run-dir "model.xgb")))
        preds-f  (io/file run-dir "predictions.edn")]
    (cond-> {:model (assoc-in (:model/edn run) [:model-data :model-data] booster)
             :run   (dissoc run :model/edn)}
      (.isFile preds-f)
      (assoc :predictions (mapv #(update % :month YearMonth/parse)
                                (edn/read-string (slurp preds-f)))))))
