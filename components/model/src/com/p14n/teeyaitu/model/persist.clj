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
            [tablecloth.api :as tc]
            [tech.v3.dataset :as ds])
  (:import (java.nio.file Files)
           (java.time Instant YearMonth)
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

(defn save-model!
  "cfg + fitted (from model/train) + {:keys feature-cols target xgb-opts
  predictions run-at} -> writes <root>/models/<run-at>/ (run-at defaults to now)
  containing model.xgb (the booster bytes), run.edn (git sha, config, feature
  columns, target and xgboost options, and the EDN-serialisable part of the
  model map) and, when :predictions is given, predictions.edn (:month stored as
  a yyyy-MM string). Returns the run directory path."
  [cfg fitted {:keys [feature-cols target xgb-opts predictions run-at]}]
  (let [model (:model fitted)
        data  (:model-data model)]
    (when-not (and (map? data) (bytes? (:model-data data)))
      (throw (ex-info "save-model!: expected an xgboost model map (byte-array booster)"
                      {:model-data (some-> data type)})))
    (let [run-dir    (io/file (get-in cfg [:data :root]) "models"
                              (str/replace (str (or run-at (Instant/now))) ":" "-"))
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
  git sha, config and training opts; :predictions (when saved) are the stored
  prediction rows with :month restored to a YearMonth."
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
