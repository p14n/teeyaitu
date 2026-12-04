(ns com.p14n.teeyaitu.model.interface-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.p14n.teeyaitu.model.interface :as model]
            [tech.v3.dataset :as ds])
  (:import (java.time YearMonth)))

(defn dist
  "Months from a to b (positive when b is later)."
  [a b] (.until ^YearMonth a ^YearMonth b java.time.temporal.ChronoUnit/MONTHS))

(defn almost
  "True when actual matches expected to 1e-12 (doubles from hand-computed values)."
  [expected actual] (< (Math/abs (- (double expected) (double actual))) 1e-12))

(defn months-from
  "n consecutive YearMonths starting at start."
  [start n] (vec (for [i (range n)] (.plusMonths ^YearMonth start (long i)))))

(defn months
  "n consecutive YearMonths starting at 2000-01."
  ([n] (months n 2000 1))
  ([n y m] (months-from (YearMonth/of y m) n)))

(def small {:train-months 12 :test-months 3 :purge-months 3 :label-horizon 3})

(deftest walk-forward-shape
  (let [ms  (months 24)
        sps (model/walk-forward ms small)]
    (testing "window rolls forward by :step-months (defaults to :test-months)"
      (is (= 3 (count sps)))
      (is (every? #(and (seq (:train-months %)) (seq (:test-months %))) sps)))
    (testing "train windows are fixed-size and tests advance by one step"
      (is (every? #(= 12 (count (:train-months %))) sps))
      (is (= (months-from (YearMonth/of 2001 4) 3) (:test-months (first sps))))
      (is (= (months-from (YearMonth/of 2001 7) 3) (:test-months (second sps))))
      (is (= (months-from (YearMonth/of 2001 10) 3) (:test-months (last sps)))))))

(deftest purge-gap-honoured
  (let [ms  (months 24)
        sps (model/walk-forward ms small)]
    (testing "no train month's label window (month + horizon) touches a test month"
      (doseq [{:keys [train-months test-months]} sps
              t train-months
              h (range 1 (inc (:label-horizon small)))
              m test-months]
        (is (neg? (.compareTo (.plusMonths t (long h)) m))
            (str "label of " t " (+" h "m) leaks into test month " m))))
    (testing "the gap is exactly the purge width between train end and test start"
      (doseq [{:keys [train-months test-months]} sps]
        (is (zero? (- (dist (last train-months) (first test-months))
                      (:purge-months small)
                      1)))))))

(deftest order-and-coverage
  (let [ms  (months 24)
        sps (model/walk-forward ms small)]
    (testing "months within each split are ascending"
      (doseq [{:keys [train-months test-months]} sps]
        (is (= train-months (sort train-months)))
        (is (= test-months (sort test-months)))))
    (testing "every train month precedes the split's first test month"
      (doseq [{:keys [train-months test-months]} sps]
        (is (every? #(pos? (dist % (first test-months))) train-months))))
    (testing "input order does not matter"
      (is (= sps (model/walk-forward (reverse ms) small))))
    (testing "every month from the first test start onward is tested exactly once"
      (let [tested (mapcat :test-months sps)]
        (is (= (months-from (YearMonth/of 2001 4) 9) tested))))))

(deftest configurable-step-and-gap
  (let [sps (model/walk-forward (months 30)
                                {:train-months 12 :test-months 3 :step-months 6
                                 :purge-months 6 :label-horizon 3})]
    (testing "a wider purge pushes the first test start later"
      (is (= (months-from (YearMonth/of 2001 7) 3) (:test-months (first sps)))))
    (testing "step larger than test window leaves months between folds untested"
      (is (= 2 (count sps)))
      (is (= (months-from (YearMonth/of 2002 1) 3) (:test-months (second sps)))))))

(deftest purge-must-cover-label-horizon
  (testing "purge narrower than the label horizon is rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"purge"
                          (model/walk-forward (months 24)
                                              {:train-months 12 :test-months 3
                                               :purge-months 2 :label-horizon 3}))))
  (testing "purge defaults to the label horizon"
    (let [sps (model/walk-forward (months 24) {:train-months 12 :test-months 3 :label-horizon 3})]
      (is (= 3 (count sps)))
      (is (= (months-from (YearMonth/of 2001 4) 3) (:test-months (first sps)))))))

;; --- Window mode and minimum history (design §Walk-forward splits) --------------------

(deftest expanding-window-geometry
  (let [ms  (months 24)
        sps (model/walk-forward ms (assoc small :window-mode :expanding))]
    (testing "train windows grow from the panel start, tests advance as in rolling mode"
      (is (= 3 (count sps)))
      (is (= (months 12) (:train-months (first sps))))
      (is (= (months 15) (:train-months (second sps))))
      (is (= (months 18) (:train-months (last sps))))
      (is (= (mapv :test-months (model/walk-forward ms small))
             (mapv :test-months sps))
          "the same anchors and step as :rolling, so only the train windows differ"))
    (testing "the default is the shipped fixed-size rolling window"
      (is (= (model/walk-forward ms small)
             (model/walk-forward ms (assoc small :window-mode :rolling)))))))

(defn assert-no-train-test-overlap
  "The shared invariants of every walk-forward split, in either window mode."
  [sps opts]
  (doseq [{:keys [train-months test-months]} sps]
    (testing "no train month's label window touches a test month"
      (doseq [t train-months
              h (range 1 (inc (:label-horizon opts)))
              m test-months]
        (is (neg? (.compareTo (.plusMonths t (long h)) m))
            (str "label of " t " (+" h "m) leaks into test month " m))))
    (testing "the gap is exactly the purge width between train end and test start"
      (is (zero? (- (dist (last train-months) (first test-months))
                    (:purge-months opts)
                    1))))
    (testing "months within each split are ascending and train precedes test"
      (is (= train-months (sort train-months)))
      (is (= test-months (sort test-months)))
      (is (every? #(pos? (dist % (first test-months))) train-months))))
  (testing "test windows never overlap and cover their months exactly once"
    (let [tested (mapcat :test-months sps)]
      (is (= (count tested) (count (distinct tested))))
      (is (= tested (sort tested))))))

(deftest overlap-invariants-both-modes
  (let [opts {:train-months 12 :test-months 3 :step-months 6
              :purge-months 3 :label-horizon 3}]
    (testing ":rolling keeps the purge gap and no-overlap guarantees"
      (assert-no-train-test-overlap (model/walk-forward (months 40) opts) opts))
    (testing ":expanding keeps the same guarantees over growing train windows"
      (assert-no-train-test-overlap (model/walk-forward (months 40)
                                                        (assoc opts :window-mode :expanding))
                                   opts))))

(deftest min-history-months-delays-first-split
  (testing "without a minimum, the first test month is 16 months after the start"
    (is (= (YearMonth/of 2001 4)
           (first (:test-months (first (model/walk-forward (months 30) small)))))))
  (testing ":min-history-months pushes the first split's test start back to honour it"
    (let [sps (model/walk-forward (months 30) (assoc small :min-history-months 17))]
      (is (= (YearMonth/of 2001 7) (first (:test-months (first sps)))))
      (is (every? #(<= 17 (dist (YearMonth/of 2000 1) %))
                  (mapcat :test-months sps)))))
  (testing ":expanding honours the minimum with a longer first train window"
    (let [sps (model/walk-forward (months 30)
                                  (assoc small :window-mode :expanding :min-history-months 17))]
      (is (= 15 (count (:train-months (first sps)))))
      (is (= (months 15) (:train-months (first sps))))
      (is (= (YearMonth/of 2001 7) (first (:test-months (first sps)))))))
  (testing "a minimum larger than the panel yields no splits"
    (is (= [] (model/walk-forward (months 30) (assoc small :min-history-months 40))))))

(deftest window-mode-and-min-history-validation
  (testing "an unknown window mode is rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":window-mode"
                          (model/walk-forward (months 24) (assoc small :window-mode :sliding))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #":window-mode"
                          (model/walk-forward (months 24) (assoc small :window-mode "expanding")))))
  (testing "non-positive or fractional minimum history is rejected, nil is allowed"
    (doseq [bad [0 -1 12.5 "96"]]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":min-history-months"
                            (model/walk-forward (months 24) (assoc small :min-history-months bad)))))
    (is (= 3 (count (model/walk-forward (months 24) (assoc small :min-history-months nil)))))))


(deftest degenerate-inputs
  (testing "no months -> no splits"
    (is (= [] (model/walk-forward [] small))))
  (testing "too few months for even one split -> no splits"
    (is (= [] (model/walk-forward (months 15) small)))
    (is (= [] (model/walk-forward (months 15) (assoc small :train-months 14)))))
  (testing "exactly enough for one split"
    (is (= 1 (count (model/walk-forward (months 18) small)))))
  (testing "non-positive windows are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"train"
                          (model/walk-forward (months 24) (assoc small :train-months 0))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"test"
                          (model/walk-forward (months 24) (assoc small :test-months 0))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"step"
                          (model/walk-forward (months 24) (assoc small :step-months -1)))))
  (testing "non-integer and nil opts are rejected cleanly, not truncated"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"positive integer"
                          (model/walk-forward (months 24) (assoc small :train-months 12.5))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"positive integer"
                          (model/walk-forward (months 24) (assoc small :test-months 3.5))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"positive integer"
                          (model/walk-forward (months 24) (assoc small :label-horizon nil))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"purge"
                          (model/walk-forward (months 24)
                                              (assoc small :purge-months nil)))))
  (testing "duplicate months are rejected"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"duplicate"
                          (model/walk-forward (concat (months 18) [(first (months 1))]) small))))
  (testing "an incomplete final test window is dropped"
    (is (= 1 (count (model/walk-forward (months 20) small))))))

;; --- XGBoost training pipeline -------------------------------------------------------

(defn synthetic-panel
  "n-months x n-tickers synthetic feature panel. :f1/:f2 vary with ticker and
  (periodically) with month; :fwd-ret-1m and :fwd-ret-3m are deterministic
  functions of them, so both are learnable without extrapolating a time trend."
  [n-months n-tickers]
  (vec
   (for [i (range n-months), t (range n-tickers)
         :let [m  (.plusMonths ^YearMonth (YearMonth/of 2000 1) (long i))
               f1 (+ (* 0.1 t) (* 0.05 (Math/sin i)))
               f2 (- (* 0.05 t) (* 0.02 (Math/cos i)))]]
     {:month m
      :ticker (keyword (str "t" t))
      :f1 f1
      :f2 f2
      :fwd-ret-1m (- f1 (* 0.5 f2))
      :fwd-ret-3m (- f1 (* 0.25 f2))})))

(def train-opts
  {:feature-cols [:f1 :f2]
   :target :fwd-ret-1m
   :xgb-opts {:round 40 :eta 0.2 :max-depth 3}})

(deftest xgboost-smoke
  (let [panel  (synthetic-panel 30 5)
        months (sort (distinct (map :month panel)))
        splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
        preds  (model/run-walk-forward panel splits train-opts)]
    (testing "one row per ticker per test month, columns for downstream ranking"
      (is (= (* 5 (count (mapcat :test-months splits)))
             (ds/row-count preds)))
      (is (= [:month :ticker :prediction :fwd-ret-1m] (vec (ds/column-names preds))))
      (is (pos? (ds/row-count preds)))
      (is (true? (every? #(instance? YearMonth %) (ds/column preds :month))))
      (is (true? (every? keyword? (ds/column preds :ticker)))))
    (testing "predictions are finite numbers, not one constant"
      (is (true? (every? #(and (double? %) (Double/isFinite ^double %))
                         (ds/column preds :prediction))))
      (is (< 1 (count (distinct (ds/column preds :prediction))))))
    (testing "rows are ordered by month then ticker"
      (is (= (sort-by (juxt :month :ticker) (ds/rows preds :as-maps))
             (ds/rows preds :as-maps))))
    (testing "train/predict work on a single split"
      (let [fitted (model/train panel (first splits) train-opts)
            one    (model/predict panel (first splits) fitted train-opts)]
        (is (contains? fitted :ctx))
        (is (= 30 (ds/row-count one))) ;; 6 test months x 5 tickers
        (is (true? (every? some? (ds/column one :prediction))))))))

(deftest xgboost-learns-synthetic-target
  (testing "on a deterministic target, mean absolute error is small"
    (let [panel  (synthetic-panel 30 5)
          months (sort (distinct (map :month panel)))
          splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
          preds  (model/run-walk-forward panel splits train-opts)
          mae    (/ (transduce (map (fn [r] (Math/abs (- (:prediction r) (:fwd-ret-1m r)))))
                               + 0.0
                               (ds/rows preds :as-maps))
                    (ds/row-count preds))]
      (is (< mae 0.05) (str "MAE too high: " mae)))))

(deftest xgboost-3m-target
  (testing "the 3-month forward return works as target, keeping its own column"
    (let [panel  (synthetic-panel 30 5)
          months (sort (distinct (map :month panel)))
          splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
          preds  (model/run-walk-forward panel splits
                                         (assoc train-opts :target :fwd-ret-3m))]
      (is (= [:month :ticker :prediction :fwd-ret-3m] (vec (ds/column-names preds))))
      (is (true? (every? #(and (double? %) (Double/isFinite ^double %))
                         (ds/column preds :prediction))))
      (is (< 1 (count (distinct (ds/column preds :prediction))))))))

(deftest xgboost-degenerate-inputs
  (let [panel  (synthetic-panel 30 5)
        months (sort (distinct (map :month panel)))]
    (testing "no full split -> empty dataset of predictions"
      (let [preds (model/run-walk-forward panel
                                          (model/walk-forward months {:train-months 40 :test-months 6 :purge-months 3})
                                          train-opts)]
        (is (or (nil? preds) (zero? (ds/row-count preds))))))
    (testing "rows with nil targets are dropped from training without error"
      (let [holed  (update panel 0 assoc :fwd-ret-1m nil)
            splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
            fitted (model/train holed (first splits) train-opts)]
        (is (contains? fitted :ctx))))
    (testing "missing opts keys are rejected"
      (is (thrown? Exception (model/train panel {} {}))))))

;; --- XGBoost classification (the design's classifier-first variant) -------------------

(defn classifier-panel
  "synthetic-panel plus a 0/1 :label-1m: class 1 when f1 crosses 0.3. A
  deterministic, sign-stable function of the features so both classes appear
  in every walk-forward window and the label is learnable."
  [n-months n-tickers]
  (mapv #(assoc % :label-1m (long (if (> (:f1 %) 0.3) 1 0)))
        (synthetic-panel n-months n-tickers)))

(def clf-opts
  {:feature-cols [:f1 :f2]
   :target       :label-1m
   :xgb-opts     {:model-type :xgboost/classification :round 40 :eta 0.2 :max-depth 3}})

(deftest xgboost-classification-smoke
  (let [panel  (classifier-panel 30 5)
        months (sort (distinct (map :month panel)))
        splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
        preds  (model/run-walk-forward panel splits clf-opts)]
    (testing "one row per ticker per test month, the label kept for metrics"
      (is (= (* 5 (count (mapcat :test-months splits)))
             (ds/row-count preds)))
      (is (= [:month :ticker :prediction :label-1m] (vec (ds/column-names preds)))))
    (testing "the score is a probability of class 1: within [0,1] and non-constant"
      (is (true? (every? #(and (double? %) (Double/isFinite ^double %))
                         (ds/column preds :prediction))))
      (is (true? (every? #(<= 0.0 % 1.0) (ds/column preds :prediction))))
      (is (< 1 (count (distinct (ds/column preds :prediction))))))
    (testing "rows are ordered by month then ticker"
      (is (= (sort-by (juxt :month :ticker) (ds/rows preds :as-maps))
             (ds/rows preds :as-maps))))))

(deftest xgboost-classification-learns-label
  (testing "on a learnable label, P(class 1) separates the realised classes"
    (let [panel  (classifier-panel 30 5)
          months (sort (distinct (map :month panel)))
          splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
          preds  (remove #(nil? (:label-1m %)) (ds/rows (model/run-walk-forward panel splits clf-opts) :as-maps))
          mean   (fn [rs] (/ (transduce (map :prediction) + 0.0 rs) (count rs)))
          p0     (mean (remove #(pos? (:label-1m %)) preds))
          p1     (mean (filter #(pos? (:label-1m %)) preds))]
      (is (< p0 (- p1 0.2)) (str "class-1 mean should exceed class-0 by 0.2+: " [p0 p1])))))

(deftest xgboost-classification-replay
  (testing "the pipeline path and the pipeline-free (persisted-model) path agree"
    (let [panel  (classifier-panel 30 5)
          months (sort (distinct (map :month panel)))
          splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
          fitted (model/train panel (first splits) clf-opts)
          live   (model/predict panel (first splits) fitted clf-opts)
          replay (model/predict-with-model panel (first splits) (:model fitted) clf-opts)]
      (is (= (ds/rows live :as-maps) (ds/rows replay :as-maps))))))

(deftest xgboost-classification-rejects-non-binary-target
  (let [panel  (classifier-panel 30 5)
        months (sort (distinct (map :month panel)))
        splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})]
    (testing "a continuous target is rejected before training, not mis-trained"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"binary"
                            (model/train panel (first splits) (assoc clf-opts :target :fwd-ret-1m)))))))

;; --- Metrics -------------------------------------------------------------------------

(require '[clojure.java.io :as io])

(defn preds-ds
  "Prediction rows -> dataset. Each pair is [prediction realised]; month must be
  a YearMonth, all rows sharing it unless months are given per pair."
  ([month pairs] (preds-ds month pairs :fwd-ret-1m))
  ([month pairs target]
   (ds/->dataset
    (mapv (fn [[p r]] {:month month :ticker :t :prediction p target r}) pairs))))

(defn months-preds-ds
  "Like preds-ds but each pair is [month prediction realised]."
  ([triples] (months-preds-ds triples :fwd-ret-1m))
  ([triples target]
   (ds/->dataset
    (mapv (fn [[m p r]] {:month m :ticker :t :prediction p target r}) triples))))

(deftest regression-metrics-hand-computed
  (let [m0 (YearMonth/of 2000 1)]
    (testing "perfect predictions score perfectly"
      (let [m (model/metrics (preds-ds m0 [[1 1] [2 2] [3 3] [4 4]]) :fwd-ret-1m)]
        (is (= 1.0 (:r2 m)))
        (is (zero? (:rmse m)))
        (is (zero? (:mae m)))))
    (testing "a constant offset of +1"
      (let [m (model/metrics (preds-ds m0 [[2 1] [3 2] [4 3]]) :fwd-ret-1m)]
        (is (= 1.0 (:rmse m)))
        (is (= 1.0 (:mae m)))
        (is (= -0.5 (:r2 m))))) ;; SSres 3, SStot 2
    (testing "a non-trivial case: realised [3 1 2] (mean 2), errors -2, 1, 1"
      (let [m (model/metrics (preds-ds m0 [[1 3] [2 1] [3 2]]) :fwd-ret-1m)]
        (is (almost (/ 4 3) (:mae m)))
        (is (= (Math/sqrt 2) (:rmse m)))
        (is (= -2.0 (:r2 m))))))) ;; SSres 6, SStot 2

(deftest rank-ic-hand-computed
  (let [m0 (YearMonth/of 2000 1)]
    (testing "monotone but nonlinear predictions: Spearman 1, Pearson below it"
      (let [m (model/metrics (preds-ds m0 [[1 1] [2 2] [3 3] [10 4]]) :fwd-ret-1m)]
        (is (almost 1.0 (:mean-rank-ic m)))
        (is (< (:mean-ic m) 1.0))))
    (testing "ties get average ranks"
      (let [m (model/metrics (preds-ds m0 [[1 1] [2 2] [2 3] [3 4]]) :fwd-ret-1m)
            rho (double (/ 3 (Math/sqrt 10)))] ;; ranks [1 2.5 2.5 4] vs [1 2 3 4]
        (is (almost rho (:mean-rank-ic m)))
        (is (almost rho (get (:rank-ic-by-month m) m0)))))
    (testing "per-month ICs are averaged across months"
      (let [m1 (YearMonth/of 2000 1), m2 (YearMonth/of 2000 2), m3 (YearMonth/of 2000 3)
            m  (model/metrics
                (months-preds-ds [[m1 1 10] [m1 2 20]   ;; Spearman +1
                                  [m2 1 20] [m2 2 10]    ;; Spearman -1
                                  [m3 5 99]              ;; single row: no ranking signal
                                  ])
                :fwd-ret-1m)]
        (is (zero? (:mean-rank-ic m)))
        (is (= 2 (:n-months m)))
        (is (= 5 (:n-rows m)))
        (is (= {m1 1.0, m2 -1.0} (:rank-ic-by-month m)))))
    (testing "rows without a realised target are dropped"
      (let [m (model/metrics (preds-ds (YearMonth/of 2000 1) [[1 1] [2 2] [3 nil]]) :fwd-ret-1m)]
        (is (= 2 (:n-rows m)))))))

(deftest metrics-degenerate-inputs
  (testing "no usable rows is an error, not a silent NaN"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"prediction"
                          (model/metrics (preds-ds (YearMonth/of 2000 1) [[1 nil] [2 nil]]) :fwd-ret-1m))))
  (testing "unknown target column is an error"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"prediction"
                          (model/metrics (preds-ds (YearMonth/of 2000 1) [[1 1]]) :nope)))))

;; --- Quintile spread and hit rate (design §Evaluation per test year) ----------------

(deftest quintile-spread-hand-computed
  (let [m0 (YearMonth/of 2000 1)]
    (testing "top-minus-bottom quintile mean of the realised target"
      ;; ten rows, q = 2 per side; the two best predictions realise +5/+10, the
      ;; two worst -10/-5, the middle six 0 — spread = 7.5 - (-7.5)
      (let [m (model/metrics
               (preds-ds m0 [[1 -10] [2 -5] [3 0] [4 0] [5 0] [6 0] [7 0] [8 0] [9 5] [10 10]])
               :fwd-ret-1m)]
        (is (almost 15.0 (:mean-quintile-spread m)))
        (is (almost 15.0 (get (:quintile-spread-by-month m) m0)))
        (is (= 1 (:n-spread-months m)))))

    (testing "the spread ranks by prediction, not by realised return"
      (let [m0 (YearMonth/of 2000 1)
            ;; predictions perfectly anti-predict: the top quintile by
            ;; prediction realises the worst returns
            m (model/metrics (preds-ds m0 [[1 9] [2 8] [3 7] [4 6] [5 5] [6 4] [7 3] [8 2] [9 1] [10 0]])
                             :fwd-ret-1m)]
        (is (almost -8.0 (:mean-quintile-spread m))
            "bottom two by prediction mean 8.5, top two 0.5")))

    (testing "months with fewer than five rows carry no spread"
      (let [m0 (YearMonth/of 2000 1), m1 (YearMonth/of 2000 2)
            m  (model/metrics (months-preds-ds [[m0 1 1] [m0 2 2] [m0 3 3] [m0 4 4]
                                                [m1 1 1] [m1 2 2]])
                              :fwd-ret-1m)]
        (is (Double/isNaN (:mean-quintile-spread m)))
        (is (Double/isNaN (:hit-rate m)))
        (is (= 0 (:n-spread-months m)))
        (is (= {} (:quintile-spread-by-month m))))))

  (testing "quintiles use floor(n/5) rows per side"
    (let [m0 (YearMonth/of 2000 1)
          ;; seven rows: one per quintile side
          m (model/metrics (preds-ds m0 [[1 5] [2 2] [3 0] [4 0] [5 0] [6 0] [7 -5]])
                           :fwd-ret-1m)]
      (is (almost -10.0 (:mean-quintile-spread m))))))

(deftest hit-rate-hand-computed
  (testing "share of months with a positive spread"
    (let [m1 (YearMonth/of 2000 1), m2 (YearMonth/of 2000 2), m3 (YearMonth/of 2000 3)
          pos  [[1 1] [2 2] [3 3] [4 4] [5 5] [6 6]]       ;; prediction ascending, target ascending
          neg  [[1 6] [2 5] [3 4] [4 3] [5 2] [6 1]]        ;; prediction ascending, target descending
          flat [[1 3] [2 3] [3 3] [4 3] [5 3] [6 3]]        ;; zero spread: not positive
          m    (model/metrics (months-preds-ds (concat (map (fn [[p r]] [m1 p r]) pos)
                                                       (map (fn [[p r]] [m2 p r]) neg)
                                                       (map (fn [[p r]] [m3 p r]) flat)))
                              :fwd-ret-1m)]
      (is (= 1/3 (:hit-rate m)))
      (is (= 3 (:n-spread-months m)))
      (is (pos? (get (:quintile-spread-by-month m) m1)))
      (is (neg? (get (:quintile-spread-by-month m) m2)))
      (is (zero? (get (:quintile-spread-by-month m) m3))))))

(deftest spread-on-walk-forward-predictions
  (let [panel  (synthetic-panel 30 5)
        months (sort (distinct (map :month panel)))
        splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
        preds  (model/run-walk-forward panel splits train-opts)
        m      (model/metrics preds :fwd-ret-1m)]
    (testing "a learnable target earns a positive mean spread and hit rate in [0,1]"
      (is (= (:n-spread-months m) (count (distinct (map :month (ds/rows preds :as-maps))))))
      (is (pos? (:mean-quintile-spread m)))
      (is (<= 0 (:hit-rate m) 1)))))

;; --- Feature importance (design §Evaluation per test year) ---------------------------

(deftest feature-importance-from-fitted-model
  (let [panel  (synthetic-panel 30 5)
        months (sort (distinct (map :month panel)))
        split  (first (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3}))
        fitted (model/train panel split train-opts)]
    (testing "gain per feature, one entry per feature column"
      (let [fi (model/feature-importance fitted)]
        (is (= (set (:feature-cols train-opts)) (set (keys (:gain fi)))))
        (is (true? (every? #(and (double? %) (not (neg? ^double %))) (vals (:gain fi))))
            "gains are non-negative")
        (is (pos? (:total-gain fi)))
        (is (almost (:total-gain fi) (reduce + (vals (:gain fi)))))))
    (testing "the dominant flag fires when one feature's share exceeds the threshold"
      (let [shares (update-vals (:gain (model/feature-importance fitted))
                                #(/ % (:total-gain (model/feature-importance fitted))))
            top    (val (apply max-key val shares))]
        (is (true? (every? #(<= 0 % 1) (vals shares))))
        (if (> top 0.5)
          (is (true? (:dominant? (model/feature-importance fitted))))
          (is (false? (:dominant? (model/feature-importance fitted)))))
        (is (= (nil? (:dominant-feature (model/feature-importance fitted)))
               (not (:dominant? (model/feature-importance fitted)))))))
    (testing "the threshold is configurable"
      (let [fi (model/feature-importance fitted 0.0)]
        (is (true? (:dominant? fi)))
        (is (some? (:dominant-feature fi)))))))

;; --- Save/load round-trip ------------------------------------------------------------



(defn delete-tree
  "Recursively delete a file or directory, ignoring failures."
  [f]
  (when (.isDirectory ^java.io.File f)
    (run! delete-tree (.listFiles ^java.io.File f)))
  (io/delete-file f true))

(deftest save-load-roundtrip
  (let [root (io/file (System/getProperty "java.io.tmpdir")
                      (str "teeyaitu-model-test-" (java.util.UUID/randomUUID)))
        cfg  {:data {:root (.getPath root)}}
        panel  (synthetic-panel 30 5)
        months (sort (distinct (map :month panel)))
        splits (model/walk-forward months {:train-months 12 :test-months 6 :purge-months 3 :label-horizon 3})
        fitted (model/train panel (first splits) train-opts)
        preds  (model/run-walk-forward panel splits train-opts)
        met    (model/metrics preds :fwd-ret-1m)
        dir    (model/save-model! cfg fitted (assoc train-opts
                                                    :predictions preds
                                                    :metrics met
                                                    :split (first splits)
                                                    :run-at "2026-11-26T22:00:00Z"))
        loaded (model/load-model dir)]
    (try
      (testing "the run directory sits under <data root>/models/<yyyy-mm>"
        (is (= (.getPath (io/file root "models" "2026-11")) dir))
        (is (.isFile (io/file dir "model.xgb")))
        (is (.isFile (io/file dir "run.edn")))
        (is (.isFile (io/file dir "predictions.edn"))))
      (testing "run.edn records the git sha, config, training opts, metrics, train window and importance"
        (let [run (:run loaded)]
          (is (re-matches #"[0-9a-f]{40}" (str (:git/sha run))))
          (is (= cfg (:config run)))
          (is (= (:feature-cols train-opts) (:feature-cols run)))
          (is (= (:target train-opts) (:target run)))
          (is (= (:xgb-opts train-opts) (:xgb-opts run)))
          (is (= (dissoc met :rank-ic-by-month :quintile-spread-by-month)
                 (dissoc (:metrics run) :rank-ic-by-month :quintile-spread-by-month))
              "the metrics map round-trips (sans the per-month YearMonth maps)")
          (is (true? (every? string? (concat (keys (:rank-ic-by-month (:metrics run)))
                                             (keys (:quintile-spread-by-month (:metrics run))))))
              "per-month metric keys are stored as yyyy-MM strings, readable EDN")
          (is (= (mapv str (:train-months (first splits)))
                 (get-in run [:train-window :train-months])))
          (is (= (mapv str (:test-months (first splits)))
                 (get-in run [:train-window :test-months])))
          (is (= (set (:feature-cols train-opts))
                 (set (keys (:gain (:feature-importance run)))))
              "the sidecar carries the gain report")))
      (testing "the loaded model reproduces the in-memory predictions exactly"
        (let [live   (model/predict panel (first splits) fitted train-opts)
              replay (model/predict-with-model panel (first splits) (:model loaded) train-opts)]
          (is (= (ds/rows live :as-maps) (ds/rows replay :as-maps)))))
      (testing "saved predictions load back row-identical"
        (is (= (ds/rows preds :as-maps) (:predictions loaded))))
      (testing "the booster bytes survive a second round-trip byte-identically"
        (let [dir2 (model/save-model! cfg {:model (:model loaded)}
                                       (assoc train-opts
                                              :predictions preds
                                              :run-at (YearMonth/of 2026 12)))
              b1   (java.nio.file.Files/readAllBytes (.toPath (io/file dir "model.xgb")))
              b2   (java.nio.file.Files/readAllBytes (.toPath (io/file dir2 "model.xgb")))]
          (is (= (.getPath (io/file root "models" "2026-12")) dir2))
          (is (java.util.Arrays/equals ^bytes b1 ^bytes b2))))
      (finally
        (delete-tree root)))))
