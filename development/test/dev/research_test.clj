(ns dev.research-test
  "Wiring tests for the Phase 2 model loop in dev.research: prediction join,
  out-of-sample month restriction, the three-way report shape, and save-run!
  stripping. Uses a small synthetic panel so XGBoost trains in seconds."
  (:require [clojure.edn :as edn]
            [clojure.test :refer [deftest is testing]]
            [dev.research :as r]
            [tablecloth.api :as tc])
  (:import (java.time YearMonth)))

(defn synth-panel
  "n-months x n-tickers dataset with the columns the model, features and
  backtest layers expect. The target is a deterministic function of the
  features so it is learnable."
  [n-months n-tickers]
  (tc/dataset
   (vec
    (for [i (range n-months), t (range n-tickers)
          :let [m (.plusMonths (YearMonth/of 2000 1) (long i))
                tick (keyword (str "t" t))
                f1 (Math/sin (+ i t))
                f2 (Math/cos (- i t))]]
      {:month m :ticker tick :date (.atDay m 1)
       :ret-1m f1 :ret-3m-scaled f2 :ret-6m-scaled (- f1 f2)
       :mom-12-1-scaled (* 0.5 f1) :vol-60d f2 :dist-52w-high (* 0.3 f1)
       :mom-12-1 f1 :vol-60d-raw 0.2 :fwd-ret-1m (- f1 (* 0.5 f2))
       :label-1m (long (if (pos? (- f1 (* 0.5 f2))) 1 0))}))))

(def small-cfg
  {:data  {:root "data"}
   :model {:target :fwd-ret-1m
           :walk-forward {:train-months 30 :test-months 6 :label-horizon 1}
           :xgb {:round 20 :eta 0.3 :max-depth 3}}
   :portfolio {:quantile 0.2 :weighting :inverse-vol :target-vol 0.15
               :max-weight 0.1 :max-gross 1.0 :horizon 1}
   :costs {:spread-bps 10 :slippage-bps 5 :funding-fee 0.025 :borrow-rate 0.005}
   :gate {:max-drawdown-multiple 1.25}})

(def fake-membership {:index "TEST" :as-of "2026-01-01" :source "test"})
(def fake-sonia (constantly 0.05))

(deftest panel-months-extraction
  (testing "sorted distinct YearMonths from the feature dataset"
    (let [ds (synth-panel 8 2)]
      (is (= 8 (count (r/panel-months ds))))
      (is (= (sort (r/panel-months ds)) (r/panel-months ds)))
      (is (= 1 (count (r/panel-months (tc/select-rows ds [0 1]))))))))

(deftest model-scored-rows-join
  (let [ds     (synth-panel 48 5)
        scored (r/model-scored-rows small-cfg ds)
        rows   (:rows scored)
        preds  (tc/rows (:preds scored) :as-maps)
        test-months (set (mapcat :test-months (:splits scored)))]
    (testing "every out-of-sample prediction is joined back as :score"
      (is (= (count preds) (count rows)))
      (is (true? (every? #(some? (:score %)) rows)))
      (is (true? (every? #(and (number? (:score %)) (Double/isFinite (double (:score %)))) rows))))
    (testing "rows are restricted to the splits' test months"
      (is (true? (every? #(test-months (:month %)) rows)))
      (is (= (count rows) (* 5 (count test-months)))))
    (testing "a panel too short for one split yields empty rows, not an error"
      (let [short (r/model-scored-rows small-cfg (synth-panel 20 5))]
        (is (empty? (:rows short)))
        (is (empty? (:splits short)))))))

(deftest model-report-shape
  (let [ds    (synth-panel 48 5)
        rep   (r/model-report small-cfg fake-membership ds fake-sonia)
        n     (count (distinct (map :month (:rows (r/model-scored-rows small-cfg ds)))))]
    (testing "three strategies over identical months plus gate and metrics"
      (is (= #{:model :baseline :equal-weight} (-> (select-keys rep [:model :baseline :equal-weight])
                                                   keys set)))
      (is (= n (get-in rep [:model :overall :months])
             (get-in rep [:baseline :overall :months])
             (get-in rep [:equal-weight :overall :months])))
      (is (contains? (dissoc (:model-metrics rep) :rank-ic-by-month) :mean-rank-ic))
      (is (contains? (:model-metrics rep) :mean-quintile-spread)
          "the report carries the quintile spread (design §Evaluation per test year)")
      (is (contains? (:model-metrics rep) :hit-rate))
      (is (map? (:gain (:feature-importance rep)))
          "the report carries the XGBoost gain importance of the final split's model")
      (is (instance? Boolean (:dominant? (:feature-importance rep))))
      (is (pos? (:n-splits rep)))
      (is (instance? Boolean (:promote? rep))))
    (testing "the survivorship warning is carried"
      (is (= 1 (count (:warnings rep))))
      (is (clojure.string/includes? (first (:warnings rep)) "SURVIVORSHIP")))))

(deftest classifier-scored-rows-and-report
  (let [clf-cfg (-> small-cfg
                    (assoc-in [:model :model-type] :xgboost/classification)
                    (assoc-in [:model :target] :label-1m))
        ds      (synth-panel 48 5)
        scored  (r/model-scored-rows clf-cfg ds)]
    (testing "the classifier's :score is the predicted probability of class 1"
      (is (true? (every? #(<= 0.0 % 1.0) (keep :score (:rows scored)))))
      (is (< 1 (count (distinct (keep :score (:rows scored)))))))
    (testing "the three-way report works with classifier scores"
      (let [rep (r/model-report clf-cfg fake-membership ds fake-sonia scored)]
        (is (= #{:model :baseline :equal-weight}
               (-> (select-keys rep [:model :baseline :equal-weight]) keys set)))
        (is (contains? (dissoc (:model-metrics rep) :rank-ic-by-month) :mean-rank-ic))
        (is (instance? Boolean (:promote? rep)))))))

(deftest model-comparison-report-shape
  (let [ds  (synth-panel 48 5)
        rep (r/model-comparison-report small-cfg fake-membership ds fake-sonia)]
    (testing "four strategies over identical months"
      (is (= #{:classifier :regression :baseline :equal-weight}
             (-> (select-keys rep [:classifier :regression :baseline :equal-weight]) keys set)))
      (let [n (get-in rep [:baseline :overall :months])]
        (is (pos? n))
        (is (= n (get-in rep [:classifier :overall :months])
               (get-in rep [:regression :overall :months])
               (get-in rep [:equal-weight :overall :months])))))
    (testing "rank IC for both variants, in each variant's metrics and vs the shared forward return"
      (is (= #{:classifier :regression} (-> (select-keys (:model-metrics rep) [:classifier :regression]) keys set)))
      (is (true? (every? #(contains? (dissoc % :rank-ic-by-month) :mean-rank-ic)
                         (vals (:model-metrics rep)))))
      (is (= #{:classifier :regression} (-> (select-keys (:rank-ic-fwd-ret rep) [:classifier :regression]) keys set))))
    (testing "gate per variant and run record"
      (is (= {:classifier true :regression true}
             (update-vals (:promote? rep) boolean?)))
      (is (pos? (:n-splits rep)))
      (is (contains? (:run rep) :git-sha)))))

(deftest save-run-strips-comparison-record
  (let [rep  (r/model-comparison-report small-cfg fake-membership (synth-panel 48 5) fake-sonia)
        tmp  (str "/tmp/qa-save-comparison-" (System/nanoTime))
        path (r/save-run! (assoc-in small-cfg [:data :root] tmp) rep)
        back (edn/read-string (slurp path))]
    (testing "monthly series are stripped and the per-month ICs keep string keys, so the rest round-trips"
      (is (nil? (some :monthly [(get back :baseline) (get back :equal-weight)
                                (get back :model) (get back :classifier) (get back :regression)])))
      (is (true? (every? #(and (map? (:rank-ic-by-month %))
                                (every? string? (keys (:rank-ic-by-month %))))
                          (concat (vals (:model-metrics back)) (vals (:rank-ic-fwd-ret back)))))
          "per-month IC maps survive everywhere with \"YYYY-MM\" keys")
      (is (= (get-in rep [:classifier :overall :annual-return])
              (get-in back [:classifier :overall :annual-return])))
      (is (= (update-vals (:promote? rep) boolean)
              (update-vals (:promote? back) boolean))))))

(deftest save-run-strips-and-round-trips
  (let [rep    (r/model-report small-cfg fake-membership (synth-panel 48 5) fake-sonia)
        tmp    (str "/tmp/qa-save-run-" (System/nanoTime))
        path   (r/save-run! (assoc-in small-cfg [:data :root] tmp) rep)
        back   (edn/read-string (slurp path))]
    (testing "monthly series are stripped and the per-month ICs keep string keys, so the rest round-trips"
      (is (nil? (some :monthly [(get back :baseline) (get back :equal-weight) (get back :model)])))
      (is (map? (:rank-ic-by-month (:model-metrics back))))
      (is (true? (every? string? (keys (:rank-ic-by-month (:model-metrics back)))))
          "per-month IC map survives with \"YYYY-MM\" keys")
      (is (map? (:quintile-spread-by-month (:model-metrics back)))
          "per-month spread maps survive like the IC maps")
      (is (number? (get-in back [:model-metrics :mean-quintile-spread]))
           "the mean spread and hit rate survive in the run record")
      (is (number? (get-in back [:model-metrics :hit-rate])))
      (is (map? (get-in back [:feature-importance :gain]))
          "the feature-importance report survives the round-trip")
      (is (contains? (:feature-importance back) :dominant?))
      (is (= (:promote? rep) (:promote? back)))
      (is (= (get-in rep [:model :overall :annual-return])
              (get-in back [:model :overall :annual-return])))
      (is (contains? (:run back) :git-sha)))))

;; --- Walk-forward window modes (design §Walk-forward splits) -------------------------

(defn month-idx
  "Months from the synthetic panel's first month (2000-01)."
  [m] (.until ^YearMonth (YearMonth/of 2000 1) ^YearMonth m java.time.temporal.ChronoUnit/MONTHS))

(deftest window-mode-flows-through-model-scored-rows
  (testing ":expanding honours :min-history-months and grows the train window"
    (let [cfg (assoc-in small-cfg [:model :walk-forward :min-history-months] 33)
          ds  (synth-panel 48 5)
          exp (r/model-scored-rows (assoc-in cfg [:model :walk-forward :window-mode] :expanding) ds)]
      (is (= 1 (count (:splits exp)))
          "the too-early anchor is skipped, the last is an incomplete test")
      (is (true? (every? #(<= 33 (month-idx %)) (mapcat :test-months (:splits exp)))))
      (let [train (first (:splits exp))]
        (is (zero? (month-idx (first (:train-months train))))
            "the expanding train window starts at the panel start")
        (is (<= 30 (count (:train-months train)))
            "the first honoured split trains on at least :train-months"))))
  (testing ":rolling slides a fixed-size train window and the minimum history drops out"
    (let [ds   (synth-panel 48 5)
          cfg  (assoc-in small-cfg [:model :walk-forward :min-history-months] 33)
          roll (r/model-scored-rows (-> cfg
                                        (assoc-in [:model :walk-forward :window-mode] :rolling)
                                        (assoc-in [:model :walk-forward :min-history-months] nil))
                                    ds)
          base (r/model-scored-rows small-cfg ds)
          exp  (r/model-scored-rows (assoc-in small-cfg
                                              [:model :walk-forward :window-mode] :expanding) ds)]
      (is (= 2 (count (:splits roll)))
          "no minimum history, so no anchor is skipped")
      (is (= 30 (count (:train-months (first (:splits roll)))))
          "the rolling train window stays fixed-size")
      (is (= (count (:splits base)) (count (:splits exp)))
          "same anchors and step, so both modes test the same months"))))

(deftest wf-mode-comparison-report-shape
  (let [rep (r/wf-mode-comparison-report small-cfg fake-membership (synth-panel 48 5) fake-sonia)]
    (testing "both configurations over identical months plus baseline and equal weight"
      (is (= #{:expanding :rolling :baseline :equal-weight}
             (-> (select-keys rep [:expanding :rolling :baseline :equal-weight]) keys set)))
      (let [n (get-in rep [:baseline :overall :months])]
        (is (pos? n))
        (is (= n (get-in rep [:expanding :overall :months])
              (get-in rep [:rolling :overall :months])
              (get-in rep [:equal-weight :overall :months])))))
    (testing "rank IC, split counts and the gate per configuration"
      (is (= #{:expanding :rolling} (-> (select-keys (:model-metrics rep) [:expanding :rolling]) keys set)))
      (is (= #{:expanding :rolling} (-> (select-keys (:rank-ic-fwd-ret rep) [:expanding :rolling]) keys set)))
      (is (= #{:expanding :rolling} (-> (select-keys (:promote? rep) [:expanding :rolling]) keys set)))
      (is (= {:expanding true :rolling true} (update-vals (:promote? rep) boolean?)))
      (is (= #{:expanding :rolling} (-> (select-keys (:n-splits rep) [:expanding :rolling]) keys set)))
      (is (pos? (:n-months rep)))
      (is (contains? (:run rep) :git-sha)))))

(deftest save-run-strips-wf-mode-comparison
  (let [rep  (r/wf-mode-comparison-report small-cfg fake-membership (synth-panel 48 5) fake-sonia)
        tmp  (str "/tmp/qa-save-wf-" (System/nanoTime))
        path (r/save-run! (assoc-in small-cfg [:data :root] tmp) rep)
        back (edn/read-string (slurp path))]
    (testing "monthly series are stripped and the per-month ICs keep string keys, so the rest round-trips"
      (is (nil? (some :monthly [(get back :expanding) (get back :rolling)
                                (get back :baseline) (get back :equal-weight)])))
      (is (true? (every? #(and (map? (:rank-ic-by-month %))
                                (every? string? (keys (:rank-ic-by-month %))))
                          (concat (vals (:model-metrics back)) (vals (:rank-ic-fwd-ret back)))))
          "per-month IC maps survive everywhere with \"YYYY-MM\" keys")
      (is (= (get-in rep [:expanding :overall :annual-return])
              (get-in back [:expanding :overall :annual-return])))
      (is (= (update-vals (:promote? rep) boolean)
             (update-vals (:promote? back) boolean))))))
