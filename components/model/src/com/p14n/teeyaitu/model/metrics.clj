(ns com.p14n.teeyaitu.model.metrics
  "Regression and rank metrics over walk-forward predictions. The rank metrics
  matter most here: the model's job is cross-sectional ranking, so per-month
  Spearman correlation between predicted and realised forward returns (the rank
  IC) is the primary signal, not pooled R2."
  (:require [tablecloth.api :as tc]
            [tech.v3.dataset :as ds]))

(defn- rows
  "Accepts a dataset or a seq of row maps."
  [x]
  (if (ds/dataset? x) (tc/rows x :as-maps) (vec x)))

(defn- mean
  [xs]
  (/ (reduce + 0.0 xs) (count xs)))

(defn pearson
  "Pearson correlation of two equal-length numeric seqs. Zero variance on
  either side earns 0.0 (no ranking credit) rather than a NaN."
  [xs ys]
  (let [mx (mean xs)
        my (mean ys)
        dev (mapv (fn [x y] [(- x mx) (- y my)]) xs ys)
        num (transduce (map (fn [[a b]] (* a b))) + 0.0 dev)
        vx  (transduce (map (fn [[a _]] (* a a))) + 0.0 dev)
        vy  (transduce (map (fn [[_ b]] (* b b))) + 0.0 dev)
        den (Math/sqrt (* vx vy))]
    (if (zero? den) 0.0 (/ num den))))

(defn- ranks
  "1-based average ranks (ties share the mean of their positions)."
  [xs]
  (let [sorted (vec (sort xs))]
    (mapv (fn [x]
            (let [positions (keep-indexed (fn [i v] (when (= v x) (inc i))) sorted)]
              (/ (reduce + positions) (count positions))))
          xs)))

(defn spearman
  "Spearman rank correlation: Pearson over the ranks of the two seqs."
  [xs ys]
  (pearson (ranks xs) (ranks ys)))

(defn rmse
  [realised predicted]
  (Math/sqrt (mean (mapv #(Math/pow (- (double %) (double %2)) 2) realised predicted))))

(defn mae
  [realised predicted]
  (mean (mapv #(Math/abs (- (double %) (double %2))) realised predicted)))

(defn r2
  "Coefficient of determination. A constant realised series scores 1.0 when
  perfectly predicted, -Infinity otherwise."
  [realised predicted]
  (let [my    (mean realised)
        ssres (reduce (fn [acc [p r]]
                        (let [d (- (double p) (double r))] (+ acc (* d d))))
                      0.0 (map vector predicted realised))
        sstot (reduce (fn [acc y]
                        (let [d (- (double y) my)] (+ acc (* d d))))
                      0.0 realised)]
    (if (zero? sstot)
      (if (zero? ssres) 1.0 ##-Inf)
      (- 1.0 (/ ssres sstot)))))

(defn- quintile-spread
  "One month's usable rows -> mean target of the top prediction quintile minus
  the bottom one, or nil when the month holds fewer than five rows (quintiles
  are undefined). Quintiles are position-based on the :prediction sort, so ties
  fall where they fall in the stable sort."
  [target rs]
  (let [n (count rs)]
    (when (>= n 5)
      (let [q      (quot n 5)
            sorted (sort-by :prediction rs)
            bottom (take q sorted)
            top    (take q (reverse sorted))]
        (- (mean (mapv #(get % target) top))
           (mean (mapv #(get % target) bottom)))))))

(defn metrics
  "predictions (dataset or seq of {:month :prediction <target>}) + target
  column -> {:r2 :rmse :mae pooled over every usable row, :mean-rank-ic and
  :mean-ic averaged per month, :rank-ic-by-month, :mean-quintile-spread,
  :hit-rate, :quintile-spread-by-month, :n-rows :n-months :n-spread-months}.
  Rows without a prediction or a realised target are dropped; months with fewer
  than two usable rows carry no ranking signal and are left out of the IC means,
  and months with fewer than five carry no quintiles and are left out of the
  spread and hit rate. The target column is the measure of return (the realised
  forward excess return in the design's terms)."
  [preds target]
  (let [usable (->> (rows preds)
                    (filterv #(and (some? (:prediction %)) (some? (get % target)))))]
    (when (empty? usable)
      (throw (ex-info "metrics: no rows with both a prediction and a realised target"
                      {:target target :n-given (count (rows preds))})))
    (let [realised   (mapv #(get % target) usable)
          predicted  (mapv :prediction usable)
          by-month   (group-by :month usable)
          rank-ic    (fn [rs] (spearman (mapv :prediction rs) (mapv #(get % target) rs)))
          ic         (fn [rs] (pearson (mapv :prediction rs) (mapv #(get % target) rs)))
          month-ics  (into (sorted-map)
                           (comp (remove (fn [[_ rs]] (< (count rs) 2)))
                                 (map (fn [[m rs]] [m {:rank-ic (rank-ic rs) :ic (ic rs)}])))
                           by-month)
           rank-ics   (mapv :rank-ic (vals month-ics))
           ics        (mapv :ic (vals month-ics))
           spreads    (into (sorted-map)
                             (keep (fn [[m rs]]
                                     (when-let [s (quintile-spread target rs)] [m s])))
                             by-month)
           spread-vals (vals spreads)]
      {:r2              (r2 realised predicted)
       :rmse            (rmse realised predicted)
       :mae             (mae realised predicted)
       :mean-rank-ic    (if (seq rank-ics) (mean rank-ics) ##NaN)
       :mean-ic         (if (seq ics) (mean ics) ##NaN)
       :rank-ic-by-month (into {} (map (juxt key (comp :rank-ic val))) month-ics)
       :mean-quintile-spread (if (seq spread-vals) (mean spread-vals) ##NaN)
       :hit-rate        (if (seq spread-vals)
                          (/ (count (filter pos? spread-vals)) (count spread-vals))
                          ##NaN)
       :quintile-spread-by-month spreads
       :n-rows          (count usable)
       :n-months        (count month-ics)
       :n-spread-months (count spreads)})))
