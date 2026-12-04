(ns com.p14n.teeyaitu.model.core
  "Walk-forward splits over the monthly feature panel with a purge gap wide
  enough that no training month's forward-return label window overlaps a test
  month. Pure split logic; no ML dependencies."
  (:import (java.time YearMonth)
           (java.time.temporal ChronoUnit)))

(def default-opts
  "Panel defaults: five years of training, two quarters of testing, rolling by
  one test window, three-month purge for the 1m/3m forward-return labels.
  :window-mode :expanding (design §Walk-forward splits) grows each train window
  from the panel start instead of sliding a fixed-size one, and
  :min-history-months delays the first test month until that much history
  exists (the design's first test year is at least 8 years = 96 months in)."
  {:train-months 60 :test-months 6 :label-horizon 3 :window-mode :rolling})

(defn- check!
  "Throws ex-info with msg when ok is falsy, naming the offending key."
  [ok k msg opts]
  (when-not ok
    (throw (ex-info msg (assoc opts :bad-key k)))))

(defn- validate-opts!
  [opts]
  (doseq [k [:train-months :test-months :step-months :label-horizon]]
    (check! (and (integer? (get opts k)) (pos? (get opts k))) k
            (str "walk-forward: " (name k) " must be a positive integer, got "
                 (pr-str (get opts k))) opts))
  (check! (and (integer? (:purge-months opts)) (>= (:purge-months opts) (:label-horizon opts))) :purge-months
           (str "walk-forward: :purge-months " (pr-str (:purge-months opts))
                " must be an integer at least as wide as :label-horizon "
                (:label-horizon opts)
                ", so forward-return labels would leak from train into test")
            opts)
  (check! (contains? #{:rolling :expanding} (:window-mode opts)) :window-mode
          (str "walk-forward: :window-mode must be :rolling or :expanding, got "
               (pr-str (:window-mode opts))) opts)
  (check! (or (nil? (:min-history-months opts))
              (and (integer? (:min-history-months opts)) (pos? (:min-history-months opts))))
          :min-history-months
          (str "walk-forward: :min-history-months must be a positive integer or nil, got "
               (pr-str (:min-history-months opts))) opts)
  opts)

(defn- validate-months!
  [ms]
  (check! (every? #(instance? YearMonth %) ms) :months
          "walk-forward: panel months must be java.time.YearMonth" {})
  (check! (or (empty? ms) (apply distinct? ms)) :months
          "walk-forward: duplicate panel months" {})
  ms)

(defn month-dist
  "Months from a to b (positive when b is later)."
  [^YearMonth a ^YearMonth b]
  (.until a b ChronoUnit/MONTHS))

(defn- split-at-index
  "One split anchored at train-start index i, or nil when the panel is too
  short. The test window starts at the first month more than :purge-months
  after the train end, which keeps every train label window clear of every
  test month even if the panel has gaps. In :expanding mode the train window
  runs from the panel start to that same train end, so it grows with each
  split instead of sliding a fixed-size window."
  [ms {:keys [train-months test-months purge-months window-mode]} i]
  (let [train-end-idx (+ i train-months -1)]
    (when (< train-end-idx (count ms))
      (let [train     (subvec ms (if (= :expanding window-mode) 0 i) (inc train-end-idx))
            train-end (nth ms train-end-idx)
            test-idx  (some (fn [idx]
                              (when (> (month-dist train-end (nth ms idx)) purge-months) idx))
                            (range (inc train-end-idx) (count ms)))]
        (when (and test-idx (<= (+ test-idx test-months) (count ms)))
          {:train-months train
           :test-months  (subvec ms test-idx (+ test-idx test-months))})))))

(defn- history-ok?
  "True when the split's first test month is at least :min-history-months after
  the panel starts (nil imposes no minimum)."
  [first-month {:keys [min-history-months]} split]
  (or (nil? min-history-months)
      (>= (month-dist first-month (first (:test-months split))) min-history-months)))

(defn walk-forward
  "Sorted panel months + opts -> vector of {:train-months [...] :test-months [...]}.
  The train window is fixed-size and rolls forward by :step-months (defaults to
  :test-months); each test window follows the train window after a gap of
  :purge-months (defaults to :label-horizon and must be at least as wide, so no
  training month's label window overlaps a test month). :window-mode :expanding
  keeps the same anchors, purge gap and test windows but grows each train
  window from the panel start instead of sliding it. :min-history-months
  (positive integer, optional) skips splits whose first test month falls
  earlier than that many months after the panel starts. Fewer months than one
  full split yields an empty vector."
  ([months-seq] (walk-forward months-seq default-opts))
  ([months-seq opts]
   (let [opts    (merge default-opts opts)
          opts    (if (contains? opts :purge-months)
                    opts
                    (assoc opts :purge-months (:label-horizon opts)))
          opts    (assoc opts :step-months (or (:step-months opts) (:test-months opts)))
          _       (validate-opts! opts)
          ms      (vec (sort (validate-months! (vec months-seq))))
          step    (:step-months opts)]
      (loop [i 0, acc (transient [])]
        (if (>= i (count ms))
          (persistent! acc)
          (let [split (split-at-index ms opts i)
                split (if (and split (history-ok? (nth ms 0) opts split)) split nil)]
            (recur (+ i step)
                   (if split (conj! acc split) acc))))))))
