(ns dev.trade-log
  "Reconstructs a ticket-level trade log from the research loop's monthly rebalances.

  A trade is a ticker's contiguous run of months in a strategy's target weights:
  opened at the entry month-end close, closed at the first following month-end
  close where the ticker is no longer held. Sizing uses the target weight at
  entry (weight drift within the holding period is not modelled); charges are
  entry+exit trade costs plus nightly funding on the entry weight; profit/loss
  and charges are fractions of portfolio NAV. High/low are the extremes of the
  month-end adjusted closes over the holding period (daily OHLC is not stored)."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [tablecloth.api :as tc]
            [dev.research :as research]
            [com.p14n.teeyaitu.backtest.interface :as backtest]
            [com.p14n.teeyaitu.config.interface :as config]
            [com.p14n.teeyaitu.costs.interface :as costs]
            [com.p14n.teeyaitu.panel.interface :as panel]
            [com.p14n.teeyaitu.price-store.interface :as store]
            [com.p14n.teeyaitu.universe.interface :as universe])
  (:import (java.time LocalDate YearMonth)))

(def strategies
  "Name -> backtest opts over the shared scored rows."
  {"model"        {:score-col :score}
   "baseline"     {:score-col :mom-12-1}
   "equal-weight" {:select :all :weighting :equal :target-vol nil
                   :max-weight nil :max-gross nil}})

(defn- price-lookup
  "[ticker month] -> {:date LocalDate :adj-close double} from the full monthly panel,
  so prices exist for months where the feature rows were filtered out."
  [cfg]
  (let [daily (store/read-prices (get-in cfg [:data :root]) {:sources #{:yahoo}})
        monthly (panel/monthly-panel daily (:features cfg))]
    (into {} (map (fn [r] {[(:ticker r) (:month r)]
                            {:date (:date r) :adj-close (double (:adj-close r))}}))
          (tc/rows monthly :as-maps))))

(defn- month-end [^YearMonth m]
  (.atEndOfMonth m))

(defn- contiguous-runs
  "Indexes of held months -> vector of [start-index end-index] inclusive runs."
  [held-indexes]
  (let [sorted (vec (sort held-indexes))]
    (loop [i 0 runs []]
      (if (>= i (count sorted))
        runs
        (let [j (loop [j i] (if (and (< (inc j) (count sorted))
                                     (= (nth sorted (inc j)) (inc (nth sorted j))))
                              (recur (inc j)) j))]
          (recur (inc j) (conj runs [(nth sorted i) (nth sorted j)])))))))

(defn- trade-row
  [prefix n strategy ticker months idx-range prices rows-by-month opts sonia]
  (let [[i0 i1] idx-range
        px (fn [t m] (get prices [t m]))
        m0 (nth months i0)
        held (mapv #(nth months %) (range i0 (inc i1)))
        exit-i (min (inc i1) (dec (count months)))
        exit-month (nth months exit-i)
        open-px (:adj-close (px ticker m0))
        px-seq (keep #(:adj-close (px ticker %)) (concat held [exit-month]))
        close-px (last px-seq)
        close-date (or (:date (px ticker exit-month)) (month-end exit-month))
        ;; entry target weight and its month rows for funding/nights
        entry-rows (get rows-by-month m0)
        w0 (get (backtest/target-weights entry-rows opts) ticker)
        cost-params (:costs opts)
        entry-cost (costs/trade-cost w0 cost-params)
        exit-cost (costs/trade-cost w0 cost-params)
        funding (reduce +
                        (for [m held
                               :let [d (or (:date (px ticker m)) (month-end m))
                                    nights (costs/nights d (month-end (.plusMonths ^YearMonth m 1)))
                                    rate (sonia d)]]
                          (costs/funding-cost w0 nights rate cost-params)))
        gross (when (and open-px close-px (pos? open-px))
                (- (/ close-px open-px) 1.0))]
    {:ticket (format "%s-%04d" prefix n)
     :strategy strategy
     :ticker ticker
      :open-date (str (or (:date (px ticker m0)) (month-end m0)))
     :close-date (str close-date)
     :open-price open-px
     :close-price close-px
     :high (when (seq px-seq) (apply max px-seq))
     :low (when (seq px-seq) (apply min px-seq))
     :charges (+ entry-cost exit-cost funding)
     :profit-loss (when (and w0 gross) (- (* w0 gross) (+ entry-cost exit-cost funding)))}))

(defn- trades-csv->maps
  "Parses the generated trades.csv (simple unquoted fields) back into maps."
  [path]
  (let [[header & lines] (-> (slurp path) str/split-lines)
        ks (mapv keyword (str/split header #","))]
    (vec (keep #(when (not (str/blank? %))
                  (let [vals (str/split % #",")]
                    (when (= (count vals) (count ks))
                      (zipmap ks vals))))
                lines))))

(defn- trade-json [r]
  (let [num (fn [x] (when (and x (not (str/blank? x))) (Double/parseDouble x)))]
    (-> r
        (update :open_price num)
        (update :close_price num)
        (update :high num)
        (update :low num)
        (update :charges num)
        (update :profit_loss num)
        (select-keys [:ticket :strategy :ticker :open_date :close_date
                      :open_price :close_price :high :low :charges :profit_loss]))))

(defn write-explorer!
  "Embeds the monthly closes and the existing trades.csv into the explorer
  template, producing a single self-contained data/trades/explorer.html."
  [cfg]
  (let [prices (price-lookup cfg)
        closes (->> prices
                    (reduce (fn [acc [[t ^java.time.YearMonth m] {:keys [adj-close]}]]
                              (update acc t (fnil conj []) [(str m) adj-close]))
                            {})
                    (map (fn [[t pts]] [t (vec (sort-by first pts))]))
                    (into {}))
        trades (mapv trade-json (trades-csv->maps "data/trades/trades.csv"))
        ;; minimal JSON encoding: keys are keywords of simple names, strings are
        ;; alphanumerics/dates, numbers are doubles
        jstr (fn [s] (str \" s \"))
        json (str "{\"closes\":{"
                  (str/join "," (map (fn [[t pts]]
                                       (str (jstr t) ":["
                                            (str/join "," (map (fn [[m c]]
                                                                 (str "[" (jstr m) "," c "]"))
                                                               pts))
                                            "]"))
                                     closes))
                  "},\"trades\":["
                  (str/join "," (map (fn [t]
                                       (str "{"
                                            (str/join "," (map (fn [[k v]]
                                                                 (str (jstr (name k)) ":"
                                                                      (cond (nil? v) "null"
                                                                            (string? v) (jstr v)
                                                                            :else (str v))))
                                                               t))
                                            "}"))
                                     trades))
                  "]}")
        template (slurp "tools/trade-explorer/template.html")
        html (str/replace template "/*DATA*/null" json)
        f (java.io.File. "data/trades/explorer.html")]
    (.mkdirs (.getParentFile f))
    (spit f html)
    (println "wrote explorer with" (count trades) "trades and"
             (count closes) "tickers to" (.getPath f))))

(defn -main
  ([arg] (if (= arg "--explorer")
           (write-explorer! (config/load-config))
           (throw (ex-info "Unknown argument" {:arg arg})))
       (System/exit 0))
  ([]
   (let [cfg (config/load-config)
        membership (universe/load-membership)
        _ (println "building feature panel...")
        ds (research/feature-dataset cfg membership)
        sonia (research/load-sonia cfg)
        _ (println "running walk-forward model (expanding window)...")
        scored (research/model-scored-rows cfg ds)
        rows (vec (:rows scored))
        months (vec (sort (distinct (map :month rows))))
        rows-by-month (group-by :month rows)
        _ (println "building price lookup...")
        prices (price-lookup cfg)
        base-opts (merge (:portfolio cfg) {:costs (:costs cfg) :sonia sonia})
        out (reduce
             (fn [acc [name opts]]
               (println "deriving trades:" name)
               (let [idx (zipmap months (range))
                     w-by-month (into {}
                                      (map (fn [m] [m (backtest/target-weights
                                                       (get rows-by-month m) opts)]))
                                      months)
                     held-by-ticker (reduce
                                     (fn [h m]
                                       (reduce-kv
                                        (fn [h t _] (update h t (fnil conj []) (idx m)))
                                        h (w-by-month m)))
                                     {} months)]
                 (into acc (mapcat (fn [[ticker idxs]]
                                     (map-indexed
                                      (fn [n range]
                                        (trade-row (case name "model" "M" "baseline" "B" "E")
                                                   (inc n) name ticker months range
                                                   prices rows-by-month opts sonia))
                                      (contiguous-runs idxs)))
                                   held-by-ticker))))
             [] strategies)]
    (let [f (java.io.File. "data/trades/trades.csv")]
      (.mkdirs (.getParentFile f))
      (spit f
            (str/join "\n"
                      (cons "ticket,strategy,ticker,open_date,close_date,open_price,close_price,high,low,charges,profit_loss"
                            (map (fn [r]
                                   (str/join ","
                                             ((juxt :ticket :strategy :ticker :open-date :close-date
                                                    :open-price :close-price :high :low
                                                    :charges :profit-loss)
                                              r)))
                                 out))))
      (println "wrote" (count out) "trades to" (.getPath f)))
    (System/exit 0))))
