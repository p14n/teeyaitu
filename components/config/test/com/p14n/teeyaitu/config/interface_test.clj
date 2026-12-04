(ns com.p14n.teeyaitu.config.interface-test
  (:require [clojure.test :refer [deftest is testing]]
            [com.p14n.teeyaitu.config.interface :as config]))

(deftest defaults-load
  (let [cfg (config/load-config)]
    (is (= :demo (get-in cfg [:ig :env])))
    (is (= 10 (get-in cfg [:costs :spread-bps])))
    (is (nil? (get-in cfg [:ig :password])) "no credentials in config")
    (is (= :xgboost/regression (get-in cfg [:model :model-type]))
         "regression is the default model type; :xgboost/classification is the variant")
    (is (= :expanding (get-in cfg [:model :walk-forward :window-mode]))
         "design §Walk-forward splits: the train window grows from the panel start")
    (is (= 96 (get-in cfg [:model :walk-forward :min-history-months]))
         "the design's first test year is at least 8 years (96 months) after the data starts")))

(deftest overrides-win
  (is (= 20 (get-in (config/load-config {:costs {:spread-bps 20}}) [:costs :spread-bps])))
  (is (= 5 (get-in (config/load-config {:costs {:spread-bps 20}}) [:costs :slippage-bps]))
      "deep merge keeps sibling keys"))

(deftest env-overrides
  (testing "only set variables override"
    (is (= {:ig {:env :live}}
           (config/env-overrides {"IG_ENV" "live" "TEEYAITU_BUCKET" ""})))))
