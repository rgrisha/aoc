(ns aoc.day12
  (:require [clojure.string :as s]
            [aoc.utils      :as u]))

(defn line-fn [s]
  (let [sn (.substring s 1)
        sg (.substring s 0 1)
        n  (Integer/parseInt sn)]
    (if (= sg "L")
      (* -1 n)
      n)))

(defn get-data []
  (u/get-day-data 1 line-fn))
