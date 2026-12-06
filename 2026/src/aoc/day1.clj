(ns aoc.day1
  (:require [clojure.string :as s]
            [aoc.utils      :as u]))

(defn line-fn [s]
  (Integer/parseInt s))


(defn get-data []
  (u/get-day-data 1 line-fn))

(defn part-fn [sort-fn]
  (->> (get-data)
       frequencies
       (sort sort-fn)
       (take 3)
       (map first)
       (apply *)))

(defn part-1 []
  (part-fn (fn [b a] (- (second a) (second b)))))

(defn part-2 []
  (part-fn (fn [a b] (- (second a) (second b)))))

