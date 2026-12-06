(ns aoc.day2
  (:require [clojure.string :as s]
            [aoc.utils      :as u]))

(defn line-fn [s]
  (seq s))

(defn get-data []
  (first
    (u/get-day-data 2 line-fn)))

;(defn get-data []
;  "rybryb")

(def tpp "roygbv")
(def append-size (count tpp))

(defn distance [c t]
  (if (= c (first t))
    append-size
    (count (take-while (complement #{c}) t))))

(defn part-1 []
  (loop [d (get-data) t (seq tpp) acc 0]
    (if d
      (let [tp (if (< (count t) append-size) (flatten (cons t (seq tpp))) t)
            dst (distance (first d) tp)]
            ;_   (println "got dist" dst "t" tp)]
        (recur (next d) (drop dst tp) (+ dst acc)))
      acc)))

;(part-1)
;3665

(defn get-max-dist [dm t]
  (loop [col (reverse (drop 1 (map (fn [a b] [a b]) t (range 0 7))))]
    (let [[c n] (first col)]
      (if (get dm c)
        [c n]
        (recur (next col))))))

(defn update-nilify [col k f]
  (let [c (update col k f)]
    (if (> (get c k) 0)
      c
      (dissoc c k))))

(defn part-2 []
  (loop [d (frequencies (get-data)) t (seq tpp) acc 0]
    (if (seq d)
      (let [tp (if (<= (count t) append-size) (flatten (cons t (seq tpp))) t)
            [c dst] (get-max-dist d tp)
            _   (println "got dist" c dst "t" tp)]
        (recur (update-nilify d c dec) (drop dst tp) (+ dst acc)))
      acc)))

(part-2)
;6031

