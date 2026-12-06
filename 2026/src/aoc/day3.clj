(ns aoc.day3
  (:require [clojure.string :as s]
            [aoc.utils      :as u]))

(defn line-fn [s]
  (vec s))

(defn get-data [t]
  (let [lines (u/get-day-data 3 line-fn t)
        max-y (count lines)
        max-x (count (first lines))
        lprs  (map-indexed (fn [y l]
                            (keep-indexed (fn [x e] (when (= e \#) [x y])) l))
                           lines)]
    [max-x
     max-y
     (->> lprs
          (apply concat)
          (into #{}))]))


(defn square-counts [max-x max-y data [ex ey]]
  (count
    (for [a (range 1 (max max-x max-y))
          :let [p2 [(+ a ex) ey]
                p3 [ex       (+ a ey)]
                p4 [(+ a ex) (+ a ey)]]
          :when (and (data [ex ey]) (data p2) (data p3) (data p4))]
      true)))

(defn part-1 [t]
  (let [[max-x max-y data] (get-data t)]
    (->> data
         (map (fn [e] (square-counts max-x max-y data e)))
         (apply +))))


(defn square-counts-2 [maxc data [ex ey]]
  (count
    (apply concat
        (for [a (range 1 maxc)]
          (for [r (range 0 maxc)
                :let [p2x (+ ex a)
                      p2y (+ ey r)
                      p3x (- p2x r)
                      p3y (+ p2y a)
                      p4x (- p3x a)
                      p4y (- p3y r)]
                :when (and (data [p2x p2y]) (data [p3x p3y]) (data [p4x p4y]))]

            ;[[ex ey] [p2x p2y] [p3x p3y] [p4x p4y]]
            true)))))

;2675 - ok
(defn part-2 [t]
  (let [[max-x max-y data] (get-data t)]
    (->> data
         (map (fn [e] (square-counts-2 (max max-x max-y) data e)))
         (apply +))))

;(part-2 :test)
