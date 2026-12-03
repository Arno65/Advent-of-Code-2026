;;;;    Advent of Code 2026 - Day 3 part One and Two
;;;;    https://adventofcode.com/2026/day/3
;;;;
;;;;    Solutions in Clojure
;;;;    (Ter leering ende vermaeck...)
;;;;
;;;;    The number of squares for part one is: 285
;;;;    The number of squares for part two is: 912
;;;;
;;;;    (cl) by Arno Jacobs, 2026-12-03
;;;;    

(ns p03ab
  (:require [clojure.string :as str]))

(def tree-char \#)
(def grid-aligned \A)
(def rotate \R)

;;;; Read the data-set
(defn get-forest
  [file]
  (->> file
       slurp
       str/split-lines))

(defn get-all-tree-positions
  [forest]
  (for [[y trees] (map-indexed vector forest)
        [x tree]  (map-indexed vector trees)
        :when (= tree tree-char)]
    [x y]))

(def tree-positions 
  (-> "./data/inputDay03_2026.txt"
      get-forest
      get-all-tree-positions))

(defn has-square?
  [[x1 y1] [x2 y2] xy-set]
  (let [dx (- x2 x1)
        dy (- y2 y1)]
    (and (contains? xy-set [(- x2 dy) (+ y2 dx)])
         (contains? xy-set [(- x1 dy) (+ y1 dx)]))))

(defn count-squares
  [tree-positions rotate?]
  (loop [[position1 & remaining] (seq tree-positions)
         total 0]
    (if position1
      (let [xy-set  (set remaining)
            matches (count
                     (filter (fn [position2]
                               (and (or (= rotate? rotate) (= (second position1) (second position2)))
                                    (has-square? position1 position2 xy-set)))
                             remaining))]
        (recur remaining (+ total matches)))
      total)))

;;; The 'main' program - - -
(defn program []
  (println "Advent of Code 2026 - day 3  (Clojure)")
  (print   "The number of squares for part one is: ")
  (println (count-squares tree-positions grid-aligned))
  (print   "The number of squares for part two is: ")
  (println (count-squares tree-positions rotate))
  (println "0K.\n"))

;; Run in terminal via: clojure -M p03ab.clj
(program)


