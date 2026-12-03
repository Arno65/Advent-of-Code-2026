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
       (str/split-lines)))

(defn get-all-tree-positions 
  [forest]
  (for [[y trees] (map-indexed vector forest)
        [x tree]  (map-indexed vector trees)
        :when (= tree tree-char)]
    [x y]))

(def tree-positions (get-all-tree-positions (get-forest "./data/inputDay03_2026.txt")))

(defn has-square? [[x1 y1] [x2 y2] xy-set]
  (let [dx (- x2 x1)
        dy (- y2 y1)
        x3 (- x2 dy)
        y3 (+ y2 dx)
        x4 (- x3 dx)
        y4 (- y3 dy)]
    (and (contains? xy-set [x3 y3])
         (contains? xy-set [x4 y4]))))

(defn count-squares [tree-positions rotation]
  (loop [positions (seq tree-positions)
         total 0]
    (if-let [[[tpx tpy] & remaining] positions]
      (let [xy-set (set remaining)
            matches (count
                     (for [[px py] remaining
                           :when (and (or (= rotation rotate) (= py tpy))
                                      (has-square? [tpx tpy] [px py] xy-set))]
                       1))]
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


