;;;;    Advent of Code 2026 - Day 1 part One and Two
;;;;    https://adventofcode.com/2026/day/1
;;;;
;;;;    Solutions in Clojure
;;;;    (Ter leering ende vermaeck...)
;;;;
;;;;    The product of the three most  appearing IDs is: 129518750
;;;;    The product of the three least appearing IDs is: 284756420
;;;;
;;;;    (cl) by Arno Jacobs, 2026-12-01
;;;;    

(ns p01ab
  (:require [clojure.string :as str]))

;;;; Read the data-set
(defn get-IDs
  [file]
  (->> file
       slurp
       (str/split-lines)
       (map parse-long)))

;;; This tally has the count before the element
(defn tally [numbers]
  (map (fn [[number number-count]] [number-count number])
       (frequencies numbers)))

;;; Tallied IDs - using vectors
(def tally-IDs (tally (get-IDs "./data/inputDay01_2026.txt")))

(defn three-most-appearing
  [counted-numbers]
  (->> counted-numbers
       (sort-by vec #(compare %2 %1))
       (take 3)))

(defn three-least-appearing
  [counted-numbers]
  (->> counted-numbers
       (sort-by vec)
       (take 3)))

(defn product-of-IDs
  [counted-numbers]
  (->> counted-numbers
       (map second)
       (reduce *)))


;;; The 'main' program - - -
(defn program []
  (println "Advent of Code 2026 - day 1  (Clojure)")
  (print   "The product of the three most  appearing IDs is: ")
  (println (product-of-IDs (three-most-appearing tally-IDs)))
  (print   "The product of the three least appearing IDs is: ")
  (println (product-of-IDs (three-least-appearing tally-IDs)))

  
  (println "0K.\n"))


;; Run in terminal via: clojure -M p01ab.clj
(program)


