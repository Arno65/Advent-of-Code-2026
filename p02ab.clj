;;;;    Advent of Code 2026 - Day 2 part One and Two
;;;;    https://adventofcode.com/2026/day/2
;;;;
;;;;    Solutions in Clojure
;;;;    (Ter leering ende vermaeck...)
;;;;
;;;;    The travel distance for part one is: 3840
;;;;    The travel distance for part two is: 6493
;;;;
;;;;    (cl) by Arno Jacobs, 2026-12-02
;;;;    

(ns p02ab
  (:require [clojure.string :as str]))

;;;; Read the data-set
(defn get-program
  [file]
  (slurp file))

(def instructions (get-program "./data/inputDay02_2026.txt"))

(def way-points-pattern "roygbv")

(defn run-robot-program-1
  [pattern instructions]
  (if (empty? instructions)
    0
    (let [work-pattern (if (< (count pattern) (* 2 (count way-points-pattern)))
                         (concat (rest pattern) way-points-pattern)
                         (rest pattern))
          instruction (first instructions)
          distance (+ 1 (count (take-while #(not= % instruction) work-pattern)))
          next-pattern (drop-while #(not= % instruction) work-pattern)] 
      (+ distance (run-robot-program-1 next-pattern (rest instructions))))))
      
;;; Because all six colours are included in the program
(defn run-robot-program-2
  [pattern instructions]
  (+ 1 (* (- (count instructions) 1) (count pattern))))

;;; The 'main' program - - -
(defn program []
  (println "Advent of Code 2026 - day 2  (Clojure)")
  (print   "The travel distance for part one is: ")
  (println (run-robot-program-1 way-points-pattern instructions))
  (print   "The travel distance for part two is: ")
  (println (run-robot-program-2 way-points-pattern instructions)) 
  (println "0K.\n"))

;; Run in terminal via: clojure -M p01ab.clj
(program)


