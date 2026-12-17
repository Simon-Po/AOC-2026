(ns aoc-day1.core
  (:gen-class)
  (:require
   [clojure.string :as string]))

(defn solve [x comp]
  (->> (slurp x)
       string/split-lines
       frequencies
       (sort-by second comp)
       (take 3)
       (map (fn [[line _]] (Integer/parseInt line)))
       (reduce *)))

(defn -main []
  (print "Part1: \t" (solve "input.txt" >))
  (println "")
  (print "Part2: \t" (solve "input.txt" <))
  (println "")
)

(-main)
