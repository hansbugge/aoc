(ns hansbugge.year2026.day2
  (:require
   [clojure.string :as str]
   [hansbugge.utils :as utils]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defonce input (str/trim (utils/fetch-input {:year 2026 :day 2})))
(def waypoints (cycle "roygbv"))

(defn travel
  [[^long acc path] goal]
  (loop [cnt 1
         path (rest path)
         fuel 1000]
    (when (zero? fuel) (throw (ex-info "out of fuel" {:goal goal})))
    (if (= goal (first path))
      [(+ acc cnt) path]
      (recur (inc cnt) (next path) (dec fuel)))))

(defn part-1 [input]
  (->> input (reduce travel [0 waypoints]) first))

(comment
  (part-1 "roygbv")
  ;; => 11
  (part-1 input)
  ;; => 3485
  )

(defn rearrange [input]
  (let [sorting-values (into {} (map-indexed (fn [i x] [x i])) (vec "rvbgyo"))
        key-fn #(or (sorting-values %) (throw (ex-info "invalid input" {:input input :element %})))]
    (sort-by key-fn input)))


(defn part-2 [input]
  (part-1 (rearrange input)))

(comment
  (part-2 "roygbvroygbvroygbv")
  ;; => 103
  (part-2 input)
  ;; => 6013
  )
