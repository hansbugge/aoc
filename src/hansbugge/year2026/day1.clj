(ns hansbugge.year2026.day1
  (:require
   [clojure.string :as str]
   [hansbugge.utils :as utils]
   [medley.core :as m]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defonce input (utils/fetch-input {:year 2026 :day 1}))
(def test-input "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
")

(defn part-1 [input]
  (->> (utils/numbers input)
       (mapv first)
       frequencies
       (sort-by val #(compare %2 %1))
       (take 3)
       (map first)
       (apply *)))

(comment
  (part-1 test-input)
  ;; => 186276
  (part-1 input)
  ;; => 126865256
  )

(defn part-2 [input]
  (->> (utils/numbers input)
       (mapv first)
       frequencies
       (sort-by val #_ #(compare %2 %1))
       (take 3)
       (map first)
       (apply *)))

(comment
  (part-2 test-input)
  ;; => 193050
  (part-2 input)
  ;; => 22929900
  )
