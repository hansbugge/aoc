(ns hansbugge.year2026.day4
  (:require
   [clojure.string :as str]
   [hansbugge.utils :as utils]
   [medley.core :as m]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defonce input (utils/fetch-input {:year 2026 :day 4}))
(def test-input "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
")

(defn prefix? [prefix coll]
  (loop [p (seq prefix)
         c (seq coll)]
    (or (nil? p)
        (and (some? c)
             (or (= \? (first p))
                 (= (first c) (first p)))
             (recur (next p) (next c))))))

(comment
  (prefix? [:a :b] [:a :b :c])
  ;; => true
  (prefix? [:a :b :d] [:a :b :c])
  ;; => false
  (prefix? [:a \? :c] [:a :b :c])
  ;; => true
  )

(defn guess-jokers [instructions barcode-remainder]
  (let [parts (vec (partition-all (count instructions) barcode-remainder))
        choose-instr (fn [idx instr]
                       (if (not= \? instr)
                         instr
                         (or (m/find-first #(not= \? %) (map #(nth % idx \?) parts)) \?)))]
    (into [] (map-indexed choose-instr) instructions)))

(comment
  (guess-jokers (vec "??bg") (vec "?v??"))
  ;; => [\? \v \b \g]
  )

(defn find-instructions [barcode]
  (loop [instructions [(first barcode)]
         barcode* (rest barcode)]
    (let [guessed-instructions (guess-jokers instructions barcode*)]
      (if (prefix? barcode* (cycle guessed-instructions))
        guessed-instructions
        (recur (conj instructions (first barcode*))
               (rest barcode*))))))

(comment
  (find-instructions "rgbrgbrgbr")
  ;; => [\r \g \b]
  (find-instructions "??bg?v??")
  ;; => [\? \v \b \g]
  (find-instructions "o??v???y")
  ;; => [\o \? \y \v \?]
  )

(defn part-1 [input]
  (let [lines (str/split-lines input)]
    (->> lines
         (map find-instructions)
         (map count)
         (apply +))))

(comment
  (part-1 test-input)
  ;; => 16
  (part-1 input)
  ;; => 7993
  )

(defn part-2 [input]
  (let [input (str/replace input "\n" "")]
    (count (find-instructions input))))

(comment
  (part-2 test-input)
  (time (part-2 input))
  ;; => 1709
  ;; "Elapsed time: 99925.693541 msecs" oh well...
  )
