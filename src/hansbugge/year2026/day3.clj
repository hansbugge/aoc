(ns hansbugge.year2026.day3
  (:require
   [clojure.string :as str]
   [hansbugge.utils :as utils]
   [medley.core :as m]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defonce input (utils/fetch-input {:year 2026 :day 3}))


(def test-input "#...#..
.......
..#...#
.......
#...#..
.......
..#...#
")

(defn square? [g upper-left size]
  (= #{\#}
     (into #{}
           (comp (map (fn [move] (mapv + upper-left move)))
                 (map #(get-in g %)))
           [[0 0]
            [0 size]
            [size 0]
            [size size]])))

(defn squares [g [^long x ^long y]]
  (let [height (count g)
        width (count (first g))]
    (loop [res #{}
           size 1]
      (if (and (< (+ x size) height)
               (< (+ y size) width))
        (recur (if (square? g [x y] size)
                 (conj res [[x y] size])
                 res)
               (inc size))
        res))))

(defn part-1 [input]
  (let [g (utils/grid input)
        ps (utils/points g)]
    (count (into #{} (mapcat #(squares g %)) ps))))

(comment
  (part-1 test-input)
  ;; => 2
  (part-1 input)
  ;; => 402
  )

(def test-input-2 "#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
")

(defn walk [p path]
  (reduce utils/step p path))

(defn square-2? [g upper-left path]
  (loop [turns 3
         point upper-left
         path path]
    (when (= \# (get-in g point))
      (or (zero? turns)
          (recur (dec turns)
                 (walk point path)
                 (mapv utils/clockwise path))))))

(comment
  (let [input test-input-2
        g (utils/grid input)
        ps (utils/points g)
        height (count g)
        width (count (first g))]

    (count (for [[^long x ^long y :as p] ps
                 :let [x-max (dec (- height x))
                       y-max (dec (- width x))]
                 es (take y-max (iterate #(conj % :e) [:e]))
                 ss (take x-max (iterate #(conj % :s) []))
                 :let [path (into es ss)]
                 :when (square-2? g p path)]
             [p path]))
    )


  (for [a [1 2 3]
        :let [b (inc a)
              c (inc b)]]
    [a b c])
  )


(defn part-2 [input]
  (let [g (utils/grid input)
        ps (utils/points g)
        height (count g)
        width (count (first g))]

    (count (for [[^long x ^long y :as p] ps
                 :let [x-max (dec (- height x))
                       y-max (dec (- width y))]
                 es (take y-max (iterate #(conj % :e) [:e]))
                 ss (take x-max (iterate #(conj % :s) []))
                 :let [path (into es ss)]
                 :when (square-2? g p path)]
             [p path]))))

(comment
  (part-2 test-input)
  ;; => 4
  (part-2 test-input-2)
  ;; => 6
  (time (part-2 input))
  ;; => 1929
  )
