(ns hansbugge.year2026.day7
  (:require
   [better-cond.core :as b]
   [clojure.string :as str]
   [hansbugge.utils :as utils]
   [medley.core :as m]))

(set! *warn-on-reflection* true)

(defonce input (utils/fetch-input {:year 2026 :day 7}))
(def test-input "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
")

(defn parse-line [s]
  (let [[ident pos] (str/split s #" is ")]
    [ident
     (b/cond
       :let [[_ between-a between-b] (re-find #"between (.+) and (.+)" pos)]
       between-a [:between between-a between-b]
       :let [[_ dx dy from] (re-find #"((?:\+|-)\d+),((?:\+|-)\d+) from (.+)" pos)]
       dx [:from [(parse-long dx) (parse-long dy)] from]
       :let [[_ x y] (re-find #"at (\d+),(\d+)" pos)]
       x [:at [(parse-long x) (parse-long y)]])]))

(defn part-1 [input]
  (let [parsed-map (into {} (map parse-line) (str/split-lines input))
        evalfn (fn evalfn [loc]
                 (let [[op arg1 arg2] (parsed-map loc)]
                   (case op
                     :at arg1
                     :between (let [[^long x1 ^long y1] (evalfn arg1)
                                    [^long x2 ^long y2] (evalfn arg2)]
                                [(quot (+ x1 x2) 2)
                                 (quot (+ y1 y2) 2)])
                     :from (mapv + arg1 (evalfn arg2)))))
        [x y] (evalfn "SHOVEL")]
    (str x "," y)))

(comment
  (part-1 test-input)
  ;; => "10185,13797"
  (part-1 input)
  ;; => "14500,16325"
  )

(defn parse-line-2 [s]
  (let [[ident pos] (str/split s #" is ")]
    [ident
     (b/cond
       :let [[_ between-a between-b] (re-find #"between (.+) and (.+)" pos)]
       ;; [constants {var coefficient}]
       between-a [[0 0] {between-a 1/2 between-b 1/2}]
       :let [[_ dx dy from] (re-find #"((?:\+|-)\d+),((?:\+|-)\d+) from (.+)" pos)]
       dx [(mapv parse-long [dx dy]) {from 1}]
       :let [[_ x y] (re-find #"at (\d+),(\d+)" pos)]
       x [(mapv parse-long [x y]) {}])]))

(def equations (into [] (map parse-line-2) (str/split-lines input)))
(def vars (vec (set (into (mapv first equations) (mapcat #(keys (second %))) (map second equations)))))


(def equations-m
  {:vars vars
   :m (let [idx (zipmap vars (range))
            zeros (vec (repeat (count vars) 0))]
        (mapv (fn [[v [const deps]]]
                (let [row (update zeros (idx v) + 1)
                      row (reduce-kv (fn [r u c] (update r (idx u) - c)) row deps)]
                  (into row const)))
              equations))})

;; Gauss–Jordan to reduced row echelon form.
;; n = number of unknown columns; the rest are right-hand sides.
(defn gauss-jordan [m n]
  (loop [m m
         col 0
         r 0
         pivots {}]
    (if (or (= col n) (= r (count m)))
      {:m m :pivots pivots}
      (if-let [p (m/find-first #(not (zero? (get-in m [% col]))) (range r (count m)))]
        (let [m    (assoc m r (m p) p (m r))            ; swap pivot row up
              pv   (get-in m [r col])
              prow (mapv #(/ % pv) (m r))               ; scale pivot to 1
              m    (vec (map-indexed                    ; clear column everywhere else
                         (fn [i row]
                           (let [f (row col)]
                             (cond (= i r)   prow
                                   (zero? f) row
                                   :else     (mapv - row (map #(* f %) prow)))))
                         m))]
          (recur m (inc col) (inc r) (assoc pivots col r)))
        (recur m (inc col) r pivots)))))                ; no pivot: free column


(defn solve-for
  [target]
  (let [{:keys [^clojure.lang.PersistentVector vars m]} equations-m
        n (count vars)
        j (.indexOf vars target)
        {:keys [m pivots]} (gauss-jordan m n)]
    (when-let [r (pivots j)]
      (let [row (m r)]
        {:const (subvec row n)
         :deps  (into {} (for [k (range n)
                               :when (and (not= k j) (not (zero? (row k))))]
                           [(vars k) (- (row k))]))}))))

(comment
  (solve-for "X")
  ;; => {:const [19344N 15159N], :deps {}}
  )
