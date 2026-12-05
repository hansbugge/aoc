(ns hansbugge.year2026.day5
  (:require
   [clojure.math.combinatorics :as combo]
   [clojure.set :as set]
   [clojure.string :as str]
   [hansbugge.utils :as utils]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defonce input (utils/fetch-input {:year 2026 :day 5}))
(def test-input "[9] [*9] [/2] [1->9] [oct] [bksp]")


(defn parse-op [op]
  (let [[_ g1 _ g2 g3] (re-find #"\[(\*|/||((\d+)->))(\d+)\]" op)]
    (cond
      (some? g2) {:op :replace :args [g2 g3]}
      (= "" g1) {:op :append :args [g3]}
      (= "*" g1) {:op :mult :args [g3]}
      (= "/" g1) {:op :div :args [g3]}
      (= "[oct]" op) {:op :oct}
      (= "[bksp]" op) {:op :bksp})))

(defn parse [input]
  (->> (str/split input #"\s")
       (mapv parse-op)))

(comment
  (parse test-input)
  ;; => [{:op :append, :args ["9"]}
  ;;     {:op :mult, :args ["9"]}
  ;;     {:op :div, :args ["2"]}
  ;;     {:op :replace, :args ["1" "9"]}
  ;;     {:op :oct}
  ;;    {:op :bksp}]
  )

(defn evaluate-1 [state {:keys [op args]}]
  (case op
    :replace (str/replace state (first args) (second args))
    :append (str (when (not= "0" state) state) (first args))
    :mult (-> (parse-long state)
              (* (parse-long (first args)))
              str)
    :div (-> (parse-long state)
             (quot (parse-long (first args)))
             str)
    :oct (Long/toOctalString (parse-long state))
    :bksp (if (= 1 (count state))
            "0"
            (subs state 0 (dec (count state))))
    state))

(defn evaluate [state ops]
  (reduce evaluate-1 state ops))

(comment
  (evaluate "0" (parse "[2] [*10] [oct] [/2] [bksp] [1->9]"))
  )

(defn part-1 [input]
  (let [possible-ops (conj (parse input) {:op :noop})]
    (->> (into #{}
               (map (fn [ops] (parse-long (evaluate "0" ops))))
               (combo/selections possible-ops 3))
         (apply +))))

(comment
  (part-1 test-input)
  ;; => 4268
  (part-1 input)
  ;; => 29224
  )

(defn part-2 [input]
  (let [available-ops (parse input)]
    (->> (loop [states #{"0"}]
           (let [new-states (set (for [state states
                                       op available-ops
                                       :let [res (evaluate-1 state op)]
                                       :when (<= (count res) 4)]
                                   res))]
             (if (set/subset? new-states states)
               states
               (recur (into states new-states)))))
         (map parse-long)
         (apply +))))

(comment
  (part-2 test-input)
  ;; => 35332647
  (part-2 input)
  ;; => 38184659
  )
