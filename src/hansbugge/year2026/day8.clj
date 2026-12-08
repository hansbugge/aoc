(ns hansbugge.year2026.day8
  (:require
   [clojure.math :as math]
   [clojure.string :as str]
   [hansbugge.utils :as utils]
   [medley.core :as m]))

(set! *warn-on-reflection* true)
;; (set! *unchecked-math* :warn-on-boxed)

(defonce input (utils/fetch-input {:year 2026 :day 8}))
(def test-input "Seed: abcde
Password start: 60
Password length: 8
")

(defn parse [input]
  (let [[seed start length] (str/split-lines input)]
    {:seed (second (re-find #"Seed: (.+)" seed))
     :password-start (-> (re-find #"Password start: (.+)" start)
                         second
                         parse-long)
     :password-length (-> (re-find #"Password length: (.+)" length)
                          second
                          parse-long)}))

(defn read-password [s ^long start ^long length]
  (let [start (dec start)
        end (+ start length)]
    (when (<= end (count s))
      (subs s start end))))

(comment
  (read-password "abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc" 60 8)
  ;; => "dceacbed"
  )

(defn part-1 [input]
  (let [{:keys [seed password-start password-length]} (parse input)]
    (loop [s seed
           step 1]
      (if-some [password (read-password s password-start password-length)]
        password
        (let [part (subs s (dec step) (dec (* 2 step)))]
          (recur (str s (str/reverse part)) (inc step)))))))

(comment
  (part-1 test-input)
  ;; => "dceacbed"
  (part-1 input)
  ;; => "hfdwnrcnqcdwnqhf"
  )

(defn find-N
  "find the smallest N such that m <= N(N+1)/2"
  [m]
  (let [N (bigint (math/sqrt (* 2 m)))
        ;; from below
        N (loop [N N]
            (if (< (quot (* N (inc N)) 2) m)
              (recur (inc N))
              N))
        ;; from above
        N (loop [N N]
            (if (<= m (quot (* (dec N) N) 2))
              (recur (dec N))
              N))]
    N))

(defn char-at [^String seed p]
  (let [seed-len (count seed)]
    (loop [p p]
      (if (< seed-len p)
        (let [;; m: how far past the seed is p
              m (- p seed-len)
              ;; the step that wrote p is smallest N such that m <= N(N+1)/2
              N (find-N m)
              ;; the k-th letter written in that step.
              k (- m (quot (* (dec N) N) 2))]
          ;; go back to the "previous" p
          (recur (- (* 2 N) k)))
        (.charAt seed (dec p))))))

(defn solve [seed password-start password-length]
  (->> (range password-length)
       (map #(char-at seed (+ password-start %)))
       (apply str)))

(defn part-2 [input]
  (let [{:keys [seed password-start password-length]} (parse input)]
    (solve seed (+ 100000000000000N password-start) password-length)))

(comment
  (part-2 test-input)
  ;; => "edebcaac"
  (part-2 input)
  ;; => "rchfddcqnrchfnwd"
  )
