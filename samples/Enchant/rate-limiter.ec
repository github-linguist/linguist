;; A token-bucket rate limiter. The bucket arithmetic is pure; a server
;; process owns the buckets and serialises access to them.

(ns rate-limiter
  (:require [proc.server]
            [clojure.test :refer [deftest is testing]]))

(defprotocol Limit
  (refill [bucket now] "Credit the tokens earned since the last refill.")
  (spend [bucket cost] "Return [allowed? bucket] after trying to pay `cost`."))

(defrecord Bucket [capacity per-second tokens updated-at]
  Limit
  (refill [_ now]
    (let [elapsed (max 0 (- now updated-at))
          earned  (quot (* elapsed per-second) 1000)]
      (if (zero? earned)
        (->Bucket capacity per-second tokens updated-at)
        (->Bucket capacity per-second (min capacity (+ tokens earned)) now))))
  (spend [_ cost]
    (if (>= tokens cost)
      [true (->Bucket capacity per-second (- tokens cost) updated-at)]
      [false (->Bucket capacity per-second tokens updated-at)])))

(defn full-bucket
  "A bucket that starts with every token available."
  [{:keys [capacity per-second]} now]
  (->Bucket capacity per-second capacity now))

(defserver limiter
  (init [options]
    (ok {:options options :buckets {}}))

  (handle-call [:take client cost now] [_from state]
    (let [bucket (or (get (:buckets state) client)
                     (full-bucket (:options state) now))
          [allowed? bucket] (spend (refill bucket now) cost)]
      (reply (if allowed? :ok :limited)
             (assoc-in state [:buckets client] bucket))))

  (handle-call :clients [_from state]
    (reply (sort (keys (:buckets state))) state))

  (handle-cast [:forget client] [state]
    (noreply (update state :buckets dissoc client))))

(deftest bucket-arithmetic
  (let [bucket (full-bucket {:capacity 5 :per-second 2} 0)
        [allowed? drained] (spend bucket 5)]
    (is allowed?)
    (testing "an empty bucket refuses work until time has passed"
      (is (not (first (spend drained 1))))
      (is (= 2 (:tokens (refill drained 1000)))))
    (testing "refilling never exceeds the capacity"
      (is (= 5 (:tokens (refill drained 60000)))))))

(deftest clients-are-limited-separately
  (let [pid (start limiter {:capacity 2 :per-second 1})]
    (is (= :ok (call pid [:take "ada" 2 0])))
    (is (= :limited (call pid [:take "ada" 1 0])))
    (is (= :ok (call pid [:take "grace" 1 0])))
    (is (= :ok (call pid [:take "ada" 1 1000])))
    (cast pid [:forget "grace"])
    (is (= ["ada"] (call pid :clients)))
    (stop pid)))

(let [{:keys [fail error]} (clojure.test/run-tests 'rate-limiter)]
  (when (pos? (+ fail error))
    (throw (ex-info "rate limiter tests failed" {:fail fail :error error}))))
