(ns co.fwoar.moldable.progress-test
  "What a client does when its followed stream is lost (co.fwoar.moldable.progress/
  stream-lost, reopen-wait): the same on the JVM and in JavaScript, since every port asks
  it (facts#8fc2b25f). The random source is given, so the waits are known."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.progress :as progress]))

(defn- always [x] (constantly x))

(deftest a-wait-is-full-jitter-under-a-bound-that-doubles
  (testing "the bound is a second, doubling with each try, capped at thirty"
    (is (= [1000 2000 4000 8000 16000 30000 30000]
           (mapv #(progress/reopen-wait % (always 1)) [0 1 2 3 4 5 40]))))
  (testing "the wait is drawn from the whole of [0, bound): a random 0 waits not at all, a half half the bound"
    (is (= [0 0 0] (mapv #(progress/reopen-wait % (always 0)) [0 3 9])))
    (is (= [500 4000 15000] (mapv #(progress/reopen-wait % (always 0.5)) [0 3 9]))))
  (testing "the wait is whole milliseconds, below the bound"
    (is (= 999 (progress/reopen-wait 0 (always 0.9999))))))

(deftest a-refusal-turns-off-and-anything-else-is-tried-again
  (testing "the server refused the stream as it was opened: its sources are not followed"
    (doseq [status [400 401 403 404 410]]
      (is (= {"do" "unfollow"} (progress/stream-lost {"status" status "attempt" 3} (always 0.5))) status)))
  (testing "a connection lost before the stream opened is tried again, the wait growing with the tries"
    (is (= {"do" "again" "wait" 500 "attempt" 1} (progress/stream-lost {} (always 0.5))))
    (is (= {"do" "again" "wait" 2000 "attempt" 3} (progress/stream-lost {"attempt" 2} (always 0.5)))))
  (testing "… and so is one lost once it had opened (its tries were reset when it opened)"
    (is (= {"do" "again" "wait" 250 "attempt" 1} (progress/stream-lost {"opened" true "attempt" 0} (always 0.25)))))
  (testing "a server that could not answer (5xx) is asked again, as a lost connection is"
    (doseq [status [500 502 503 504]]
      (is (= {"do" "again" "wait" 1000 "attempt" 2} (progress/stream-lost {"status" status "attempt" 1} (always 0.5))) status)))
  (testing "a stream the server ended once open is opened again at once; one ended before it opened waits"
    (is (= {"do" "again" "wait" 0 "attempt" 0} (progress/stream-lost {"ended" true "opened" true "attempt" 4} (always 0.5))))
    (is (= {"do" "again" "wait" 500 "attempt" 1} (progress/stream-lost {"ended" true} (always 0.5))))))
