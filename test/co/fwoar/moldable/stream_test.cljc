(ns co.fwoar.moldable.stream-test
  "How a stream of Server-Sent Events is read (co.fwoar.moldable.stream/frames): the same
  on the JVM and in JavaScript, since a port reads its streams with it."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.stream :as stream]))

(deftest whole-frames-are-taken-and-the-rest-waits
  (testing "each frame ends at a blank line; what is left waits for more"
    (is (= [["{\"a\":1}" "{\"b\":2}"] "data: {\"c\""]
           (stream/frames "data: {\"a\":1}\n\ndata: {\"b\":2}\n\ndata: {\"c\""))))
  (testing "a frame cut across two chunks is read when its end has come"
    (let [[got more] (stream/frames "data: {\"a\"")
          [got2 more2] (stream/frames (str more ":1}\n\n"))]
      (is (= [] got))
      (is (= ["{\"a\":1}"] got2))
      (is (= "" more2))))
  (testing "a comment or a keep-alive is no event; a frame's other fields are left out"
    (is (= [["x"] ""] (stream/frames ": keep-alive\n\nevent: step\ndata: x\n\n"))))
  (testing "a frame of several data lines is its lines joined; the space after data: is optional"
    (is (= [["one\ntwo"] ""] (stream/frames "data: one\ndata:two\n\n"))))
  (testing "CRLF reads as LF"
    (is (= [["x"] ""] (stream/frames "data: x\r\n\r\n")))))
