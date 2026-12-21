(ns co.fwoar.moldable.platform-test
  "The two files of co.fwoar.moldable.platform (.clj and .cljs) give the same answers:
  one list of expectations, met on the JVM and on node."
  (:require [clojure.test :refer [deftest is testing]]
            [co.fwoar.moldable.interact :as interact]
            [co.fwoar.moldable.objects :as objects]
            [co.fwoar.moldable.platform :as platform]
            [co.fwoar.moldable.routes :as routes]
            [co.fwoar.moldable.views :as views]))

(def ^:private e-acute (str (char 0xe9)))

(deftest a-url-component
  (let [text (str "a b+c!'()~*%/:&=" e-acute)]
    (is (= "a%20b%2Bc!'()~*%25%2F%3A%26%3D%C3%A9" (platform/encode-component text)))
    (testing "and an address's part, which keeps a colon (facts#bd34bce8)"
      (is (= "a%20b%2Bc!'()~*%25%2F:%26%3D%C3%A9" (views/url-encode text) (routes/component text)))
      (is (= text (platform/decode-component (routes/component text)))))
    (is (= text (platform/decode-component (platform/encode-component text))))
    (is (= "a+b%2Bc%21%27%28%29%7E*%25%2F%3A%26%3D%C3%A9" (objects/form-encode text))))
  (testing "one that cannot be read is left as it is"
    (is (= "100%" (interact/decode-component "100%")))))

(deftest text
  (is (= [101 0x301] (map #(platform/code-at (platform/decomposed e-acute) %) [0 1])))
  (is (= [[0 2] [4 7]] (platform/spans "ab+" "ab--abb"))))

(deftest values
  (is (= {"a" [1 nil true]} (platform/read-json "{\"a\":[1,null,true]}")))
  (is (= ["1" "0.5" "1e+21" "1e-7"] (map platform/number-json [1.0 0.5 1e21 1e-7])))
  (is (= "2026-01-02T00:00:00.000Z" (platform/instant-text #inst "2026-01-02")))
  (is (= "0.1235" (platform/fixed 0.12347 4)))
  (let [a {:x 1} b (assoc a :x 1 :y 2)]
    (is (= (platform/identity-token a) (platform/identity-token a)))
    (is (not= (platform/identity-token a) (platform/identity-token b)))))
