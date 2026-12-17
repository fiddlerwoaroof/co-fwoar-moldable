(ns co.fwoar.moldable.shared-room-test
  "One place grants claims, and whoever may edit the list is never told of them."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [co.fwoar.moldable.shared-list :as sl]
            [co.fwoar.moldable.shared-room :as room]))

(def ^:private home
  (-> sl/empty-list (sl/add "home" "a" {"title" "Kettle"}) (sl/add "home" "b" {"title" "Lamp"})))

(def ^:private held (first (room/ask room/empty-room "edit" {"op" "sync" "list" home})))

(defn- claim [r item who] (room/ask r "claim" {"op" "claim" "item" item "by" (str who "'s name") "holder" who}))

(deftest a-claim-is-one-persons
  (let [[r one]  (claim held "a" "ann-secret")
        [r2 two] (claim r "a" "bob-secret")]
    (is (= 200 (get one "status")))
    (is (= 409 (get two "status")))
    (is (= r r2))
    (is (= {"by" "ann-secret's name" "mine" true} (get-in one ["claims" "a"])))
    (is (= {"by" "ann-secret's name" "mine" false} (get-in two ["claims" "a"])))
    (is (= 200 (get (second (claim r "a" "ann-secret")) "status")) "asked again, it is still theirs")
    (is (= 409 (get (second (room/ask r "claim" {"op" "release" "item" "a" "holder" "bob-secret"})) "status")))
    (let [[r _] (room/ask r "claim" {"op" "release" "item" "a" "holder" "ann-secret"})]
      (is (= 200 (get (second (claim r "a" "bob-secret")) "status")) "given back, another's"))))

(deftest nobody-is-told-anothers-secret
  (let [[r answer] (claim held "a" "ann-secret")]
    (is (not (str/includes? (pr-str (second (room/ask r "claim" {"op" "sync" "holder" "bob-secret"}))) "ann-secret\"")))
    (is (= true (get-in answer ["claims" "a" "mine"])))))

(deftest the-owner-is-not-told
  (let [[r _]   (claim held "a" "ann-secret")
        ask     (fn [r l] (room/ask r "edit" {"op" "sync" "list" l}))
        gone    (sl/remove-item home "home" "a")]
    (is (= (second (ask held home)) (second (ask r home))))
    (is (= (second (ask held gone)) (second (ask r gone))) "nor when what they remove was claimed")
    (is (= 403 (get (second (room/ask r "edit" {"op" "claim" "item" "a" "holder" "x"})) "status")))))

(deftest who-may-claim-does-not-edit
  (let [[r answer] (room/ask held "claim" {"op" "sync" "list" (sl/add home "x" "c" {"title" "Rug"})})]
    (is (= held r))
    (is (= 200 (get answer "status")))))

(deftest what-was-removed-is-not-claimed
  (let [[r _] (room/ask held "edit" {"op" "sync" "list" (sl/remove-item home "home" "a")})]
    (is (= 404 (get (second (claim r "a" "ann")) "status")))
    (is (= 404 (get (second (claim r "never" "ann")) "status")))))

(deftest what-is-not-a-list-changes-nothing
  (doseq [l [[] "x" {"clock" -1 "items" {}} {"clock" 1 "items" {"a" {"fields" {"title" ["t" [1e12 "x"]]}}}}
             {"clock" 99999999999 "items" {}}
             {"clock" 1 "items" {"a" {"fields" {"title" [{"nested" 1} [1 "x"]]}}}}
             {"clock" 1 "items" {"a" {"fields" {"title" ["t" [99999999999 "x"]]}}}}]]
    (let [[r answer] (room/ask held "edit" {"op" "sync" "list" l})]
      (is (= [400 held] [(get answer "status") r]) (pr-str l))))
  (is (= 403 (get (second (room/ask held nil {"op" "sync"})) "status"))))
