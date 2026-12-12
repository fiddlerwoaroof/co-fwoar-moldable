(ns co.fwoar.moldable.json-test
  "What co.fwoar.moldable.json writes, as literal text: the same expectations on the
  JVM (clojure -M:test) and in JavaScript (the :test build of shadow-cljs.edn, run by
  node), so a pass on both says the two write the same bytes. On the JVM it is also
  held against what each platform's own writer would have written."
  (:require [clojure.test :refer [deftest is testing]]
            #?(:clj [clojure.data.json :as data-json])
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.ui :as ui]))

(deftest a-string-is-spelled-as-a-browser-spells-it
  (testing "a slash is itself (ticket:49c3b3f0: the JVM's writer wrote \\/)"
    (is (= "[\"schema-remove\",\":book/pages\"]" (json/write ["schema-remove" ":book/pages"])))
    (is (= "\"</script>\"" (json/write "</script>"))))
  (testing "characters beyond ASCII are themselves, a pair of surrogates included"
    (is (= "\"café ✕ 日本\"" (json/write "café ✕ 日本")))
    (is (= "\"😀\"" (json/write "😀"))))
  (testing "the separators U+2028 and U+2029 are themselves"
    (is (= "\"a\u2028b\u2029c\"" (json/write "a\u2028b\u2029c"))))
  (testing "quotes and the backslash are escaped; <, > and & are not JSON's to escape"
    (is (= "\"say \\\"hi\\\" \\\\ 'x' <b> & co\"" (json/write "say \"hi\" \\ 'x' <b> & co"))))
  (testing "control characters: the short names, then \\u00xx in lower case"
    (is (= "\"\\b\\f\\n\\r\\t\\u0000\\u001f\"" (json/write "\b\f\n\r\t\u0000\u001f")))
    (is (= "\"\u007f\"" (json/write "\u007f")) "U+007F is not a control JSON escapes"))
  (testing "a surrogate with no partner is escaped, as a well-formed JSON.stringify does"
    (is (= "\"\\ud83d\"" (json/write "\ud83d")))
    (is (= "\"x\\ude00y\"" (json/write "x\ude00y")))))

(deftest numbers-are-printed-as-javascript-prints-them
  (is (= "[1,-2,0,1,0.5,-0.25,100,1234567.125]" (json/write [1 -2 0 1.0 0.5 -0.25 100.0 1234567.125])))
  (is (= "[1e+21,1.5e+22,1e-7,-2.5e-9,0.000001,123456789012345680000]"
         (json/write [1e21 1.5e22 1e-7 -2.5e-9 1e-6 1.2345678901234568e20])))
  (is (= "[null,null,null]" (json/write [##NaN ##Inf ##-Inf]))))

(deftest names-collections-and-order
  (is (= "[null,true,false]" (json/write [nil true false])))
  (testing "a keyword is its name as a value, the whole of itself as a key; a symbol is its text"
    (is (= "[\"b\",\"c\",\"n/s\"]" (json/write [:a/b :c 'n/s])))
    (is (= "{\"a/b\":1,\"c\":2,\"d\":3}" (json/write (array-map :a/b 1 :c 2 "d" 3)))))
  (testing "a small map keeps its order; a large unsorted one is written by its keys; a set by its elements"
    (is (= "{\"z\":1,\"a\":[]}" (json/write (array-map "z" 1 "a" []))))
    (is (= "{\"a\":0,\"b\":1,\"c\":2,\"d\":3,\"e\":4,\"f\":5,\"g\":6,\"h\":7,\"i\":8,\"j\":9}"
           (json/write (zipmap ["j" "c" "a" "h" "e" "f" "g" "d" "i" "b"] [9 2 0 7 4 5 6 3 8 1]))))
    (is (= "[\"a\",\"b\",\"c\",1,2]" (json/write #{"c" 2 "a" 1 "b"})))
    (is (= "[[1,{\"k\":[]}],[]]" (json/write (list [1 {"k" ()}] [])))))
  (testing "an instant is written as a JavaScript Date writes itself"
    (is (= "\"2026-01-02T03:04:05.000Z\"" (json/write #inst "2026-01-02T03:04:05Z")))))

(deftest an-attribute-holds-the-same-bytes-on-both-sides
  (is (= "[&quot;fact-retract&quot;,&quot;book:sicp&quot;,&quot;:book/pages&quot;,&quot;657&quot;]"
         (ui/attr-json ["fact-retract" "book:sicp" ":book/pages" "657"])))
  (is (= "[&quot;open&quot;,{&quot;value&quot;:&quot;café/&lt;a&gt; &amp; &#39;b&#39; \u2028&quot;}]"
         (ui/attr-json ["open" {"value" "café/<a> & 'b' \u2028"}])))
  (is (= " data-command=\"[&quot;go&quot;,&quot;a/b&quot;]\"" (ui/command-attr ["go" "a/b"]))))

#?(:clj
   (deftest what-the-platforms-own-writers-wrote
     ;; the JVM's writer, as attr-json called it before: not what a browser writes
     (is (= "[\":book\\/pages\",\"caf\\u00e9\",1.0]" (data-json/write-str [":book/pages" "café" 1.0])))
     (is (= "[\":book/pages\",\"café\",1]" (json/write [":book/pages" "café" 1.0])))
     (testing "what is written reads back as what was given"
       (let [v ["a/b" "é\u2028" "q\"\\" {"k" [1 2.5 nil true]} "\ud83d" "😀" "\u0001"]]
         (is (= v (data-json/read-str (json/write v))))))))

#?(:cljs
   (deftest it-is-what-json-stringify-writes
     (doseq [v [["schema-remove" ":book/pages"] "café ✕ 😀" "a b c" "q\"\\ <b> & 'x'"
                "\b\f\n\r\t\u0000\u001f\u007f" "\ud83d" "x\ude00y"
                [1 -2 0 0.5 1e21 1.5e22 1e-7 -2.5e-9 1e-6 1.2345678901234568e20 ##NaN ##Inf]
                {"k" [nil true false {"z" 1 "a" []}]} [:c 'n]]]
       (is (= (js/JSON.stringify (clj->js v)) (json/write v))))))
