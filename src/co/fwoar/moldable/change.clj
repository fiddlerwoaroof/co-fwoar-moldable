(ns co.fwoar.moldable.change
  "A view changes the object it presents: one attribute, from the value the view
  saw to a new one (compare-and-set). This is the framework's write for a UI, and
  it is narrow on purpose.

  The request names no entity and carries no transaction. It is

    POST <store>/change    Moldable-Scope: <the object's id>
    {\"attr\": \":ticket/status\", \"old\": \"open\", \"new\": \"doing\"}

  and three things hold it to the object:

  - **the token**: the server narrows the request's token to the scope before
    anything is done with it (`narrow`: caveats only restrict, so the narrowed
    token can do nothing the request's could not), and a change with no scope is
    refused. The scope is the caller's to choose — this is the holder narrowing
    its own token, done for it because a session cookie cannot be read by the
    page — so it guards against a view writing beyond its object, not against
    hostile code in the page.
  - **the form**: the entity is the scope's; the attribute must be one the schema
    marks `:graph/writable`, never an identity, a component or a derived one, nor
    (yet) a reference or a many-valued one; the values are plain.
  - **the result**: the change is laid over the graph first (nothing written), and
    what it would alter is compared with what was asked.

  What is then written is the application's: it gives `change!` a writer."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.cap :as cap]
            [co.fwoar.moldable.db :as d]))

(def scope-header
  "The request header that names the object a change is scoped to."
  "moldable-scope")

(defn- refuse [status & msg]
  (throw (ex-info (apply str msg) {:status status :moldable/error true})))

(defn scope
  "The object a request is scoped to (its `Moldable-Scope` header), or nil."
  [request]
  (not-empty (str/trim (str (get-in request [:headers scope-header] "")))))

(defn narrow
  "The token narrowed to one operation on one object: what a change is
  authorized with, in place of the token the request carried."
  [keeper token op scope]
  (cap/attenuate keeper token [(str "allow " op) (str "ref " (cap/ref-item scope))]))

(defn permitted?
  "Does the request's token, narrowed to `op` on `scope`, allow it there (`ctx`:
  what else the keeper's caveats are checked against)? The narrowed token is the
  only one consulted."
  [keeper token op scope ctx]
  (let [t (some->> (try (narrow keeper token op scope) (catch clojure.lang.ExceptionInfo _ nil)) ; not a token
                   (cap/decode keeper))]
    (boolean (and t (cap/authentic? keeper t) (cap/permits? t (assoc ctx :op op :ref scope))))))

(defn attr-name
  "An attribute as the schema's file names it (\":ticket/status\"), however the
  request wrote it (with the colon or without)."
  [a]
  (let [a (str/trim (str a))]
    (if (str/starts-with? a ":") a (str ":" a))))

(defn- plain? [v] (or (nil? v) (string? v) (number? v) (boolean? v)))

(defn- shown [v] (if (nil? v) "nothing" (pr-str v)))

(defn- facts-of
  "An entity's facts, as a set of [attribute value]."
  [db eid]
  (set (map (juxt :a :v) (d/datoms db :eavt eid))))

(defn- size
  "How many facts the graph holds, the engine's own stamp on a transaction aside."
  [db]
  (count (remove #(= :db/txInstant (:a %)) (d/datoms db :eavt))))

(defn checked
  "A change asked of the object `scope`, checked against the graph `db` and its
  `schema` (the schema file's map: \":attr\" -> its spec) -> {:ref :eid :attr :old
  :new}, or throws with a :status: 400 for what may not be asked, 404 for no such
  object, 409 when the object no longer holds `old` (:current says what it does;
  an `old` of \"\" is nothing where the object holds nothing).
  `ident` is the attribute an object's id is held in. Nothing is written."
  [db schema ident scope {:strs [attr old new]}]
  (when-not scope (refuse 400 "a change names the object it is scoped to (the " scope-header " header)"))
  (let [a    (attr-name attr)
        spec (get schema a)
        k    (keyword (subs a 1))]
    (cond
      (nil? spec)                                   (refuse 400 a " is not an attribute of the schema")
      (not (true? (get spec ":graph/writable")))    (refuse 400 a " is not an attribute a view may change (the schema does not mark it :graph/writable)")
      (or (= k ident) (get spec ":db/unique"))      (refuse 400 a " is an object's identity")
      (get spec ":db/isComponent")                  (refuse 400 a " holds a part of the object")
      (= "derived" (get spec ":graph/layer"))       (refuse 400 a " is derived")
      (= ":db.type/ref" (get spec ":db/valueType")) (refuse 400 a " holds another object: not yet changed this way")
      (= ":db.cardinality/many" (get spec ":db/cardinality")) (refuse 400 a " holds many values: not yet changed this way")
      (not (and (plain? old) (plain? new)))         (refuse 400 "a change's values are text, numbers, true, false or nothing")
      (= old new)                                   (refuse 400 "nothing to change: " a " from " (shown old) " to itself")
      (and (some? new) (seq (get spec ":graph/values")) (not (some #{new} (get spec ":graph/values"))))
      (refuse 400 a " is one of " (str/join ", " (get spec ":graph/values")) ", not " (shown new)))
    (let [eid (d/entid db [ident scope])]
      (when-not eid (refuse 404 "no object " scope))
      (let [current (get (d/entity db eid) k)
            ;; an object that holds nothing is changed from the empty text as from
            ;; nothing: a view that edits in place shows both alike (:edit)
            old     (if (and (nil? current) (= "" old)) nil old)]
        (when (= old new) (refuse 400 "nothing to change: " a " from " (shown old) " to itself"))
        (when-not (= current old)
          (throw (ex-info (str scope "'s " a " is " (shown current) ", not " (shown old))
                          {:status 409 :moldable/error true :current current})))
        ;; laid over the graph, the change alters this object's one attribute and
        ;; nothing else
        (let [tx     (cond-> []
                       (some? old) (conj [:db/retract eid k old])
                       (some? new) (conj [:db/add eid k new]))
              after  (d/db-with db tx)
              want   (cond-> (disj (facts-of db eid) [k old]) (some? new) (conj [k new]))
              have   (facts-of after eid)]
          (when-not (and (= want have)
                         (= (- (size after) (size db)) (- (count have) (count (facts-of db eid)))))
            (refuse 500 "the change would alter more than " a " of " scope ": not made"))
          {:ref scope :eid eid :attr a :old old :new new})))))

(defn change!
  "Check a change (`checked`) and have the application write it: `write` is
  (fn [{:keys [ref eid attr old new]}]), and what it answers is answered. The
  writer makes the change last — under its own lock, comparing again where what
  it writes to can change beneath it."
  [db schema ident scope body write]
  (write (checked db schema ident scope body)))
