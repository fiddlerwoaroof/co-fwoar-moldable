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
  - **the moves**: an attribute whose schema declares its moves (`:graph/moves`,
    co.fwoar.moldable.graph/moves) changes only by one of them — from a value it
    may go from to one it may go to — and a move that asks for a value of another
    attribute (`asks`) is given it, as the request's `with`:

      {\"attr\": \":ticket/status\", \"old\": \"doing\", \"new\": \"done\",
       \"with\": {\":ticket/outcome\": \"abc1234: drawn\"}}

    The value asked for is set with the move, whatever the object held of it
    before; nothing else may come with a change.
  - **the result**: the change is laid over the graph first (nothing written), and
    what it would alter is compared with what was asked.

  What is then written is the application's: it gives `change!` a writer."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.cap :as cap]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.graph :as g]))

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

(defn- unchangeable
  "Why the attribute `a` (its `spec`) cannot be set by a view, or nil: an identity,
  a part, a derived attribute, a reference or a many-valued one."
  [a spec k ident]
  (cond
    (nil? spec)                                   (str a " is not an attribute of the schema")
    (or (= k ident) (get spec ":db/unique"))      (str a " is an object's identity")
    (get spec ":db/isComponent")                  (str a " holds a part of the object")
    (= "derived" (get spec ":graph/layer"))       (str a " is derived")
    (= ":db.type/ref" (get spec ":db/valueType")) (str a " holds another object: not yet changed this way")
    (= ":db.cardinality/many" (get spec ":db/cardinality")) (str a " holds many values: not yet changed this way")))

(defn- the-move
  "The move a change of `a` from `old` to `new` makes, where its `spec` declares
  moves (co.fwoar.moldable.graph/moves) -> the move, or nil where it declares none;
  throws (400) where it declares some and this is none of them."
  [a spec old new]
  (let [ms (g/moves spec)]
    (when (seq ms)
      (or (some #(when (and (= old (:from %)) (= new (:to %))) %) ms)
          (refuse 400 a " does not move from " (shown old) " to " (shown new) " (its moves: "
                  (str/join ", " (for [{:keys [from to]} ms] (str from " → " to))) ")")))))

(defn checked
  "A change asked of the object `scope`, checked against the graph `db` and its
  `schema` (the schema file's map: \":attr\" -> its spec) -> {:ref :eid :attr :old
  :new :with}, or throws with a :status: 400 for what may not be asked, 404 for no
  such object, 409 when the object no longer holds `old` (:current says what it
  does; an `old` of \"\" is nothing where the object holds nothing).
  Where the attribute declares its moves the change must be one of them, and a move
  that asks for a value is given it in `with` ({\":attr\" value}: :with, the
  value asked for set with the move; {} where it asks for none).
  `ident` is the attribute an object's id is held in. Nothing is written.
  `holds`, where given, is (fn [attr]) -> [value]: what the object holds of the
  attribute now where the application writes it (nil: ask the graph). A graph that is
  built again after each change is behind until it is: a change that follows another
  at once is compared with what is held, and laid over the graph as that makes it."
  [db schema ident scope {:strs [attr old new with]} & [holds]]
  (when-not scope (refuse 400 "a change names the object it is scoped to (the " scope-header " header)"))
  (let [a    (attr-name attr)
        spec (get schema a)
        k    (keyword (subs a 1))
        with (if (map? with) (into {} (for [[wa v] with] [(attr-name wa) v])) {})]
    (cond
      (nil? spec)                                   (refuse 400 a " is not an attribute of the schema")
      (not (true? (get spec ":graph/writable")))    (refuse 400 a " is not an attribute a view may change (the schema does not mark it :graph/writable)")
      (unchangeable a spec k ident)                 (refuse 400 (unchangeable a spec k ident))
      (not (and (plain? old) (plain? new)))         (refuse 400 "a change's values are text, numbers, true, false or nothing")
      (= old new)                                   (refuse 400 "nothing to change: " a " from " (shown old) " to itself")
      (and (some? new) (seq (get spec ":graph/values")) (not (some #{new} (get spec ":graph/values"))))
      (refuse 400 a " is one of " (str/join ", " (get spec ":graph/values")) ", not " (shown new)))
    (let [eid (d/entid db [ident scope])]
      (when-not eid (refuse 404 "no object " scope))
      (let [built   (get (d/entity db eid) k)
            current (if-let [[v] (when holds (holds a))] v built)
            db      (if (= current built)
                      db
                      (d/db-with db (cond-> []
                                      (some? built)   (conj [:db/retract eid k built])
                                      (some? current) (conj [:db/add eid k current]))))
            ;; an object that holds nothing is changed from the empty text as from
            ;; nothing: a view that edits in place shows both alike (:edit)
            old     (if (and (nil? current) (= "" old)) nil old)
            _       (when (= old new) (refuse 400 "nothing to change: " a " from " (shown old) " to itself"))
            move    (the-move a spec old new)
            asks    (:asks move)
            ask-k   (when asks (keyword (subs (attr-name asks) 1)))
            given   (when asks (get with (attr-name asks)))]
        ;; what comes with a change is what its move asks for, and nothing else
        (when-let [extra (seq (remove #{(some-> asks attr-name)} (keys with)))]
          (refuse 400 "a change of " a (if move (str " from " (shown old) " to " (shown new)) "")
                  " sets nothing else (not " (str/join ", " (sort extra)) ")"))
        (when asks
          (when-let [why (unchangeable (attr-name asks) (get schema (attr-name asks)) ask-k ident)]
            (refuse 400 "the move asks for " (attr-name asks) ", which cannot be set: " why))
          (when (or (not (plain? given)) (str/blank? (str given)))
            (refuse 400 a " from " (shown old) " to " (shown new) " asks for " (attr-name asks)
                    (when (:label move) (str " (" (:label move) ")")))))
        (when-not (= current old)
          (throw (ex-info (str scope "'s " a " is " (shown current) ", not " (shown old))
                          {:status 409 :moldable/error true :current current})))
        ;; laid over the graph, the change alters this object's one attribute — and the
        ;; one its move asks for — and nothing else
        (let [held   (when asks (get (d/entity db eid) ask-k))
              tx     (cond-> []
                       (some? old) (conj [:db/retract eid k old])
                       (some? new) (conj [:db/add eid k new])
                       (and asks (some? held) (not= held given)) (conj [:db/retract eid ask-k held])
                       (and asks (not= held given)) (conj [:db/add eid ask-k given]))
              after  (d/db-with db tx)
              want   (cond-> (disj (facts-of db eid) [k old])
                       (some? new) (conj [k new])
                       asks        (-> (disj [ask-k held]) (conj [ask-k given])))
              have   (facts-of after eid)]
          (when-not (and (= want have)
                         (= (- (size after) (size db)) (- (count have) (count (facts-of db eid)))))
            (refuse 500 "the change would alter more than " a " of " scope ": not made"))
          {:ref scope :eid eid :attr a :old old :new new
           :with (if asks {(attr-name asks) given} {})})))))

(defn change!
  "Check a change (`checked`) and have the application write it: `write` is
  (fn [{:keys [ref eid attr old new with]}]), and what it answers is answered. The
  writer makes the change last — under its own lock, comparing again where what
  it writes to can change beneath it. `holds` is `checked`'s."
  [db schema ident scope body write & [holds]]
  (write (checked db schema ident scope body holds)))
