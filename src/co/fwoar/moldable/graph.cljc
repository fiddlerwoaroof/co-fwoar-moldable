;; (the query half of what was wiki.graph.core)
(ns co.fwoar.moldable.graph
  "The graph a moldable UI is drawn over: a datascript db, queried in Datalog.

  The framework has conventions of its own, for its own things — the kinds of
  thing there are, which are entities of the graph (:type/name, :type/isa, and
  for a computed type :type/when), from which each object's :entity/isa is
  derived — and it adapts to an application for the rest: what an object is
  (which entities are the application's objects, what each is called, how one
  is found by the name the application gives it) is asked of the *host*, which
  the application sets once with `adapt!`.

    (adapt! {:entid       (fn [db ref]) -> the entity a ref names, or nil
             :object?     (fn [db eid]) -> is this entity one of the host's objects?
             :describe    (fn [db eid]) -> {:eid :ref :title :ns :exists}
             :primary-type (fn [db e]) -> the one type an entity is given (`e`
                           its id, or the entity itself where the caller has it:
                           read it with `entity`)
             :object-types (fn [db]) -> [{:name :isa [supertype ...] :doc}]: types the
                           application's objects declare (a prototype its instances
                           refine), made types of the graph as it is derived
             :href        (fn [ref]) -> an object's address
             :colors      (fn []) -> {:ns of a described object -> the colour of its node in a graph}
             :link-attr   the attribute by which one object links to another, drawn among a graph's nodes
             :explorer-href (fn [src inputs view]) -> where a query is explored (default /graph?q=…)
             :ident       the attribute an object is named by in a transaction's lookup refs ([\":node/ref\" \"x\"])})

  Without a host an entity is its id: no refs, no titles, the type `entity`.

  Here also: what a query may call (a security boundary), reading and running
  queries, and shaping their results. Portable (.cljc) and pure."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [co.fwoar.moldable.db :as d]
            [co.fwoar.moldable.json :as json]
            [co.fwoar.moldable.platform :as platform]))

;; ---------------------------------------------------------------- the host

(defonce ^{:doc "What the application says of its objects (see the namespace docstring)."}
  host
  (atom {:entid        (fn [_db _ref] nil)
         :object?      (fn [_db _eid] false)
         :describe     (fn [_db eid] {:eid eid :title (str "#" eid) :exists true})
         :primary-type (fn [_db _eid] "entity")
         :object-types (fn [_db] [])
         :href         (fn [ref] (str "/" ref))
         :colors       (fn [] {})
         :link-attr    nil
         :ident        nil}))

(defn adapt!
  "Tell the framework what the application's objects are: a map of any of
  :entid, :object?, :describe, :primary-type (see the namespace docstring)."
  [m]
  (swap! host merge m))

(defn entid "The entity a ref names, or nil." [db ref] ((:entid @host) db ref))
(defn describe
  "Display info for an entity id: {:eid :ref :title :ns :exists} — what the
  entity is called wherever it is drawn (a table's cell, a graph's node)."
  [db eid]
  ((:describe @host) db eid))
(defn entity
  "An entity, given its id or the entity itself (co.fwoar.moldable.db/entity's): a
  caller that asks several things of one entity passes the entity it has, and
  what each reads of it is read once."
  [db e]
  (if (number? e) (d/entity db e) e))

(defn primary-type
  "The one type an entity is given: `e` its id, or the entity (`entity`)."
  [db e]
  ((:primary-type @host) db e))

(defn kw
  "\":node/ref\" -> :node/ref; anything else is returned unchanged."
  [x]
  (if (and (string? x) (> (count x) 1) (str/starts-with? x ":"))
    (keyword (subs x 1))
    x))

;; ---------------------------------------------------- what a query may call
;;
;; A query may call the functions listed here and nothing else. This is a
;; security boundary: query text reaches the server from MCP clients and from the
;; model in Ask, and on the JVM datascript would otherwise resolve any
;; fully-qualified symbol in a clause to the Clojure var of that name and call it
;; — [(clojure.core/slurp ".wiki-secret") ?s] reads a file, clojure.java.shell/sh
;; runs a program.
;;
;; It is enforced inside the engine, not by inspecting queries, so nothing about
;; a query's shape can matter: this namespace has the engine held to the lists as it
;; loads (co.fwoar.moldable.db/hold-queries!; on the JVM
;; co.fwoar.moldable.db.datascript-limits, where how it is done is said).
;;
;; Left out on purpose: `range` (unbounded), `rand`/`rand-int`/`sample` (results
;; that do not repeat), the printing functions, `meta`, `type`, `complement`.
;; To allow another of datascript's functions everywhere, add its name here.
;;
;; *granted* is how a query is given more than the list, and it is how a
;; capability reaches a query: the caller binds it, for one call, to functions
;; of its own — {'wiki/page-text (fn [ref] ...)} — which the query may then call
;; by those names. Such a function can close over the request's token and check
;; it per argument, so a query can do exactly what its caller was allowed to hand
;; it and no more. Nothing is granted by default. The callers that run query
;; text (the graph-query CLI, MCP graph_query, Ask's graph_query) grant
;; `wiki/search` (wiki.search/grant), bounded by the caller's read authority.
;;
;; This applies to the whole JVM process, the wiki's own queries included. The
;; ClojureScript build is untouched: there resolve-sym is already nil, and a
;; query runs in the reader's own browser over data they already hold.
;;
;; It fails closed. If a datascript upgrade renames one of the vars, drops a
;; listed function, or a build links the calls directly so the advice has no
;; effect, the probes made there throw and this namespace — and with it every command
;; that can run a query — refuses to load.

(def query-fns
  "The functions a query clause may call."
  '#{= == not= != < > <= >= compare identical?
     + - * / quot rem mod inc dec max min
     zero? pos? neg? even? odd? true? false? nil? some? not and or
     empty? not-empty contains? count get identity
     str subs name namespace keyword
     re-find re-matches re-seq re-pattern
     clojure.string/blank? clojure.string/includes?
     clojure.string/starts-with? clojure.string/ends-with?
     vector list set hash-map array-map tuple untuple
     get-else get-some missing? ground -differ?})

(def query-aggregates
  "The aggregates a :find may use."
  '#{count count-distinct distinct sum min max avg median variance stddev})

(def ^:dynamic *granted*
  "Functions a query may call in addition to query-fns, for the duration of one
  call: {symbol fn}. Bound by a caller that wants to hand a query some ability of
  its own (see above); empty otherwise. JVM only."
  {})

(d/hold-queries! query-fns query-aggregates (fn [sym] (get *granted* sym)))

;; ----------------------------------------------------------------------- types
;;
;; The kinds of thing the graph knows are themselves in the graph: a type is an
;; entity (:type/name, its supertypes in :type/isa, a doc, and for a *computed*
;; type a query, :type/when, that finds its members). From them and each object's
;; own primary type the application derives :entity/isa — every type an object
;; has, supertypes included — so a query asks for a kind of thing with one clause,
;; [?p :entity/isa "agent"].
;;
;; In memory the lattice is a Clojure hierarchy (make-hierarchy / derive), which
;; is what `isa?`, `ancestors` and multimethods dispatch on; a presentation's type
;; is matched against a translator's or a view's with it.

(defn- object-type-pairs
  "The types the application's objects declare (the host's `:object-types`), as
  [name supertype] pairs, laid over the graph's own when a lattice is made: facts
  given at the time of reading, never stored. A name the graph's vocabulary has is
  left as it says."
  [db]
  (let [have (set (map first (d/q '[:find ?n :where [?t :type/name ?n]] db)))]
    (vec (for [{tn :name isa :isa} ((:object-types @host (fn [_] [])) db)
               :when (and (string? tn) (not (have tn)))
               p isa]
           [tn p]))))

(defn- lattice-of
  ([db] (lattice-of db (object-type-pairs db)))
  ([db extra]
  (let [names   (distinct (concat (map first (d/q '[:find ?n :where [?t :type/name ?n]] db)) (map first extra)))
        pairs   (sort (distinct (concat (d/q '[:find ?n ?p :where [?t :type/name ?n] [?t :type/isa ?p]] db) extra)))
        [h kept] (reduce (fn [[h kept] [n p]]
                           (if-let [h' (try (derive h (keyword n) (keyword p))
                                            (catch #?(:clj Throwable :cljs :default) _ nil))]
                             [h' (conj kept [n p])]
                             [h kept]))
                         [(make-hierarchy) []]
                         pairs)
        parents (reduce (fn [m [n p]] (update m n (fnil conj []) p))
                        (zipmap names (repeat []))
                        kept)
        depth   (fn depth [n]
                  (let [ps (get parents n)]
                    (if (seq ps) (inc (apply max (map depth ps))) 0)))]
    {:parents parents
     :h       h
     :depth   (into {} (for [n (keys parents)] [n (depth n)]))
     :when    (into {} (d/q '[:find ?n ?q :where [?t :type/name ?n] [?t :type/when ?q]] db))
     ;; (each type's supertypes, as `supertypes` is asked them)
     :supertypes (atom {})})))

(def ^:private lattices
  "The lattices of the graphs drawn from lately, [[db lattice] ...], the latest first:
  a drawing asks for the lattice of every object it presents, and a graph is a value."
  (atom []))

(defn type-lattice
  "The type hierarchy in `db` -> {:parents {name [supertype ...]}, :h (a Clojure
  hierarchy over the names as keywords), :depth {name its longest way up to a
  root}, :when {name query-text}}. A link that would make a cycle is left out
  (the health check reports it). Made once for each graph (the same db, not an
  equal one: comparing two graphs would cost more than making it)."
  [db]
  (or (some (fn [[d l]] (when (identical? d db) l)) @lattices)
      (let [l (lattice-of db)]
        (swap! lattices #(into [[db l]] (take 3) %))
        l)))

(defn supertypes
  "Every supertype of a type, by name (not the type itself). (Kept with the
  lattice for each type asked about: a drawing asks it of every object it
  presents.)"
  [lattice type]
  (let [kept (:supertypes lattice)]
    (or (when kept (get @kept type))
        (let [made (set (map name (ancestors (:h lattice) (keyword type))))]
          (when kept (swap! kept assoc type made))
          made))))

(defn types-of
  "Every type an entity has, most specific first: by depth in the lattice, its
  primary type before another at the same depth, then by name. (From
  :entity/isa, which the snapshot derives; an entity it did not reach has its
  primary type and that type's supertypes.)"
  [db lattice eid]
  (let [primary (primary-type db eid)
        isa     (or (seq (:entity/isa (d/entity db eid)))
                    (cons primary (supertypes lattice primary)))]
    (vec (sort-by (fn [t] [(- (get (:depth lattice) t 0)) (if (= t primary) 0 1) t])
                  (distinct isa)))))

(defn extra-types
  "The types an entity has beyond its primary type and that type's supertypes:
  the computed ones (and theirs), most specific first (as `types-of` orders
  them). `primary` is its primary type, where the caller has already found it."
  ([db lattice eid] (extra-types db lattice eid (primary-type db eid)))
  ([db lattice eid primary]
   ;; (an entity the snapshot derived nothing for has only its primary type's own;
   ;; `eid` may be the entity itself, as `entity` reads it)
   (let [isa (:entity/isa (entity db eid))]
     (if (empty? isa)
       []
       (let [plain (set (cons primary (supertypes lattice primary)))
             extra (remove plain (distinct (seq isa)))]
         (if (empty? extra)
           []
           (vec (sort-by (fn [t] [(- (get (:depth lattice) t 0)) (if (= t primary) 0 1) t]) extra))))))))

;; --------------------------------------------------------------------- queries

(defn ref-attrs
  "The db's ref-typed attributes."
  [db]
  (set (for [[a spec] (:schema db)
             :when (= :db.type/ref (:db/valueType spec))]
         a)))

(defn read-query
  "Query text -> Datalog data. Plain EDN: keywords are attributes."
  [src]
  (edn/read-string src))

;; Rule sets. An application registers Datalog rules under a name, and a source
;; asks for them among its inputs as `[:rules name]` (co.fwoar.moldable.ui), for a
;; query whose :in takes %: so a view asks the same rules as the code that wrote
;; them, never a copy of them. The framework registers none of its own.

(defonce ^:private rule-sets (atom {}))

(defn rules!
  "Register Datalog rules (data, or their EDN text) as the rule set `name` (a
  keyword), replacing one of that name."
  [name rules]
  (swap! rule-sets assoc name (if (string? rules) (edn/read-string rules) rules))
  name)

(defn rule-set "The rule set registered as `name`, or nil." [name] (get @rule-sets name))

(def ^:private keyword-text #"^:[A-Za-z_*+!?<>=-][\w*+!?<>=.-]*/[\w*+!?<>=./-]+$")

(defn normalize-input
  "Query inputs arrive as text (CLI --in, URL parameters, JSON): a \"[[(rule ...\"
  string is rules (%), a \":ns/name\" string is an attribute, collections are
  normalized element-wise; anything else is passed through."
  [x]
  (cond
    (and (string? x) (re-find #"^\s*\[\s*\[" x)) (edn/read-string x)
    (and (string? x) (re-find keyword-text x))   (keyword (subs x 1))
    ;; a list stays a list: in rules it is a call, and Datahike refuses a vector there
    (seq? x)                                     (apply list (map normalize-input x))
    (sequential? x)                              (mapv normalize-input x)
    :else                                        x))

(declare clauses entity-vars)

(defn bind-inputs
  "A query's inputs, ready to run: each normalized (`normalize-input`), and one
  given as text for a variable the query uses as an entity made the entity it
  names — \"2153\" the entity id 2153, \"example-author\" or \"wine:4177139\" the
  node of that ref. (Typed into the explorer, passed with --in or in a URL, an
  input is always text; datascript wants a number or a lookup ref there.) Text
  that names nothing is passed as it is."
  [db q inputs]
  (let [in     (if (map? q) (:in q) (:in (clauses q)))
        vars   (remove #(and (symbol? %) (or (str/starts-with? (name %) "$") (= '% %))) in)
        where  (if (map? q) (:where q) (:where (clauses q)))
        entity (:vars (entity-vars where (ref-attrs db)))]
    (map (fn [v x]
           (let [x (normalize-input x)]
             (if (and (string? x) (symbol? v) (contains? entity v))
               (cond
                 (re-matches #"\d+" x) (or (parse-long x) x)
                 :else (or (entid db x) x))
               x)))
         (concat vars (repeat nil))
         inputs)))

(defn run-query [db src & inputs]
  (let [q (read-query src)]
    (apply d/q q db (bind-inputs db q inputs))))

(defn clauses
  "Split a query vector into {:find [...] :in [...] :where [...] ...} by clause keyword."
  [q]
  (loop [xs (seq q), cur nil, out {}]
    (if-not xs
      out
      (let [x (first xs)]
        (cond
          (keyword? x) (recur (next xs) x (assoc out x []))
          cur          (recur (next xs) cur (update out cur conj x))
          :else        (recur (next xs) cur out))))))

(defn- variable? [x]
  (and (symbol? x) (str/starts-with? (name x) "?")))

(defn- source? [x]
  (and (symbol? x) (str/starts-with? (name x) "$")))

(defn entity-vars
  "Which ?vars in the :where clauses are bound to entity ids? The subject of any
  data pattern, the value of a ref (or reverse _ref) attribute, and the tx slot.
  Lets a caller render those columns as links instead of guessing whether 1225 is a
  year or an eid. -> {:vars #{?e ...} :maybe {?v ?attr}}, where :maybe holds values
  of a *variable* attribute ([?e ?attr ?v]) — entity ids iff ?attr turns out to be
  a ref, which only the result rows can tell (see `resolve-maybe`)."
  [where ref-attr?]
  (let [vars  (volatile! #{})
        maybe (volatile! {})
        walk  (fn walk [cl]
                (when (sequential? cl)
                  (if (and (vector? cl) (>= (count cl) 2) (not (sequential? (first cl))))
                    ;; data pattern [?e attr ?v ?tx], optionally prefixed by $src
                    (let [[e a v tx] (if (source? (first cl)) (subvec cl 1) cl)
                          attr (kw a)
                          attr (when (keyword? attr) attr)]
                      (when (variable? e) (vswap! vars conj e))
                      (cond
                        (and attr (variable? v))
                        (when (or (ref-attr? attr)
                                  (str/starts-with? (name attr) "_"))
                          (vswap! vars conj v))

                        (and (variable? a) (variable? v))
                        (vswap! maybe assoc v a))
                      (when (variable? tx) (vswap! vars conj tx)))
                    ;; (not ...), (or ...), (and ...), [(pred ...) ?out]
                    (run! walk cl))))]
    (run! walk where)
    {:vars @vars :maybe @maybe}))

(defn- said-of
  "What the :where clauses say a variable is, as a word: the subject of
  [?v :ns/attr _] is a \"ns\", the value of [_ :ns/attr ?v] an \"attr\" — the
  first pattern that says, in the order the query is written (nested clauses
  too). Nil where none does."
  [where v]
  (let [found (volatile! nil)
        walk  (fn walk [cl]
                (when-not @found
                  (if (and (vector? cl) (not (seq? (first cl))) (not (vector? (first cl))))
                    (let [[e a x] (if (source? (first cl)) (rest cl) cl)]
                      (when (keyword? a)
                        (cond (and (= e v) (namespace a)) (vreset! found (namespace a))
                              (= x v)                     (vreset! found (name a)))))
                    (when (sequential? cl) (run! walk cl)))))]
    (run! walk where)
    @found))

(defn- field-form?
  "Is a :find element `(field ?v \"key\")`: one key of the JSON object ?v holds?"
  [f]
  (and (seq? f) (= 'field (first f)) (= 3 (count f)) (variable? (second f)) (string? (nth f 2))))

(defn- entries-form?
  "Is a :find element `(entries ?v \"key\"…)`: each key of the JSON object ?v holds
  as a row of its own, two columns — the key and what it holds — less the keys named?"
  [f]
  (and (seq? f) (= 'entries (first f)) (>= (count f) 2) (variable? (second f)) (every? string? (drop 2 f))))

(defn- json-form? [f] (or (field-form? f) (entries-form? f)))

(defn field-of
  "What `(field ?v k)` reads of a value: the key `k` of the JSON object the text `v`
  is — text, a number or a boolean as itself, an object or a list as its JSON text —
  and nil where `v` is not a JSON object or has no such key. The same on both sides."
  [v k]
  (let [o (when (string? v)
            (try (platform/read-json v) (catch #?(:clj Exception :cljs :default) _ nil)))
        x (when (map? o) (get o k))]
    (if (coll? x) (json/write x) x)))

(defn- without-fields
  "The query as datascript runs it: each `(field ?v k)` of its :find read as ?v (the
  key is read of each row afterwards, `execute`)."
  [q]
  (let [plain (fn [f] (if (json-form? f) (second f) f))
        fix   (fn [find] (mapv (fn [f] (if (vector? f) (mapv plain f) (plain f))) find))]
    (if (vector? q)
      (let [c (clauses q)]
        (into [] (mapcat (fn [[k v]] (cons k (if (= k :find) (fix v) v))))
              (for [k (distinct (filter keyword? q))] [k (get c k)])))
      q)))

(defn- with-fields-as-vector
  "A query written as a map that reads a field, in its vector form, which
  `find-columns` reads (it says nothing of a map). Any other query as it is."
  [q]
  (if (and (map? q) (some json-form? (tree-seq vector? seq (vec (:find q)))))
    (into [] (mapcat (fn [[k v]] (cons k v))) q)
    q))

(defn find-columns
  "The find spec's shape (:rel | :scalar | :coll | :tuple), its column names, and
  which columns are entity ids. nil when the query is not a vector."
  [q ref-attr?]
  (when (vector? q)
    (let [c (clauses q)
          {:keys [vars maybe]} (entity-vars (:where c) ref-attr?)
          find (:find c [])
          [shape find]
          (cond
            (and (= 2 (count find)) (= '. (second find)))
            [:scalar [(first find)]]

            (and (= 1 (count find)) (vector? (first find)) (some #{'...} (first find)))
            [:coll [(ffirst find)]]

            (and (= 1 (count find)) (vector? (first find)))
            [:tuple (first find)]

            :else [:rel find])
          ks (when (:keys c) (mapv str (:keys c)))]
      {:shape   shape
       :keys    ks
       :columns (vec (mapcat
                      (fn [i f]
                        (if (entries-form? f)
                          ;; (entries ?v "except"…): two columns, a row for each key
                          [{:name "key" :said "key" :entries :key :except (vec (drop 2 f))}
                           {:name "value" :said "value" :entries :value}]
                          [{:name       (if ks (get ks i) (pr-str f))
                         ;; (field ?v "key"): one key of the JSON object ?v holds
                         :field      (when (field-form? f) (nth f 2))
                         ;; what the query says the variable is (see `said-of`)
                         :said       (if (field-form? f) (nth f 2) (when (variable? f) (said-of (:where c) f)))
                         :entity     (boolean (and (variable? f) (contains? vars f)))
                         :maybe      (boolean (and (variable? f) (contains? maybe f)))
                         :maybe-attr (when (variable? f) (some-> (get maybe f) str))
                         :pull       (boolean (and (seq? f) (= 'pull (first f))))}]))
                      (range) find))})))

(declare compare-values)

(defn- expand-entries
  "Rows as the query gives them, one value at each :find element, as rows of the
  columns `find-columns` makes: an `(entries ?v …)` element's value read as a row for
  each key of the JSON object it is (in key order: the key, then what it holds — a
  list or an object as its JSON text), less the keys it names; a row whose value is no
  such object, or has no other key, gives none."
  [rows columns]
  (if-not (some :entries columns)
    rows
    (let [;; each :find position: nil, or the keys left out
          per (loop [cs columns out []]
                (if-let [c (first cs)]
                  (if (= :key (:entries c))
                    (recur (nnext cs) (conj out (set (:except c))))
                    (recur (next cs) (conj out nil)))
                  out))]
      (vec (for [r rows
                 expanded (reduce (fn [acc [i except]]
                                    (let [v (nth r i nil)]
                                      (if (nil? except)
                                        (mapv #(conj % v) acc)
                                        (let [o (when (string? v)
                                                  (try (platform/read-json v) (catch #?(:clj Exception :cljs :default) _ nil)))
                                              kvs (when (map? o)
                                                    (sort-by first compare-values
                                                             (for [[k x] o :when (not (contains? except (str k)))]
                                                               [(str k) (if (coll? x) (json/write x) x)])))]
                                          (vec (for [row acc [k x] kvs] (conj row k x)))))))
                                  [[]] (map-indexed vector per))]
             expanded)))))

(defn- value-rank [v]
  (cond (nil? v) 0 (boolean? v) 1 (number? v) 2 (string? v) 3 (keyword? v) 4 :else 5))

(defn compare-values
  "A total order on the values a query returns that is the same on the JVM and
  in JavaScript: nil, booleans, numbers (by value), strings (by code unit),
  keywords, then anything else by its printed form."
  [a b]
  (let [ra (value-rank a) rb (value-rank b)]
    (if (not= ra rb)
      (compare ra rb)
      (case (int ra)
        0 0
        1 (compare a b)
        2 (compare (double a) (double b))
        3 (compare a b)
        4 (compare (str a) (str b))
        (compare (pr-str a) (pr-str b))))))

(defn compare-rows
  "`compare-values` over two rows, column by column; a shorter row first."
  [a b]
  (loop [i 0]
    (cond
      (and (>= i (count a)) (>= i (count b))) 0
      (>= i (count a)) -1
      (>= i (count b)) 1
      :else (let [c (compare-values (nth a i) (nth b i))]
              (if (zero? c) (recur (inc i)) c)))))

(defn print-form
  "`pr-str`, with the elements of a set and the entries of a large map in
  `compare-values` order: their printed order otherwise belongs to the
  platform's hashing, so the same query would print differently on the JVM and
  in JavaScript."
  [x]
  (pr-str (walk/postwalk
           (fn [f]
             (cond
               (set? f) (apply sorted-set-by compare-values f)
               (and (map? f) (> (count f) 8)) (into (sorted-map-by compare-values) f)
               :else f))
           x)))

(defn to-rows
  "Normalize any d/q result into rows (vectors), per find-columns' shape.

  A relation or a collection is a set: the order its rows come out in belongs
  to the platform's hashing, and differs between the JVM and JavaScript. They
  are put in `compare-rows` order here, so that everything drawn from a
  query — a table whose sort ties, a list — is the same wherever it is drawn
  (the server, the browser, the share mirror)."
  [result info]
  (case (:shape info)
    :scalar (if (nil? result) [] [[result]])
    :coll   (vec (sort compare-rows (mapv vector result)))
    :tuple  (if result [(vec result)] [])
    :rel    (vec (sort compare-rows
                       (if-let [ks (:keys info)]
                         (mapv (fn [m] (mapv #(get m (keyword %)) ks)) result)
                         (mapv vec result))))
    (if (coll? result)
      (let [rows (mapv #(if (sequential? %) (vec %) [%]) result)]
        (if (sequential? result) rows (vec (sort compare-rows rows))))
      [[result]])))

(defn resolve-maybe
  "Settle the \"maybe entity\" columns against the data: an entity column iff every
  value is an integer naming one of the host's objects — and, when the attribute variable
  is itself a find column, every row's attribute is ref-typed (so :node/words 294
  never passes for eid 294)."
  [info rows node? ref-attr?]
  (when info
    (let [cols   (:columns info)
          col-of (fn [nm] (first (keep-indexed (fn [i c] (when (= nm (:name c)) i)) cols)))
          ref?   (fn [a] (and (keyword? a)
                              (or (ref-attr? a) (str/starts-with? (name a) "_"))))]
      (assoc info :columns
             (vec (map-indexed
                   (fn [i col]
                     (if (and (:maybe col) (not (:entity col)))
                       (let [ai (col-of (:maybe-attr col))]
                         (assoc col :entity
                                (boolean
                                 (and (seq rows)
                                      (every? (fn [r]
                                                (let [v (nth r i nil)]
                                                  (and (integer? v)
                                                       (or (nil? ai) (ref? (nth r ai nil)))
                                                       (node? v))))
                                              rows)))))
                       col))
                   cols))))))

(defn node?
  "Is `eid` one of the host's objects (an entity it gives a ref)?"
  [db eid]
  ((:object? @host) db eid))

(defn execute
  "Run + shape: {:res raw-result, :info find-columns, :rows [[...]]} with entity
  columns resolved. A :find element `(field ?v \"key\")` is a column of one key of
  the JSON object ?v holds (`field-of`): a value an application keeps as JSON text
  (a world's fill, an item) read as columns, the same on every side."
  ([db src] (execute db src []))
  ([db src inputs]
   (let [q     (with-fields-as-vector (read-query src))
         res   (apply d/q (without-fields q) db (bind-inputs db q inputs))
         refs  (ref-attrs db)
         info  (find-columns q refs)
         keys  (mapv :field (:columns info))
         rows  (cond->> (expand-entries (to-rows res info) (:columns info))
                 (some some? keys) (mapv (fn [r] (vec (map-indexed (fn [i v] (if-let [k (nth keys i nil)] (field-of v k) v)) r)))))]
     {:res res :rows rows :info (resolve-maybe info rows #(node? db %) refs)})))

(defn query-inputs
  "The :in clause of a query as strings ([\"$\" \"?page\"]); [] if none or unreadable."
  [src]
  (try
    (let [q (read-query src)]
      (if (vector? q) (mapv str (:in (clauses q))) []))
    (catch #?(:clj Throwable :cljs :default) _ [])))

;; --------------------------------------------------------------------- the store
;;
;; The graph is built from layers of transactions kept as JSON-shaped data (so a
;; file, a browser and a server read them alike): attributes are strings like
;; ":node/ref", a lookup ref is [":node/ref", "some-page"], converted to keywords
;; at this boundary. The schema describes itself — one entity per attribute
;; (:attr/ident, :attr/kind, :attr/layer …) — so a query asks which attributes are
;; references instead of carrying a list.

(defn vocabulary
  "graph/schema.json (string keys) -> {:ds datascript-schema, :layer {attr layer},
  :refs #{ref-typed attrs}}. Only the :db/* keys of each spec reach datascript; the
  :graph/* ones (layer, doc, label, inverse) are the wiki's own annotations."
  [schema-json]
  {:ds    (into {}
                (for [[a spec] schema-json]
                  [(kw a) (into {}
                                (for [[k v] spec
                                      :when (str/starts-with? k ":db/")]
                                  [(kw k) (kw v)]))]))
   :layer (into {} (for [[a spec] schema-json] [(kw a) (get spec ":graph/layer")]))
   :refs  (set (for [[a spec] schema-json
                     :when (= ":db.type/ref" (get spec ":db/valueType"))]
                 (kw a)))})

(defn- lookup-json? [v]
  (and (vector? v) (= 2 (count v))
       (string? (first v)) (str/starts-with? (first v) ":")))

(defn- ->lookup [v]
  (if (lookup-json? v) [(kw (first v)) (second v)] v))

(defn- ->value
  "A ref attribute's value is a lookup ref or a list of them; other values pass through."
  [refs a v]
  (cond
    (not (contains? refs a)) v
    (lookup-json? v)         (->lookup v)
    (sequential? v)          (mapv ->lookup v)
    :else                    v))

(defn tx->edn
  "One JSON transaction (entity maps and [op e a v] vectors, string attributes) ->
  datascript tx-data."
  [refs tx]
  (mapv (fn [item]
          (if (map? item)
            (into {}
                  (for [[a v] item
                        :let [a (kw a)]]
                    [a (if (= a :db/id) (->lookup v) (->value refs a v))]))
            (let [[op e a v] item
                  a (kw a)]
              (cond-> [(kw op) (->lookup e) a]
                (> (count item) 3) (conj (->value refs a v))))))
        tx))

(defn- object-lookup?
  "Is this a lookup ref by the attribute the application names its objects with?"
  [v]
  (and (vector? v) (= 2 (count v)) (some? (:ident @host)) (= (:ident @host) (first v))))

(defn prepare-tx
  "Validate one *authored* transaction (one a person or a model wrote, as
  against what a program extracts) against the vocabulary and the current db:
  an attribute the schema does not have, or one of a `protected` layer, is
  dropped; a ref to an object that does not exist is minted (`mint`: (fn [ref])
  -> its entity map); the tx-metadata entity is stamped with :tx/source,
  :tx/file and :tx/committed.
  -> {:tx tx-data, :mint-tx tx-data, :minted [refs], :warnings [strings]}.
  `opts`: {:mint :source (default \"authored\") :protected (layers it may not
  assert; default #{\"derived\"}) :names {:schema :layer} (how messages name the
  schema's file and this layer)}."
  [db {:keys [layer refs]} {:keys [mint source protected names]} tx-json file committed]
  (let [ident    (:ident @host)
        source   (or source "authored")
        protected (or protected #{"derived"})
        schema-name (or (:schema names) "the schema")
        layer-name  (or (:layer names) "an authored layer")
        mint     (or mint (fn [ref] {ident ref}))
        warnings (volatile! [])
        minted   (volatile! [])
        warn     (fn [& xs] (vswap! warnings conj (apply str file ": " xs)))
        exists?  (fn [ref] (some? (entid db ref)))
        want     (fn [ref]
                   (when (and (string? ref)
                              (not (exists? ref))
                              (not (some #{ref} @minted)))
                     (vswap! minted conj ref)))
        want-val (fn [v]
                   (cond
                     (object-lookup? v) (want (second v))
                     (sequential? v)  (run! #(when (object-lookup? %) (want (second %))) v)))
        ok-attr? (fn [a]
                   (cond
                     (= a :db/id) true
                     (not (contains? layer a))
                     (do (warn "unknown attribute " a
                               " (add it to " schema-name ") — dropped")
                         false)
                     (and (protected (layer a)) (not= a ident))
                     (do (warn a " is " (layer a) "-derived; " layer-name " must not assert it — dropped")
                         false)
                     :else true))
        stamp    (cond-> {:tx/source source :tx/file file}
                   committed (assoc :tx/committed committed))
        meta?    (fn [item] (and (map? item) (= "datomic.tx" (:db/id item))))
        out      (reduce
                  (fn [out item]
                    (cond
                      (meta? item)
                      (do (want-val (:tx/basis item))
                          (conj out (merge item stamp)))

                      (map? item)
                      (let [ent (into {} (filter (fn [[a _]] (ok-attr? a))) item)]
                        (run! want-val (vals ent))
                        (want (get ent ident))
                        (conj out ent))

                      :else
                      (let [[op e a v] item]
                        (if (ok-attr? a)
                          (do (when (object-lookup? e) (want (second e)))
                              (when (not= op :db/retract) (want-val v))
                              (conj out item))
                          out))))
                  []
                  (tx->edn refs tx-json))
        out      (if (some meta? out)
                   out
                   (conj out (assoc stamp :db/id "datomic.tx")))
        minted   @minted
        ;; an object the transaction itself describes (an entity map saying more of it than
        ;; its name) is no dangling reference: only what it names and nothing describes is said
        described (set (keep (fn [item] (when (and (map? item) (not (meta? item)) (> (count (dissoc item :db/id)) 1))
                                          (get item ident)))
                             out))
        dangling (remove described minted)]
    (when (seq dangling)
      (warn "minted " (count dangling) " node(s) with no page: "
            (str/join ", " (take 8 dangling))
            (when (> (count dangling) 8) ", …")))
    {:tx       out
     :mint-tx  (mapv mint minted)
     :minted   minted
     :warnings @warnings}))

(declare derived-types)

;; Building the graph is three steps, each on a connection, so that a store that lasts can
;; take one without the others: the schema and the base (`load-base!`), an authored file
;; (`apply-tx!`), what follows from them (`derive!`). `build-db` is all three, from nothing.

(defn- type-attr-of [vocab]
  (cond
    (contains? (:ds vocab) :entity/type) :entity/type
    (contains? (:ds vocab) :object/type) :object/type))

(defn- stamp? [vocab]
  (let [ident (:ident @host)]
    (and ident (contains? (:ds vocab) ident) (contains? (:ds vocab) :attr/ident))))

(defn moves
  "The moves an attribute's spec declares (`:graph/moves`: [{\"from\" \"to\" \"label\"
  \"asks\" \"doc\"} ...], \"from\" one value or a list of them) -> [{:from :to :label
  :asks :doc :order} ...], one for each value it goes from, in the order written. A
  move is one step the attribute may take: an object that holds `from` may be changed
  to `to` — and only so, where an attribute declares any (co.fwoar.moldable.change) —
  and where it `asks` (an attribute's name, \":ticket/outcome\"), a value of that
  attribute is given with it."
  [spec]
  (vec (map-indexed
        (fn [i m] (assoc m :order i))
        (for [m (let [ms (get spec ":graph/moves")] (when (sequential? ms) ms))
              :when (and (map? m) (contains? m "to"))
              :let [from (get m "from")]
              f (if (sequential? from) from [from])
              :when (some? f)]
          (cond-> {:from f :to (get m "to")}
            (string? (get m "label")) (assoc :label (get m "label"))
            (seq (str (get m "asks"))) (assoc :asks (str (get m "asks")))
            (string? (get m "doc"))   (assoc :doc (get m "doc")))))))

(defn- moves-of
  "Every attribute's moves (`moves`), as entities: what the schema says of each,
  the attribute and the one asked for as keywords (as :attr/ident names them), and
  — where objects are named (`ident`) — its name, move:<attribute>/<from>/<to>, and
  type (`type-attr`)."
  [schema ident type-attr]
  (for [[a spec] (sort-by key schema)
        :let [aname (if (str/starts-with? (str a) ":") (subs (str a) 1) (str a))]
        {:keys [from to label asks doc order]} (moves spec)]
    (cond-> {:move/attribute (kw a) :move/from from :move/to to :move/order order}
      label (assoc :move/label label)
      asks  (assoc :move/asks (kw asks))
      doc   (assoc :move/doc doc)
      ident (assoc ident (str "move:" aname "/" from "/" to))
      (and ident type-attr) (assoc type-attr "move-def"))))

(defn load-base!
  "The schema's own entities, then the *base* transactions, as they are."
  [conn vocab {:keys [schema base]}]
  (let [ident     (:ident @host)
        stamp?    (stamp? vocab)
        type-attr (type-attr-of vocab)]
    ;; the vocabulary describes itself: one entity per attribute of the schema, so a
    ;; query can ask which attributes are references, or belong to a layer, instead
    ;; of carrying a list of them that goes stale
    (when (contains? (:ds vocab) :attr/ident)
      (d/transact! conn
                   (conj (into (vec (for [[a spec] (sort-by key schema)
                                    :let [aname (if (str/starts-with? (str a) ":") (subs (str a) 1) (str a))]]
                                (cond-> {:attr/ident (kw a)
                                         :attr/kind  (if (= ":db.type/ref" (get spec ":db/valueType")) "ref" "value")}
                                  stamp? (assoc ident (str "attr:" aname))
                                  (and stamp? type-attr) (assoc type-attr "attribute-def")
                                  (get spec ":graph/layer") (assoc :attr/layer (get spec ":graph/layer"))
                                  (true? (get spec ":graph/sensitive")) (assoc :attr/sensitive true)
                                  ;; one a view may change (co.fwoar.moldable.change)
                                  (and (true? (get spec ":graph/writable")) (contains? (:ds vocab) :attr/writable))
                                  (assoc :attr/writable true)
                                  ;; a reference what it points at does not list: the
                                  ;; holder's views show it, the target's leave it out
                                  (and (true? (get spec ":graph/quiet")) (contains? (:ds vocab) :attr/quiet))
                                  (assoc :attr/quiet true)
                                  ;; the values it may hold, where the schema says: what a
                                  ;; menu that changes it offers
                                  (and (seq (get spec ":graph/values")) (contains? (:ds vocab) :attr/values))
                                  (assoc :attr/values (vec (get spec ":graph/values")))
                                  ;; what the application uses it for (an object's title, its text …)
                                  (and (get spec ":graph/role") (contains? (:ds vocab) :attr/role))
                                  (assoc :attr/role (get spec ":graph/role"))
                                  (get spec ":graph/doc")   (assoc :attr/doc (get spec ":graph/doc")))))
                               ;; and its moves, where it declares them: one entity each
                               (when (contains? (:ds vocab) :move/attribute)
                                 (moves-of schema (when stamp? ident) type-attr)))
                         {:db/id "datomic.tx" :tx/source "schema" :tx/label "attributes"})))
    (doseq [tx base]
      (d/transact! conn (tx->edn (:refs vocab) tx)))))

(defn- net-count
  "How many facts a transaction changed, net: a fact's datoms in a transaction
  alternate, so it changed only where it was added once more, or retracted once more,
  than the other — added, retracted and added again is an addition; added then
  retracted, or retracted then added again, is no change. (DataScript reports every
  step of an entity stated several times in one transaction, Datahike only the net:
  counted so, the engines agree.)"
  [tx-data]
  (count (remove (fn [ds] (= (count (filter :added ds)) (count (remove :added ds))))
                 (vals (group-by (juxt :e :a :v) tx-data)))))

(defn apply-tx!
  "Apply one *authored* file, {:file :data tx-json :committed iso-string}, validated by
  `prepare-tx` (whose `opts` these are). What cannot be applied is not, and said.
  -> {:warnings [strings], :report {:file :datoms :minted}}, or with no :report the
  :error (a string) for which nothing of it was applied."
  [conn vocab opts {:keys [file data committed]}]
  (if-not (sequential? data)
    {:warnings [(str file ": must be a JSON array of tx-data — skipped")]
     :error    "must be a JSON array of tx-data"}
    (let [prep (prepare-tx @conn vocab opts data file committed)]
      (try
        (when (seq (:mint-tx prep))
          (d/transact! conn (conj (:mint-tx prep)
                                  {:db/id     "datomic.tx"
                                   :tx/source (or (:source opts) "authored")
                                   :tx/label  "minted refs"
                                   :tx/file   file})))
        (let [rep (d/transact! conn (:tx prep))]
          {:warnings (:warnings prep)
           :report   {:file   file
                      :datoms (net-count (:tx-data rep))
                      :minted (count (:minted prep))}})
        (catch #?(:clj Throwable :cljs :default) e
          {:warnings (conj (:warnings prep)
                           (str file ": transaction failed (" (ex-message e) ") — skipped"))
           :error    (str "transaction failed (" (ex-message e) ")")})))))

(defn derive!
  "What follows from the layers: the identity of types and transactions as objects, and
  every object's types (`derived-types`). -> [warnings]."
  [conn vocab opts]
  (let [ident     (:ident @host)
        stamp?    (stamp? vocab)
        type-attr (type-attr-of vocab)]
    ;; give :type/* and :tx/* entities host presentation identity before deriving :entity/isa
    (when stamp?
      (let [type-stamps (for [[e tn] (d/q '[:find ?e ?n :in $ ?a :where [?e :type/name ?n] (not [?e ?a])]
                                          @conn ident)]
                          (cond-> {:db/id e ident (str "type:" tn)}
                            type-attr (assoc type-attr "type-def")))
            tx-stamps   (for [[tx] (d/q '[:find ?tx :in $ ?a :where (or [?tx :tx/source _] [?tx :tx/label _]) (not [?tx ?a])]
                                        @conn ident)]
                          (cond-> {:db/id tx ident (str "tx:" tx)}
                            type-attr (assoc type-attr "transaction")))
            stamps      (vec (concat type-stamps tx-stamps))]
        (when (seq stamps)
          (let [rep (d/transact! conn (conj stamps {:db/id "datomic.tx" :tx/source "derived" :tx/label "vocabulary"}))
                vtx (:tx (first (:tx-data rep)))]
            (when vtx
              (d/transact! conn [(cond-> {:db/id vtx ident (str "tx:" vtx)}
                                   type-attr (assoc type-attr "transaction"))]))))))
    ;; what follows from the two layers: every node's types (see `derived-types`)
    (let [{:keys [tx] derived-warnings :warnings} (derived-types @conn (get-in opts [:names :types]))]
      (when (seq tx)
        (let [rep (d/transact! conn (conj tx {:db/id "datomic.tx" :tx/source "derived" :tx/label "types"}))
              dtx (when stamp? (:tx (first (:tx-data rep))))]
          (when dtx
            (d/transact! conn [(cond-> {:db/id dtx ident (str "tx:" dtx) :entity/isa ["transaction" "entity"]}
                                 type-attr (assoc type-attr "transaction"))]))))
      derived-warnings)))

(defn build-db
  "Build the graph from its layers: the schema, then the *base* transactions (what
  a program extracted, taken as they are), then the *authored* files in order
  (each validated: `prepare-tx`), and last what follows from them (each object's
  types). All inputs are JSON-shaped data: `schema` is {\":attr\" {\":db/…\"
  \":graph/layer\" …}}, `base` a seq of transactions, `authored` a seq of {:file
  :data tx-json :committed iso-string}; `opts` is `prepare-tx`'s, with :names
  {:types} too.
  -> {:db, :warnings [strings], :llm-report [{:file :datoms :minted}]}."
  [{:keys [schema base authored opts]}]
  (let [vocab   (vocabulary schema)
        conn    (d/create-conn (:ds vocab))
        _       (load-base! conn vocab {:schema schema :base base})
        applied (mapv #(apply-tx! conn vocab opts %) authored)
        derived (derive! conn vocab opts)]
    {:db         @conn
     :warnings   (into (vec (mapcat :warnings applied)) derived)
     :llm-report (vec (keep :report applied))}))

(defn derived-types
  "What the graph adds once its layers are in: for every object (an entity
  with the application's :ident attribute), :entity/isa — its primary type, the computed types whose query finds it,
  and all their supertypes. -> {:tx tx-data :warnings [strings]}. A computed
  type's query is run on the db as it stands, so it sees :entity/type but not
  another computed type."
  ([db] (derived-types db nil))
  ([db types-name]
  (let [lattice  (type-lattice db)
        ident    (:ident @host)
        closure  (fn [t] (cons t (supertypes lattice t)))
        warnings (volatile! [])
        computed (reduce
                  (fn [m [type text]]
                    (try
                      (reduce (fn [m eid] (if (integer? eid) (update m eid (fnil conj []) type) m))
                              m
                              (map first (d/q (read-query text) db)))
                      (catch #?(:clj Throwable :cljs :default) e
                        (vswap! warnings conj (str (or types-name "the types") ": the :when of type " type
                                                   " cannot be run (" (ex-message e) ") — it has no members"))
                        m)))
                  {}
                  (sort (:when lattice)))]
    {:warnings @warnings
     :tx (vec (for [[eid] (when ident (d/q '[:find ?e :in $ ?a :where [?e ?a]] db ident))
                    :let [types (distinct (mapcat closure (cons (primary-type db eid) (get computed eid))))]]
                {:db/id eid :entity/isa (vec types)}))})))
