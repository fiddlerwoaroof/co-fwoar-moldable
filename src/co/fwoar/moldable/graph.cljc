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
             :primary-type (fn [db eid]) -> the one type an entity is given
             :href        (fn [ref]) -> an object's address
             :colors      (fn []) -> {:ns of a described object -> the colour of its node in a graph}
             :link-attr   the attribute by which one object links to another, drawn among a graph's nodes})

  Without a host an entity is its id: no refs, no titles, the type `entity`.

  Here also: what a query may call (a security boundary), reading and running
  queries, and shaping their results. Portable (.cljc) and pure."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [datascript.core :as d]
            #?(:clj [datascript.built-ins])
            #?(:clj [datascript.query])))

;; ---------------------------------------------------------------- the host

(defonce ^{:doc "What the application says of its objects (see the namespace docstring)."}
  host
  (atom {:entid        (fn [_db _ref] nil)
         :object?      (fn [_db _eid] false)
         :describe     (fn [_db eid] {:eid eid :title (str "#" eid) :exists true})
         :primary-type (fn [_db _eid] "entity")
         :href         (fn [ref] (str "/" ref))
         :colors       (fn [] {})
         :link-attr    nil}))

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
(defn primary-type "The one type an entity is given." [db eid] ((:primary-type @host) db eid))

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
;; a query's shape can matter. Datascript decides what a clause may call in three
;; vars, and each is advised (alter-var-root) from here:
;;
;;   datascript.built-ins/query-fns    its table of functions  -> cut to query-fns
;;   datascript.built-ins/aggregates   its table of aggregates -> cut to query-aggregates
;;   datascript.query/resolve-sym      the lookup of any other var -> only what the
;;                                     caller granted for this call (*granted*)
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
;; effect, the probes below throw and this namespace — and with it every command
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

#?(:clj
   (let [restrict (fn [v allowed]
                    (when-let [gone (seq (remove (set (keys @v)) allowed))]
                      (throw (ex-info (str "datascript no longer provides " (vec gone) " (see co.fwoar.moldable.graph)") {})))
                    (alter-var-root v select-keys allowed))
         calls?   (fn [q] (try (some? (d/q q (d/empty-db))) (catch Exception _ false)))]
     (restrict #'datascript.built-ins/query-fns query-fns)
     (restrict #'datascript.built-ins/aggregates query-aggregates)
     (alter-var-root #'datascript.query/resolve-sym (constantly (fn [sym] (get *granted* sym))))
     (when (or (calls? '[:find ?x . :in $ :where [(clojure.core/identity 1) ?x]]) ; any var
               (calls? '[:find ?x . :in $ :where [(rand-int 5) ?x]])              ; a built-in left out
               (not (calls? '[:find ?x . :in $ :where [(inc 1) ?x]])))            ; a listed one still works
       (throw (ex-info (str "the limits on what a query may call did not take effect; "
                            "refusing to load (see co.fwoar.moldable.graph)")
                       {})))))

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

(defn type-lattice
  "The type hierarchy in `db` -> {:parents {name [supertype ...]}, :h (a Clojure
  hierarchy over the names as keywords), :depth {name its longest way up to a
  root}, :when {name query-text}}. A link that would make a cycle is left out
  (the health check reports it)."
  [db]
  (let [names   (map first (d/q '[:find ?n :where [?t :type/name ?n]] db))
        pairs   (sort (d/q '[:find ?n ?p :where [?t :type/name ?n] [?t :type/isa ?p]] db))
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
     :when    (into {} (d/q '[:find ?n ?q :where [?t :type/name ?n] [?t :type/when ?q]] db))}))

(defn supertypes
  "Every supertype of a type, by name (not the type itself)."
  [lattice type]
  (set (map name (ancestors (:h lattice) (keyword type)))))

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
  the computed ones (and theirs), most specific first."
  [db lattice eid]
  (let [primary (primary-type db eid)
        plain   (set (cons primary (supertypes lattice primary)))]
    (vec (remove plain (types-of db lattice eid)))))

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

(def ^:private keyword-text #"^:[A-Za-z_*+!?<>=-][\w*+!?<>=.-]*/[\w*+!?<>=./-]+$")

(defn normalize-input
  "Query inputs arrive as text (CLI --in, URL parameters, JSON): a \"[[(rule ...\"
  string is rules (%), a \":ns/name\" string is an attribute, collections are
  normalized element-wise; anything else is passed through."
  [x]
  (cond
    (and (string? x) (re-find #"^\s*\[\s*\[" x)) (edn/read-string x)
    (and (string? x) (re-find keyword-text x))   (keyword (subs x 1))
    (sequential? x)                              (mapv normalize-input x)
    :else                                        x))

(declare clauses entity-vars)

(defn bind-inputs
  "A query's inputs, ready to run: each normalized (`normalize-input`), and one
  given as text for a variable the query uses as an entity made the entity it
  names — \"2153\" the entity id 2153, \"thomas-aquinas\" or \"wine:4177139\" the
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
                 (re-matches #"\d+" x) #?(:clj (Long/parseLong x) :cljs (js/parseInt x 10))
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
       :columns (vec (map-indexed
                      (fn [i f]
                        {:name       (if ks (get ks i) (pr-str f))
                         :entity     (boolean (and (variable? f) (contains? vars f)))
                         :maybe      (boolean (and (variable? f) (contains? maybe f)))
                         :maybe-attr (when (variable? f) (some-> (get maybe f) str))
                         :pull       (boolean (and (seq? f) (= 'pull (first f))))})
                      find))})))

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
  columns resolved."
  ([db src] (execute db src []))
  ([db src inputs]
   (let [q     (read-query src)
         res   (apply d/q q db (bind-inputs db q inputs))
         refs  (ref-attrs db)
         info  (find-columns q refs)
         rows  (to-rows res info)]
     {:res res :rows rows :info (resolve-maybe info rows #(node? db %) refs)})))

(defn query-inputs
  "The :in clause of a query as strings ([\"$\" \"?page\"]); [] if none or unreadable."
  [src]
  (try
    (let [q (read-query src)]
      (if (vector? q) (mapv str (:in (clauses q))) []))
    (catch #?(:clj Throwable :cljs :default) _ [])))
