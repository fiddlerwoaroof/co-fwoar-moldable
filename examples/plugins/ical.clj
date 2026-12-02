(ns plugins.ical
  "A reader for iCalendar files (.ics): each event is a row to import.

  Drop this file into a project's plugins/ directory, and give the project the
  library it reads calendars with — in the project's deps.edn:

      org.mnode.ical4j/ical4j {:mvn/version \"4.5.0\"}

  (written for ical4j 4: its lists of components, properties and parameters are
  asked for as that version gives them.)

  Then the Import screen takes an .ics file. A row is a VEVENT (a VTODO or
  VJOURNAL too); a column is a property's name (SUMMARY, X-CONCERT-VENUE), and a
  property's parameter is a column of its own (DTSTART.TZID). Dates and times
  are ISO text (2027-02-17T19:00:00). A property an event has several times
  (X-CONCERT-COMPOSER, three of them), or one that lists values (CATEGORIES),
  is one cell holding them all — which the Import screen proposes as several
  links to things of a type of their own.

  What is inside an event (an alarm) is not the event's and is left out."
  (:require [clojure.string :as str]
            [co.fwoar.moldable.import :as import])
  (:import (java.io StringReader)
           (net.fortuna.ical4j.data CalendarBuilder)
           (net.fortuna.ical4j.util CompatibilityHints)))

(defn- iso
  "An iCalendar date or date-time as ISO text (20270217T190000 ->
  2027-02-17T19:00:00, a trailing Z kept; 20270217 -> 2027-02-17); anything else
  as it is."
  [v]
  (if-let [[_ y m d _ hh mm ss z] (re-matches #"(\d{4})(\d{2})(\d{2})(T(\d{2})(\d{2})(\d{2})(Z?))?" (str/trim (str v)))]
    (str y "-" m "-" d (when hh (str "T" hh ":" mm ":" ss z)))
    (str v)))

(def ^:private times #"DT[A-Z]*|CREATED|LAST-MODIFIED|DUE|COMPLETED|RECURRENCE-ID|EXDATE|RDATE")
(def ^:private lists #{"CATEGORIES" "RESOURCES"})

(defn- items "What a list of ical4j's holds, whichever kind of list it is." [xs]
  (cond (nil? xs) nil
        (instance? Iterable xs) (seq xs)
        :else (seq (.getAll xs))))

(defn read-calendar
  "iCalendar text -> {:columns [name ...] :rows [[[column text] ...] ...]}."
  [^String text]
  ;; calendars in the wild are not all strictly to the letter
  (CompatibilityHints/setHintEnabled CompatibilityHints/KEY_RELAXED_PARSING true)
  (CompatibilityHints/setHintEnabled CompatibilityHints/KEY_RELAXED_UNFOLDING true)
  (CompatibilityHints/setHintEnabled CompatibilityHints/KEY_RELAXED_VALIDATION true)
  (let [text   (if (re-find #"(?i)BEGIN:VCALENDAR" text)
                 text
                 ;; events by themselves: given the calendar they would be in
                 (str "BEGIN:VCALENDAR\r\nVERSION:2.0\r\nPRODID:-//moldable//import//EN\r\n" (str/trim text) "\r\nEND:VCALENDAR\r\n"))
        cal    (.build (CalendarBuilder.) (StringReader. text))
        events (filter #(#{"VEVENT" "VTODO" "VJOURNAL"} (.getName %)) (items (.getComponents cal)))
        cols   (volatile! [])
        col!   (fn [c] (when-not (some #{c} @cols) (vswap! cols conj c)))
        rows   (vec (for [event events]
                      (reduce
                       (fn [cells p]
                         (let [pname (str/upper-case (.getName p))
                               value (str (.getValue p))
                               vals  (cond->> (if (lists pname) (map str/trim (str/split value #",")) [value])
                                       (re-matches times pname) (map iso))
                               cells (do (col! pname) (update cells pname (fnil into []) vals))]
                           (reduce (fn [cells param]
                                     (let [k (str/upper-case (.getName param))
                                           v (str (.getValue param))
                                           c (str pname "." k)]
                                       (if (or (str/blank? v) (= "VALUE" k))
                                         cells
                                         (do (col! c) (update cells c (fn [vs] (if (some #{v} vs) vs (conj (or vs []) v))))))))
                                   cells
                                   (items (.getParameterList p)))))
                       {}
                       (items (.getProperties event)))))]
    {:columns @cols
     :rows (vec (for [cells rows]
                  (vec (for [c @cols :let [vs (seq (remove str/blank? (get cells c)))] :when vs]
                         [c (str/join import/many-sep vs)]))))}))

(import/reader! "ics" {:doc "iCalendar (.ics): a row for each event, by ical4j" :read read-calendar})
