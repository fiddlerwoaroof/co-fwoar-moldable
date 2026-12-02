# Tutorial: a calendar of concerts

We start with an empty directory and a calendar file, and end with this: every
concert in the calendar, by composer and by venue, with a card for the one you
click.

![The finished screen](images/06-concerts.png)

Along the way you will meet everything the framework is made of: the graph,
importing, sources, components, commands and views. Nothing here needs you to
write a program.

**You need** Java 17 or later, the
[Clojure CLI](https://clojure.org/guides/install_clojure), and a calendar
file (`.ics`). Any calendar will do; the pictures are of a feed of about a
thousand classical concerts whose events carry a few extra properties
(`X-CONCERT-COMPOSER`, `X-CONCERT-VENUE` and so on). With a different
calendar, use its properties where this one says composer and venue.

The finished files are in [`examples/concerts/`](../examples/concerts/).

## 1. Make a project

```
mkdir concerts && cd concerts
clojure -Sdeps '{:deps {co.fwoar/moldable {:git/url "https://github.com/fiddlerwoaroof/co-fwoar-moldable" :git/sha "<the latest commit>"}}}' \
        -M -m co.fwoar.moldable.run . --no-auth
```

The server says where it is (<http://127.0.0.1:8799/>) and that it wrote a
`deps.edn`. Stop it (Ctrl-C) — from now on the project starts with

```
clojure -M:run --no-auth
```

> `--no-auth` lets anyone who can reach the page change it, which is fine on
> your own machine while you learn. The [README](../README.md#who-may-do-what)
> says how to sign in with a token instead.

Open the address. A project with no screen of its own opens in the designer:

![An empty project, in the designer](images/01-empty-designer.png)

Leave it for now: there is nothing to show yet. The **Guide** link, top right
of the bar, is a short version of this tutorial.

## 2. Teach it to read calendars

Out of the box, Import reads CSV and JSON. A calendar needs a plugin, and the
plugin needs a library.

1. Copy [`examples/plugins/ical.clj`](../examples/plugins/ical.clj) into a
   new `plugins/` directory in your project.
2. Open `deps.edn` and uncomment the line that names ical4j:

   ```clojure
   org.mnode.ical4j/ical4j {:mvn/version "4.5.0"}
   ```
3. Start the server again.

That is the whole of installing a plugin: a file in `plugins/`, and whatever
it needs in `deps.edn`.

## 3. Import the calendar

Go to **Import** and choose your `.ics` file. The file is kept as it is, under
`data/`, and you are shown how its events would become objects — one row of
the form for each property:

![The import form: one row per property of an event](images/02-import.png)

The form has already guessed a good deal: each row is named by its `UID` and
called by its `SUMMARY`; the dates are dates; `DTSTAMP` and `TRANSP`, which say
only how the file was made, are unticked; and a property an event has several
times — its composers — is ticked **several** and read as **a link**.

Correct the rest:

| Field | Change it to |
|---|---|
| each row is a | `concert` |
| `DTSTART` | attribute `:concert/start` |
| `DTEND` | attribute `:concert/end` |
| `URL`, `LOCATION` | `:concert/url`, `:concert/location` |
| `X-CONCERT-PROGRAM` | `:concert/program` |
| `X-CONCERT-ADMISSION` | `:concert/admission` |
| `X-CONCERT-VENUE` | `:concert/venue`, read as **a link**, to a `venue` |
| `X-CONCERT-CITY` | `:concert/city`, read as **a link**, to a `city` |
| `X-CONCERT-ENSEMBLE` | `:concert/ensemble`, **a link** to an `ensemble`, **several** |
| `X-CONCERT-COMPOSER` | `:concert/composer` (already a link to a `composer`, several) |
| `X-CONCERT-ERA` | `:concert/era` (already a link to an `era`, several) |
| everything else | untick **keep** |

**A link** is the important choice. Read as a string, "Zipper Hall" is some
text on each concert. Read as a link, it is *one venue* that thirty concerts
point at — a thing you can click, count and open.

Press **Import**. There was no schema to write first: the form is the schema.
What you settled on is saved as `graph/imports/concerts.json`
([the one used here](../examples/concerts/concerts-mapping.json)), and when
the calendar changes you only replace the file in `data/`.

## 4. Look at what you have

**Browse** shows the kinds of thing in the graph. Click `concert`, then one of
its attributes:

![Browse: the types, the attributes of one, what its objects hold](images/03-browse.png)

Each panel says in its heading what it is showing, with a ✕ to let go. Click
an object and it opens beside the list.

Now ask the graph a question. Go to **Query** and type:

```clojure
[:find ?p (count ?c) :where [?c :concert/composer ?p]]
```

"Find each composer `?p` and count the concerts `?c` that have them." You get
a table of composers with a number beside each. Keep that query: a query that
answers your question is most of a screen.

## 5. A first screen

Go to **Home**. The project still has no screen called `main`, so the designer
opens on one.

A screen has three parts, and the designer's right-hand tabs are those parts:

- **Sources** — the queries, each with a name;
- **Component** — the piece of the layout you have selected, and its settings;
- **State** — the slots that remember what was clicked.

(**EDN** shows the whole document as text; you can edit it there too. **Dig**
starts from one object and lets you walk to what is worth showing.)

Do this:

1. In **Sources**, add a source called `composers` with the query from
   step 4.
2. In the palette on the left, click **table**. A table appears on the canvas,
   drawing your source.
3. Select the table and, under **Component**, give it the title `Composers`.
4. Press **Save**.

You have a screen. Everything after this is more of the same three moves —
add a source, place a component, save — so from here the tutorial shows the
document and you may build it by clicking, or paste it into the **EDN** tab.

## 6. The whole screen

Here is [`ui/main.edn`](../examples/concerts/ui/main.edn) in full. Read it
top to bottom; it is shorter than it looks.

```clojure
{:ui/title "Concerts"
 :ui/state {:composer nil :venue nil :concert nil}

 :ui/sources
 {:concerts       {:query [:find (count ?c) . :where [?c :concert/start]]}
  :venue-count    {:query [:find (count ?v) . :where [?v :object/type "venue"]]}
  :composer-count {:query [:find (count ?p) . :where [?p :object/type "composer"]]}
  :composers   {:query [:find ?p (count ?c) :where [?c :concert/composer ?p]]}
  :venues      {:query [:find ?v (count ?c) :where [?c :concert/venue ?v]]}
  :by-composer {:query [:find ?c ?v ?when :in $ ?p
                        :where [?c :concert/composer ?p] [?c :concert/venue ?v] [?c :concert/start ?when]]
                :inputs [[:state :composer]]}
  :at-venue    {:query [:find ?c ?when :in $ ?v :where [?c :concert/venue ?v] [?c :concert/start ?when]]
                :inputs [[:state :venue]]}}

 :ui/commands
 {:show-composer {:doc "Show this composer's concerts" :args [[:composer :composer]] :do [[:set :composer :composer]]}
  :show-venue    {:doc "Show the concerts at this venue" :args [[:venue :venue]] :do [[:set :venue :venue]]}
  :show-concert  {:doc "Show this concert" :args [[:concert :concert]] :do [[:set :concert :concert]]}}

 :ui/translators
 [{:from :composer :gesture :select :command [:show-composer :object]}
  {:from :venue    :gesture :select :command [:show-venue :object]}
  {:from :concert  :gesture :select :command [:show-concert :object]}]

 :ui/layout
 [:stack
  [:row
   [:stat {:source :concerts :label "concerts"}]
   [:stat {:source :venue-count :label "venues"}]
   [:stat {:source :composer-count :label "composers"}]]
  [:stack {:fill true}
   [:row {:ratio [2 2 4] :grow 2}
    [:table {:source :composers :title "Composers" :columns ["composer" "concerts"]}]
    [:table {:source :venues :title "Venues" :columns ["venue" "concerts"]}]
    [:table {:source :by-composer :title "Concerts" :columns ["concert" "venue" "when"]}]]
   [:row {:ratio [1 1] :grow 2}
    [:table {:source :at-venue :title "At the venue" :columns ["concert" "when"]}]
    [:inspector {:slot :concert :title "The concert" :empty "click a concert to see it here"}]]]]}
```

Piece by piece:

**State.** Three slots, all empty to begin with: the composer, the venue and
the concert that were last clicked.

**Sources.** The first three count things (the `.` after `(count ?c)` means
"one value, not a table"). `composers` and `venues` are the tables on the
left. The last two are different: they take an **input**. `:in $ ?p` says the
query needs a `?p`, and `:inputs [[:state :composer]]` says it comes from the
`composer` slot. Until that slot holds something, the source waits, and its
table says *choose a composer*.

**Commands.** Each puts what it is given into a slot. `:args [[:composer
:composer]]` reads "one argument, called `composer`, which must be a
composer".

**Translators.** This is the part that makes the screen feel alive, and it is
three lines. *A click (`:select`) on a composer runs `show-composer` with the
thing clicked.* Notice what is not said: which table. Composers appear in the
Composers table, and they would appear anywhere else you later show one; the
click works on all of them, because it is declared for the type.

**Layout.** A `:stack` puts things under one another, a `:row` side by side
(`:ratio` gives the widths). The inner stack has `:fill true`: it takes
whatever height the window has left and shares it between its rows (`:grow`),
and each table then scrolls inside its own box instead of pushing the page
down. `:columns` gives the tables' headings words instead of `?p` and
`(count ?c)`.

The last component is an `:inspector` on the `concert` slot: it shows whatever
concert was clicked, through every view that fits a concert.

Here it is in the designer — the outline on the left is the layout above:

![The screen in the designer](images/05-designer.png)

Save it, go to **Home**, and click around: a composer, a venue, a concert.
Each choice is in the address bar, so a state of the screen can be bookmarked
or sent to someone.

## 7. A card for a concert

So far the inspector shows a concert as a table of facts — correct, and dull.
Let us give concerts a view of their own. Save this as
[`ui/components/concert-card.edn`](../examples/concerts/ui/components/concert-card.edn):

```clojure
{:doc      "a concert: when and where, the program, the ensemble and the composers"
 :presents :concert
 :title    "Concert"
 :order    1
 :props    {:object {:type :object :required true :doc "the concert"}}
 :sources
 {:when      {:query [:find ?s . :in $ ?c :where [?c :concert/start ?s]] :inputs [[:prop :object]]}
  :admission {:query [:find ?a . :in $ ?c :where [?c :concert/admission ?a]] :inputs [[:prop :object]]}
  :where     {:query [:find ?v ?city :in $ ?c :where [?c :concert/venue ?v] [?c :concert/city ?city]] :inputs [[:prop :object]]}
  :program   {:query [:find ?p :in $ ?c :where [?c :concert/program ?p]] :inputs [[:prop :object]]}
  :ensembles {:query [:find ?e :in $ ?c :where [?c :concert/ensemble ?e]] :inputs [[:prop :object]]}
  :composers {:query [:find ?p :in $ ?c :where [?c :concert/composer ?p]] :inputs [[:prop :object]]}
  :eras      {:query [:find ?era :in $ ?c :where [?c :concert/era ?era]] :inputs [[:prop :object]]}}
 :layout
 [:stack
  [:row {:ratio [2 1]}
   [:stat {:source :when :label "starts"}]
   [:stat {:source :admission :label "admission"}]]
  [:table {:source :where :title "Where" :columns ["venue" "city"]}]
  [:list {:source :program :title "Program"}]
  [:row
   [:list {:source :ensembles :title "Played by"}]
   [:list {:source :composers :title "Composers"}]
   [:list {:source :eras :title "Eras"}]]]}
```

It is a screen in miniature, with two differences. Its queries take their
input from a **prop** — `[:prop :object]`, the concert it is asked to show —
rather than from a slot. And it says `:presents :concert`.

That one line is all the wiring there is. You did not tell the Concerts screen
about the card, and you do not have to: the inspector asks "which views
present a concert?" and finds it. Reload Home and click a concert — the card
is the first tab, the facts the second. (You can also make a view from the
page: open any object and press **+ view**.)

### One query, one relation

Composers and eras are separate sources on purpose. It is tempting to write

```clojure
[:find ?p ?era :in $ ?c :where [?c :concert/composer ?p] [?c :concert/era ?era]]
```

but that asks for *every composer of the concert with every era of the
concert*: Bach beside "contemporary", Copland beside "baroque". The calendar
gives a concert a list of composers and a list of eras and never says which
goes with which, so no query over one concert can pair them. When two things
in a query are joined only through a third, you get every combination.

The era really belongs to the composer, not to the concert. The calendar does
not say so directly, but the graph can work it out: a concert with a single
composer and a single era tells you that composer's era.

```clojure
[:find ?p ?era (count ?c)
 :where [?c :concert/composer ?p] [?c :concert/era ?era]
        (not-join [?c ?p]   [?c :concert/composer ?q] [(not= ?q ?p)])
        (not-join [?c ?era] [?c :concert/era ?f]      [(not= ?f ?era)])]
```

"Concerts whose only composer is `?p` and whose only era is `?era`." Try it in
**Query**: Beethoven comes out classical, Handel baroque, Tchaikovsky
romantic.

It is only as good as the data. In the calendar pictured here it settles about
a third of the composers — the rest never have a concert to themselves — and
many concerts list no composer or no era at all. A query can recover a
relation the source implies; it cannot supply one the source never recorded.
Where that is so, the honest card shows the two lists side by side, as this
one does, and the fix belongs upstream: have whatever writes the calendar say
each composer's era, or keep a small file of composers and their eras (a CSV
imported with the same ids adds `:composer/era` to the composers you already
have), or say it by hand on the **Facts** screen.

## 8. Follow the links

Because venues, composers and cities are objects and not text, everything in
the card can be clicked. Open the **Inspector** from any object's heading and
it becomes a row of columns: a concert, then the composer you clicked in it,
then one of that composer's other concerts, as far as you like.

![The inspector: a concert, and the composer clicked in it](images/07-inspect.png)

The card you made is used here too, without your having done anything.

## What you built

- A **graph**, from a file, with the things the file names made into objects.
- A **screen**: seven queries, a layout, three commands and three lines that
  say what a click means.
- A **view** of a kind of thing, which the rest of the application found for
  itself.

All of it is a handful of text files in your project, and all of it can be
changed from the page.

## Where next

- **Dates.** `:concert/start` is text like `2027-02-17T19:00:00`, which sorts
  correctly. Click the *when* heading to reverse the order.
- **More views.** Give `venue` a card of its own: its address, its concerts,
  the composers heard there most.
- **Schema, by hand.** No file to import? **Schema** declares a whole kind of
  object from a few lines (`venue -> venue`, `composer* -> composer`) or a
  pasted example, and **Facts** says things about one object at a time.
- **Ask for it.** Start the server with `ANTHROPIC_API_KEY` set and type what
  you want into the designer's box: *"add a table of eras with how many
  concerts each has"*. Choose the model beside the box, press Ask, and accept
  or discard what it proposes.
- **Lock it down.** Drop `--no-auth`, mint a token, and sign in
  ([README](../README.md#who-may-do-what)).
- **Keep it.** `git init`. The project is text.
