# co.fwoar/moldable

A framework for **moldable user interfaces**: screens you shape to your data
from within the application itself.

A screen is a small document — some named Datalog queries and a tree of
components that draw them — over a graph of your data
([datascript](https://github.com/tonsky/datascript)). Nothing in a screen is
code. It can be written by hand, built by clicking in the designer, or asked
for in words from a model, and every one of those ways produces the same
document.

![The concerts of a calendar: by composer, by venue, and the one clicked](docs/images/06-concerts.png)

**New here?** Follow the [tutorial](docs/tutorial.md): from an empty directory
to the screen above, in about fifteen minutes.

## Try it

You need Java 17 or later and the [Clojure CLI](https://clojure.org/guides/install_clojure).

```
mkdir my-project && cd my-project
clojure -Sdeps '{:deps {co.fwoar/moldable {:git/url "https://github.com/fiddlerwoaroof/co-fwoar-moldable" :git/sha "<the latest commit>"}}}' \
        -M -m co.fwoar.moldable.run . --no-auth
```

Open <http://127.0.0.1:8799/>. An empty project opens in the designer.

That first run writes a `deps.edn` into the directory, so from then on it is
just

```
clojure -M:run
```

The **Guide** link in the bar at the top says where to begin and has ideas of
what to make.

`--no-auth` is for trying it out on your own machine. Without it the server
checks capabilities: see [Who may do what](#who-may-do-what).

## What you get

| Screen | What it is for |
|---|---|
| **Home** | your project's own first screen (`main`), once it has one |
| **UIs** | every screen there is, and the components to build with |
| **Browse** | the kinds of thing in the graph, their attributes, their objects |
| **Query** | a Datalog query, answered as a table |
| **Facts** | what the graph says of one object; assert and retract |
| **Schema** | the attributes; declare one, or a whole kind of object at once |
| **Import** | a CSV or JSON file's rows as objects, by a mapping you correct |
| **Inspector** | any object through its views; a click opens the next column |
| **Guide** | where to begin, and ideas |

All of these are themselves documents of the framework. Put a file of the same
name in your project's `ui/` and yours is shown instead.

## The idea in one page

**The graph.** Your data is objects with attributes: a concert *starts* at a
time, *is at* a venue, *has* composers. An attribute holds a value or points
at another object. You do not design tables; you say facts.

**A source** is a named query over the graph:

```clojure
:ui/sources
{:composers {:query [:find ?p (count ?c) :where [?c :concert/composer ?p]]}}
```

**A layout** is a tree of components, each given the source it draws:

```clojure
:ui/layout
[:stack
 [:stat  {:source :concerts :label "concerts"}]
 [:table {:source :composers :title "Composers"}]]
```

**State and commands.** A screen has slots (`:ui/state {:composer nil}`). A
command sets one. A *translator* says which command a click runs — and it says
so for a **type** of thing, not for one table:

```clojure
:ui/commands    {:show-composer {:args [[:composer :composer]]
                                 :do   [[:set :composer :composer]]}}
:ui/translators [{:from :composer :gesture :select
                  :command [:show-composer :object]}]
```

Now a click on any composer, in any view on the screen, chooses it; and a
source that takes the slot as an input (`:inputs [[:state :composer]]`) shows
that composer's concerts.

**Views are found by type.** A component that `:presents` a type is a view of
every object of that type. The inspector shows an object through every view
that fits it, so a card you make for a concert appears wherever a concert is
opened.

A view can say what is done **inside it**: `:commands` and `:translators` on
the component, written as a screen's. They apply only to what the view draws,
and there they come before the screen's own — so a card says once what a click
in it does, whichever screen shows the card.

## A project is a directory

```
my-project/
  deps.edn            how to run it (written for you)
  ui/                 your screens: one .edn document each
  ui/components/      your own views and components
  data/               files you imported, kept as they were given
  graph/schema.json   attributes you declared
  graph/imports/      how each imported file becomes objects
  graph/authored/     facts you asserted by hand, in order
  plugins/            your plugins
```

It is all text. Keep it in git; the generated `.gitignore` leaves the
project's secret out.

Replacing a file in `data/` with a newer one brings the graph up to date: it
is rebuilt from the files.

## Bringing data in

**Import** takes a CSV or JSON file (an array of objects, or JSON Lines: an object
a line) and shows one row per column. For each you
say:

- whether to **keep** it and what the **attribute** is called;
- what it is **read as**: a string, a number, a date, a date and time — or
  **a link** to a thing of its own type. Two rows naming the same venue point
  at one venue;
- whether the cell holds **several** values (a list of composers).

There is nothing to declare first: the mapping *is* the schema.

With no data yet, **Schema** declares a whole kind of object at once. Write
its attributes one a line:

```
start
program — what is played
venue -> venue
composer* -> composer
```

(a name; `-> type` for a link; `*` for several; ` — ` and a description) — or
paste an example of one, a JSON object or the lines of a calendar event.

## Who may do what

Without `--no-auth`, access is by **capability tokens**. A visitor with no
token may read and nothing else.

```
clojure -M:run cap mint                           # everything
clojure -M:run cap mint --allow read,design       # only these
clojure -M:run cap mint --allow read,ask --model claude-haiku-5-5 --expires 30d
```

Sign in by opening `http://127.0.0.1:8799/#cap=<token>`. The part after `#`
is never sent to a server; the page trades it for a session cookie and removes
it from the address.

| Operation | Allows |
|---|---|
| `read` | seeing screens, the graph, the list of models |
| `design` | saving a screen |
| `edit` | importing, changing the schema, asserting and retracting facts |
| `ask` | putting a request to a model (it costs money) |

Anyone holding a token can narrow it (`cap attenuate TOKEN --allow read`) and
nobody can widen one. `cap revoke TOKEN` withdraws it. `--anonymous OPS` (or
`none`) changes what a visitor without a token may do.

The server listens on your own machine only (127.0.0.1).

## Asking a model

Start the server with a provider's key in its environment:

```
ANTHROPIC_API_KEY=… clojure -M:run
```

The designer's box then takes a request in words and proposes a change for you
to accept or discard; a view's **explain** button says in plain words what its
query finds. **You always choose the model first** — the picker starts on
Claude Haiku — and nothing is sent until you press the button.

OpenRouter is activated the same way (`OPENROUTER_API_KEY`), and a plugin can
add another provider.

## Plugins

A plugin is a file in your project's `plugins/`:

| File | Runs in |
|---|---|
| `name.clj` | the server |
| `name.cljs` | the browser (compiled to its own bundle) |
| `name.cljc` | both |

A plugin registers things: a component, a model provider, a reader for a kind
of file to import. What a plugin needs from elsewhere is added to your
project's `deps.edn`.

[`examples/plugins/ical.clj`](examples/plugins/ical.clj) teaches Import to
read calendar files (`.ics`). Copy it into `plugins/`, uncomment the ical4j
line in your `deps.edn`, and restart.

## Using it as a library

The application above is one use of the framework. The same parts can draw
your own program's data:

| Namespace | What it is |
|---|---|
| `co.fwoar.moldable.graph` | the graph store, and the *host adapter* that says what your objects are |
| `co.fwoar.moldable.ui` | documents, the component registry, rendering (portable) |
| `co.fwoar.moldable.views` | tables, lists, graphs, timelines over a query's result |
| `co.fwoar.moldable.store` | where documents are kept; drafts, saving, checks |
| `co.fwoar.moldable.import` | tables to objects by a mapping; readers |
| `co.fwoar.moldable.cap` | capability tokens |
| `co.fwoar.moldable.models`, `.prompt` | model providers; asking for a change |
| `co.fwoar.moldable.app`, `.run` | the application by itself |

Three calls connect it to a program of your own:
`co.fwoar.moldable.graph/adapt!` (what an object is: its id, its title, its
type, its address), `co.fwoar.moldable.store/configure!` (where screens are
kept) and `co.fwoar.moldable.ui/register!` (a component of your own). Each
namespace's docstring is its reference.

## Developing the framework

```
clojure -M:run DIR                 # serve a project from this checkout
./build.sh                         # compile the page's script (needs shadow-cljs: the :cljs alias)
clojure -M:test -e "(require 'co.fwoar.moldable-test) (clojure.test/run-tests 'co.fwoar.moldable-test)"
clojure -M:test -e "(require 'co.fwoar.moldable-app-test) (clojure.test/run-tests 'co.fwoar.moldable-app-test)"
clojure -M:test -e "(require 'co.fwoar.moldable.json-test) (clojure.test/run-tests 'co.fwoar.moldable.json-test)"
clojure -M:cljs:test -m shadow.cljs.devtools.cli compile test && node target/test/test.cjs   # the portable tests, in JavaScript
test/run-browser.sh                # the application driven in headless Chrome
```

The compiled script (`resources/co/fwoar/moldable/public/moldable.js`) is
committed, so the framework runs from its repository with nothing to build.

## Related

- [co.fwoar/markdown](https://github.com/fiddlerwoaroof/co-fwoar-markdown) — the Markdown the `:markdown` component draws
- [co.fwoar/peg](https://github.com/fiddlerwoaroof/co-fwoar-peg) — the grammar library under it
