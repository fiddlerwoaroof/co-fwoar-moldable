// The framework running by itself, exercised in headless Chrome (see test/run-browser.sh):
//   node test/browser.mjs http://127.0.0.1:PORT
// No dependencies: Chrome's DevTools protocol over node's own WebSocket (test/cdp.mjs,
// which says what bounds every wait and how a slow machine is made on purpose).
import { browser } from "./cdp.mjs";

const base = process.argv[2];
const { send, page, goto, waitsRunOut, close } = await browser({ base, window: "1400,1000", profile: "moldable-e2e-" });

let passed = 0, failed = 0, stopped = 0;
function check(name, got, want) {
  const ok = JSON.stringify(got) === JSON.stringify(want);
  const ranOut = waitsRunOut().map((w) => `\n         a wait before it ran out — ${w}`).join("");
  if (ok) { passed++; console.log(`ok   - ${name}${ranOut}`); }
  else { failed++; console.log(`FAIL - ${name}\n         got  ${JSON.stringify(got)}\n         want ${JSON.stringify(want)}${ranOut}`); }
}

try {
  await goto("/");
  check("a project with no UI of its own opens in the designer, on the whole page",
    await page(`const ud = await until(() => document.querySelector("#article > .ud .ud-palette, #article > .ud #ud-palette"));
      return [!!ud, location.pathname + location.search, document.querySelector(".ud-name").textContent]`),
    [true, "/ui/main?design=1&first=designer", "main"]);

  await goto("/ui/import");
  check("data is imported in the page: a file chosen is kept and its mapping shown; corrected and imported, its rows are objects of the graph",
    await page(`const picker = await until(() => document.querySelector(".ui-import input[type=file]"));
      const dt = new DataTransfer(); dt.items.add(new File(["id,name,born\\n1,Ada Lovelace,1815\\n2,Grace Hopper,1906\\n"], "people.csv", { type: "text/csv" }));
      picker.files = dt.files; picker.dispatchEvent(new Event("change", { bubbles: true }));
      const form = await until(() => document.querySelector(".ui-import-form"));
      const shown = [form.querySelector(".ui-import-what").textContent, form.querySelector('[data-field="type"]').value, form.querySelector('[data-field="id"]').value,
                     [...form.querySelectorAll("tbody tr")].map((r) => r.children[1].textContent), new URLSearchParams(location.search).get("file")];
      form.querySelector('[data-field="type"]').value = "person";
      form.querySelector('[data-field="attr:name"]').value = ":person/name";
      form.querySelector('[data-field="attr:born"]').value = ":person/born";
      click(form.querySelector("[data-form-command]"));
      const said = await until(() => { const v = document.querySelector(".ui-root .ui-value"); return /objects? of type/.test(v.textContent) && v.textContent; });
      const q = '[:find ?i ?n ?b :where [?e :object/type "person"] [?e :object/id ?i] [?e :person/name ?n] [?e :person/born ?b]]';
      const found = (await (await fetch("/api/graph?fn=q&args=" + encodeURIComponent(JSON.stringify([q])))).json()).result;
      return [shown, /2 objects of type person from people.csv/.test(said), found.sort()]`),
    [["people.csv · 2 rows", "people", "id", ["id", "name", "born"], "=people.csv"], true,
     [["person:1", "Ada Lovelace", 1815], ["person:2", "Grace Hopper", 1906]]]);

  await goto("/ui/schema");
  check("an attribute is added to the schema in the page",
    await page(`const form = await until(() => document.querySelector(".ui-schema .ui-form"));
      form.querySelector('[data-field="ident"]').value = ":person/nickname";
      form.querySelector('[data-field="doc"]').value = "what friends call them";
      click(form.querySelector("[data-form-command]"));
      const row = await until(() => [...document.querySelectorAll(".ui-schema tbody tr")].find((r) => r.children[0].textContent === ":person/nickname"));
      return [!!row, row && row.children[4].textContent, row && row.children[5].textContent, !!(row && row.querySelector("[data-command]"))]`),
    [true, "authored", "what friends call them", true]);
  check("a whole kind of object is declared at once in the page: its attributes a line each, links and several among them",
    await page(`const form = await until(() => document.querySelector(".ui-schema .ui-declare-form"));
      form.querySelector('[data-field="type"]').value = "concert";
      form.querySelector('[data-field="text"]').value = "start\\nprogram — what is played\\nvenue -> venue\\ncomposer* -> composer";
      click(form.querySelector("[data-form-command]"));
      const rows = await until(() => { const r = [...document.querySelectorAll(".ui-schema tbody tr")].filter((x) => x.children[0].textContent.startsWith(":concert/")); return r.length === 4 && r; });
      return rows.map((r) => [0, 1, 2, 5].map((i) => r.children[i].textContent))`),
    [[":concert/composer", "an object", "many", "a composer"], [":concert/program", "a value", "one", "what is played"],
     [":concert/start", "a value", "one", ""], [":concert/venue", "an object", "one", "a venue"]]);

  await goto("/ui/facts?object=%3Dperson%3A1");
  check("a fact is asserted about an object in the page, and retracted",
    await page(`const form = await until(() => document.querySelector(".ui-facts .ui-form"));
      const before = [...document.querySelectorAll(".ui-facts tbody tr")].map((r) => r.children[0].textContent).sort();
      const bornRow = [...document.querySelectorAll(".ui-facts tbody tr")].find((r) => r.children[0].textContent === ":person/born");
      form.querySelector('[data-field="attr"]').value = ":person/nickname";
      form.querySelector('[data-field="value"]').value = "Countess";
      click(form.querySelector("[data-form-command]"));
      const row = () => [...document.querySelectorAll(".ui-facts tbody tr")].find((r) => r.children[0].textContent === ":person/nickname");
      const added = await until(() => row() && row().children[1].textContent);
      const bornAfterAdd = [...document.querySelectorAll(".ui-facts tbody tr")].find((r) => r.children[0].textContent === ":person/born");
      const noDivInTbody = !document.querySelector(".ui-facts tbody > div");
      click(row().querySelector("[data-command]"));
      const gone = await until(() => !row());
      const bornAfterRetract = [...document.querySelectorAll(".ui-facts tbody tr")].find((r) => r.children[0].textContent === ":person/born");
      return [before.includes(":person/born"), added, !!gone, bornRow === bornAfterAdd && bornRow === bornAfterRetract, noDivInTbody]`),
    [true, "Countess", true, true, true]);

  await goto("/ui");
  check("the list of UIs is a document over the UI as the graph has it: each UI in brief, the ways to a new one, the components with the examples of each; sorted by a heading, the order in the address",
    await page(`const mine = await until(() => [...document.querySelectorAll(".ui-list-views > li")].find((li) => li.textContent.includes("ui/browse.edn")));
      if (!mine) return ["the documents are not listed", document.querySelector("#article").textContent.slice(0, 200)];
      const nav = [...document.querySelectorAll(".moldable-nav a")].filter((a) => a.classList.contains("active")).map((a) => a.textContent);
      const said = [document.querySelector("#article h1").firstChild.textContent.trim(), mine.querySelector("a.ui-link").getAttribute("href"),
        [...document.querySelectorAll(".ui-new button")].map((b) => b.textContent), /^Templates & views \\(\\d+\\)$/.test(document.querySelector("details.ui-internal > summary").textContent)];
      const row = document.querySelector('.g-table a[data-pobj="component:graph"]').closest("tr");
      const cells = [row.children[1].textContent, /source\\*/.test(row.children[3].textContent), [...row.children[4].querySelectorAll("a.ui-link")].map((a) => a.getAttribute("href")).includes("/ui/moldable")];
      const first = () => document.querySelector('.ui-view[data-source="components"] tbody tr a[data-pobj]').dataset.pobj;
      const before = first();
      click(document.querySelector('.ui-view[data-source="components"] thead th'));
      await until(() => first() !== before);
      const sorted = [before < first(), location.pathname, new URLSearchParams(location.search).get("components")];
      click([...document.querySelectorAll(".ui-list-views > li a.ui-link")].find((a) => a.getAttribute("href") === "/ui/browse"));
      await until(() => location.pathname === "/ui/browse" && document.querySelector('.ui-root [data-pt="kind"]'));
      return [nav, said, cells, sorted, location.pathname]`),
    [["UIs"], ["UIs", "/ui/browse", ["Ask for a UI…", "Design a new UI…"], true], ["view", true, true], [true, "/ui", "=0 desc"], "/ui/browse"]);

  await goto("/ui/browse");
  check("the screens are linked — the one being shown is marked — and the graph is browsed: a type clicked shows its objects, an object clicked is shown there, beside the list",
    await page(`const nav = [...document.querySelectorAll(".moldable-nav a")].map((a) => [a.textContent, a.classList.contains("active")]);
      const kind = await until(() => [...document.querySelectorAll('.ui-root [data-pt="kind"]')].find((x) => x.textContent === "person"));
      click(kind);
      const attr = await until(() => [...document.querySelectorAll('.ui-root [data-pt="attribute"]')].find((x) => x.textContent === ":person/born"));
      click(attr);
      const held = await until(() => { const t = document.querySelector('.ui-view[data-source="values"]'); return t && t.textContent.includes("1815") && t.textContent.includes("1906"); });
      if (!held) return ["the attribute's values were not shown"];
      const row = await until(() => [...document.querySelectorAll(".ui-root a[data-pobj]")].find((a) => a.dataset.pobj === "person:1"));
      const type = new URLSearchParams(location.search).get("type");
      const valuesViewBefore = document.querySelector('.ui-view[data-source="values"]');
      click(row);
      const shown = await until(() => { const i = document.querySelector(".ui-panel .ui-inspecting"); return i && i.textContent.includes("Ada Lovelace"); });
      const valuesViewKept = valuesViewBefore && valuesViewBefore === document.querySelector('.ui-view[data-source="values"]');
      return [nav, type, location.pathname, new URLSearchParams(location.search).get("object"), !!shown, valuesViewKept]`),
    [[["Home", false], ["UIs", false], ["Browse", true], ["Query", false], ["Facts", false], ["Schema", false], ["Import", false], ["Guide", false]],
     "=person", "/ui/browse", "person:1", true, true]);
  check("views are panels: side by side their bodies begin and end together; a heading says what the view is of, with a ✕ to let go; columns are headed in words",
    await page(`const r = (e) => { const x = e.getBoundingClientRect(); return Math.round(x.top) + ":" + Math.round(x.bottom); };
      const rows = [...document.querySelectorAll(".ui-fill > .ui-row")].map((row) => new Set([...row.querySelectorAll(":scope > .ui-cell .ui-view > .dl-out, :scope > .ui-cell .ui-panel > .ui-inspecting")].filter((e) => !e.parentElement.closest(".ui-inspecting")).map(r)).size);
      const head = document.querySelector('.ui-view[data-source="attributes"] > .ui-view-head');
      const chip = head.querySelector(".ui-chip"); const said = [head.querySelector(".ui-title").textContent, chip.dataset.slot, chip.querySelector(".ui-chip-value").textContent];
      const ths = [...document.querySelectorAll('.ui-view[data-source="kinds"] thead th')].map((t) => [t.textContent, t.title]);
      const attrView = document.querySelector('.ui-view[data-source="attributes"]');
      const firstAttrRow = attrView.querySelector("tbody tr");
      const firstAttrText = firstAttrRow.textContent;
      click(attrView.querySelector('thead th[data-col="0"]'));
      await until(() => attrView.querySelector('thead th[data-col="0"]').classList.contains("asc"));
      click(attrView.querySelector('thead th[data-col="0"]'));
      await until(() => attrView.querySelector('thead th[data-col="0"]').classList.contains("desc"));
      const attrOrderChanged = attrView.querySelector("tbody tr").textContent !== firstAttrText;
      const attrRowMovedSame = [...attrView.querySelectorAll("tbody tr")].some((tr) => tr === firstAttrRow);
      click(chip.querySelector(".ui-clear"));
      await until(() => !new URLSearchParams(location.search).get("type")); await idle();
      const attrViewKeptAfterClear = attrView === document.querySelector('.ui-view[data-source="attributes"]');
      return [rows, said, ths, !!document.querySelector('.ui-view[data-source="attributes"][data-waiting]'), attrOrderChanged, attrRowMovedSame, attrViewKeptAfterClear]`),
    [[1, 1], ["Attributes", "type", "person"], [["type", "?t"], ["objects", "(count ?e)"]], true, true, true, true]);

  await goto("/ui/another?design=1&first=prompt");
  check("the designer opened prompt first has the focus in its prompt",
    await page(`const prompt = await until(() => document.querySelector("#ud-prompt"));
      await until(() => document.activeElement === prompt);
      return document.activeElement === prompt`),
    true);

  await goto("/ui/inspect?path=person%3A1");
  check("the inspector is the one of many columns: an object's views in a pane, a fact asserted in it, and an object clicked there opened in the next pane",
    await page(`const pane = () => [...document.querySelectorAll(".ui-columns .ui-pane")];
      await until(() => pane().length === 1 && pane()[0].querySelector(".ui-facts .ui-form"));
      const pane0Before = pane()[0];
      const tabs = [...pane()[0].querySelectorAll('[role="tab"]')].map((t) => t.textContent);
      const form = pane()[0].querySelector(".ui-facts .ui-form");
      form.querySelector('[data-field="attr"]').value = ":object/links";
      form.querySelector('[data-field="value"]').value = "person:2";
      click(form.querySelector("[data-form-command]"));
      const link = await until(() => [...pane()[0].querySelectorAll('.ui-view a[data-pobj="person:2"]')][0]);
      click(link);
      await until(() => pane().length === 2);
      const pane0KeptOnOpen = pane0Before === pane()[0];
      const second = await until(() => [...pane()[1].querySelectorAll(".ui-facts tbody tr")].find((r) => r.children[0].textContent === ":person/name"));
      const back = await until(() => [...pane()[1].querySelectorAll('.ui-view a[data-pobj="person:1"]')][0]);
      const path = new URLSearchParams(location.search).get("path");
      click(pane()[1].querySelector(".ui-pane-close"));
      await until(() => pane().length === 1);
      const pane0KeptOnClose = pane0Before === pane()[0];
      return [tabs, pane().length, path, second && second.children[1].textContent, !!back, new URLSearchParams(location.search).get("path"), pane0KeptOnOpen, pane0KeptOnClose]`),
    [["Facts"], 1, "person:1|person:2", "Grace Hopper", true, "person:1", true, true]);

  await goto("/ui/query");
  check("a query is written and run in the page, and is in the address",
    await page(`const box = await until(() => document.querySelector(".ui-query textarea"));
      box.value = '[:find ?n :where [?e :person/born ?b] [(< ?b 1900)] [?e :person/name ?n]]';
      click(document.querySelector(".ui-query [data-submit-command]"));
      const out = await until(() => { const o = document.querySelector(".ui-query-out"); return o && o.textContent.includes("Ada Lovelace") && o.textContent; });
      return [!!out, out && !out.includes("Grace Hopper"), (new URLSearchParams(location.search).get("q") || "").includes("person/born")]`),
    [true, true, true]);

  await goto("/ui/browse");
  check("the designer opened from a screen takes its place in the main region, under the toolbar that holds its commands; left with changes unsaved, a sheet asks first — not the browser — and the screen is there again",
    await page(`const link = await until(() => document.querySelector("h1 a.ui-design-link")); window.confirm = () => { window.__confirmed = true; return true; };
      click(link); await until(() => document.querySelector("#ud-canvas .ui-node") && document.querySelector("#ud-status").textContent === "saved");
      const over = [!!document.querySelector("#article > .ui-in-place > .ud"), udTestState().close];
      click(document.querySelector("[data-add=text]")); await until(() => document.querySelector("#ud-status").textContent === "unsaved changes");
      click(document.querySelector("#shell .ui-toolbar [data-key=designer-close]")); const sheet = await until(() => document.querySelector("dialog.ui-sheet[open]"));
      if (!sheet) return ["no sheet asked"];
      click(sheet.querySelector(".ui-sheet-ok")); await until(() => !document.querySelector(".ud") && document.querySelector(".ui-root"));
      return [over, location.pathname + location.search, !window.__confirmed, !document.querySelector(".ui-in-place")]`),
    [[true, "/ui/browse"], "/ui/browse", true, true]);

  // A view with commands and translators of its own, saved as the designer saves one
  // (a view's document: its table is the document's there), and a document that draws it.
  const hail = `{:ui/title "Hail"
 :ui/view {:presents :person :props {:object {:type :object :required true}}}
 :ui/state {:object "person:1"}
 :ui/sources {:people {:query [:find ?p :where [?p :person/born _]]}}
 :ui/commands {:hail {:doc "Hail them" :args [[:who :person]] :do [[:set :hailed :who]]}}
 :ui/translators [{:from :person :gesture :select :command [:hail :object]}]
 :ui/layout [:stack [:list {:source :people}] [:button {:command [:hail [:state :object]] :label "Hail"}]]}`;
  const hailing = `{:ui/title "Hailing"
 :ui/state {:picked nil :hailed nil}
 :ui/sources {:people {:query [:find ?p ?b :where [?p :person/born ?b]]}}
 :ui/commands {:pick {:doc "Pick them" :args [[:who :person]] :do [[:set :picked :who]]}}
 :ui/translators [{:from :person :gesture :select :command [:pick :object]}]
 :ui/layout [:stack [:table {:source :people}] [:person-hail {:object "person:1"}]
             [:value {:slot :picked :label "picked"}] [:value {:slot :hailed :label "hailed"}]]}`;
  check("a view is saved with commands and translators of its own, and a document that draws it has no problems",
    await page(`const save = async (name, source) => (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name, source }) })).json()).problems;
      const a = await save("view:person-hail", ${JSON.stringify(hail)});
      const b = await save("hailing", ${JSON.stringify(hailing)});
      const ui = await (await fetch("/api/ui/hailing")).json();
      return [a, b, ui.problems.length, Object.keys(ui.table.commands).filter((c) => c.includes("hail")),
              ui.table.translators.filter((t) => t.view).map((t) => [t.view, t.command])]`),
    [0, 0, 0, ["person-hail.hail"], [["person-hail", ["person-hail.hail", "object"]]]]);
  await goto("/ui/hailing");
  check("what is done inside a view is the view's: a click on a person there runs its own command, outside it the document's; its menu and its button are its own",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const view = () => document.querySelector('.ui-root [data-scope="person-hail"]');
      const inside = () => view().querySelector('a[data-pobj="person:2"]');
      const outside = () => document.querySelector('.ui-root .ui-view[data-source="people"] a[data-pobj="person:2"]');
      await until(() => view() && inside() && outside());
      const scoped = [!!view().querySelector('a[data-pobj="person:2"]'), !outside().closest("[data-scope]")];
      click(outside());
      await until(() => slot("picked"));
      const first = [slot("picked"), slot("hailed")];
      click(inside());
      await until(() => slot("hailed"));
      const second = [slot("picked"), slot("hailed")];
      const menu = async (el) => {
        el.dispatchEvent(new MouseEvent("contextmenu", { bubbles: true, cancelable: true, button: 2, clientX: 40, clientY: 40 }));
        const m = await until(() => document.querySelector(".ui-menu"));
        const items = m ? [...m.querySelectorAll("button")].map((b) => b.textContent) : [];
        document.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape", bubbles: true }));
        await until(() => !document.querySelector(".ui-menu"));
        return items;
      };
      const inMenu = await menu(inside()), outMenu = await menu(outside());
      click(view().querySelector("button.ui-button"));
      await until(() => slot("hailed") === "person:1");
      return [scoped, first, second, inMenu.some((t) => t.startsWith("Hail them")), outMenu.some((t) => t.startsWith("Hail them")),
              outMenu.some((t) => t.startsWith("Pick them")), [slot("picked"), slot("hailed")]]`),
    [[true, true], ["person:2", null], ["person:2", "person:2"], true, false, true, ["person:2", "person:1"]]);

  // The hover gesture (facts#3dd5fc81): a mouse come to rest on a presentation runs the
  // :hover translator the table in force has for it; a finger's pointerover, or a mouse
  // that leaves before it rests, runs nothing; and what a hover runs is not in the menu.
  const resting = `{:ui/title "Resting"
 :ui/state {:rested nil}
 :ui/sources {:people {:query [:find ?p ?b :where [?p :person/born ?b]]}}
 :ui/commands {:rest-on {:doc "Rest on them" :args [[:who :person]] :do [[:set :rested :who]]}}
 :ui/translators [{:from :person :gesture :hover :command [:rest-on :object]}]
 :ui/layout [:stack [:table {:source :people}] [:value {:slot :rested :label "rested"}]]}`;
  check("a document with a :hover translator has no problems",
    await page(`return (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name: "resting", source: ${JSON.stringify(resting)} }) })).json()).problems`),
    0);
  await goto("/ui/resting");
  check("a mouse at rest on a presentation runs its :hover translator; a finger, or a mouse that moves on first, runs nothing; the menu leaves it out",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const at = (o) => document.querySelector('.ui-root a[data-pobj="' + o + '"]');
      await until(() => at("person:1") && at("person:2"));
      const over = (el, pointerType) => el.dispatchEvent(new PointerEvent("pointerover", { bubbles: true, pointerType }));
      const out = (el, to) => el.dispatchEvent(new PointerEvent("pointerout", { bubbles: true, pointerType: "mouse", relatedTarget: to }));
      over(at("person:1"), "touch"); const finger = await never(() => slot("rested"), 700);
      over(at("person:1"), "mouse"); await never(() => false, 100); out(at("person:1"), document.body); const left = await never(() => slot("rested"), 700);
      over(at("person:2"), "mouse"); await until(() => slot("rested")); const rested = slot("rested");
      at("person:1").dispatchEvent(new MouseEvent("contextmenu", { bubbles: true, cancelable: true, button: 2, clientX: 40, clientY: 40 }));
      const m = await until(() => document.querySelector(".ui-menu"));
      const items = m ? [...m.querySelectorAll("button")].map((b) => b.textContent) : [];
      document.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape", bubbles: true }));
      await until(() => !document.querySelector(".ui-menu"));
      return [finger, left, rested, items.length > 0, items.some((t) => t.startsWith("Rest on them"))]`),
    [null, null, "person:2", true, false]);

  // A command enabled by the object it is given (ticket:3d1df84d), and one that takes
  // the object it lacks from a slot (ticket:44fe1cd9): a view's button, enabled by the
  // object the view presents; a toolbar's item, about what the document's slot holds.
  const elder = `{:ui/title "Elder"
 :ui/view {:presents :person :props {:object {:type :object :required true}}}
 :ui/state {:object "person:1"}
 :ui/commands {:toast {:doc "Toast them" :args [[:who :person]] :do [[:set :toasted :who]]
                       :when {:enabled-by "Choose someone born before 1900." :query [:find ?p . :in $ ?p :where [?p :person/born ?b] [(< ?b 1900)]]
                              :inputs [[:arg :who]]}}}
 :ui/layout [:button {:command [:toast [:state :object]] :label "Toast"}]}`;
  const elders = `{:ui/title "Elders"
 :ui/state {:picked nil :toasted nil :honoured nil}
 :ui/sources {:people {:query [:find ?p ?b :where [?p :person/born ?b]]}}
 :ui/commands {:pick {:doc "Pick them" :args [[:who :person]] :do [[:set :picked :who]]}
               :honour {:doc "Honour them" :args [[:who :person {:slot :picked}]] :do [[:set :honoured :who]]
                        :when {:enabled-by "Choose someone born before 1900." :query [:find ?p . :in $ ?p :where [?p :person/born ?b] [(< ?b 1900)]]
                               :inputs [[:arg :who]]}
                        :toolbar "elders" :label "Honour" :symbol "star"}}
 :ui/translators [{:from :person :gesture :select :command [:pick :object]}]
 :ui/layout [:stack [:table {:source :people}] [:person-elder {:object "person:1"}] [:person-elder {:object "person:2"}]
             [:value {:slot :picked :label "picked"}] [:value {:slot :toasted :label "toasted"}]
             [:value {:slot :honoured :label "honoured"}]]}`;
  check("a view's command that asks about the object it is given, and a document's that takes it from a slot, are saved without problems",
    await page(`const save = async (name, source) => (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name, source }) })).json()).problems;
      const a = await save("view:person-elder", ${JSON.stringify(elder)});
      const b = await save("elders", ${JSON.stringify(elders)});
      const ui = await (await fetch("/api/ui/elders")).json();
      const c = ui.table.commands;
      return [a, b, ui.problems.length, [c["person-elder.toast"].tested, c["person-elder.toast"].about], [c.honour.about, c.honour.args]]`),
    [0, 0, 0, [true, "who"], ["who", [["who", "person", { slot: "picked" }]]]]);
  await goto("/ui/elders");
  check("a view's button is enabled by the object the view presents; a toolbar's item runs its command on what the slot holds, and is enabled only where it applies to that — elsewhere drawn disabled (facts#80164612)",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const toasts = () => [...document.querySelectorAll(".ui-root button.ui-button")].filter((b) => b.textContent === "Toast");
      const item = () => document.querySelector("#shell .ui-toolbar [data-key=honour]");
      const row = (ref) => document.querySelector('.ui-root .ui-view[data-source="people"] a[data-pobj="' + ref + '"]');
      await until(() => toasts().length === 2 && toasts()[1].disabled && !toasts()[0].disabled && item());
      const buttons = toasts().map((b) => b.disabled);
      const unknown = item().hidden;
      click(row("person:2"));
      await until(() => slot("picked") === "person:2" && item() && item().disabled);
      const forGrace = [slot("picked"), item().disabled && !item().hidden, toasts().map((b) => b.disabled)];
      click(row("person:1"));
      await until(() => slot("picked") === "person:1" && item() && !item().disabled);
      const forAda = [slot("picked"), item().disabled];
      click(item());
      await until(() => slot("honoured"));
      click(toasts()[0]);
      await until(() => slot("toasted"));
      // the one that does not apply is not run, whatever names it
      await window.uiRunCommand(["person-elder.toast", "person:2"]);
      await window.uiRunCommand(["honour", "person:2"]);
      return [buttons, unknown, forGrace, forAda, slot("honoured"), slot("toasted")]`),
    [[false, true], false, ["person:2", true, [false, true]], ["person:1", false], "person:1", "person:1"]);
  check("a view drawn in the page accepts a command: a gadget that says data-accept-command runs it with what the view around it holds, and asks in no sheet",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const box = document.createElement("div"); box.setAttribute("data-accepts", "");
      const make = (tag, attrs, text) => { const el = document.createElement(tag); for (const [k, v] of Object.entries(attrs)) el.setAttribute(k, v); if (text) el.textContent = text; box.append(el); return el; };
      make("input", { type: "text", "data-live": "value" }); make("input", { type: "text", "data-live": "elsewhere" });
      make("button", { "data-accept-command": JSON.stringify(["set-slot", "toasted"]) }, "put");
      make("button", { class: "named", "data-accept-command": JSON.stringify(["set-slot", "honoured"]), "data-accept-args": JSON.stringify({ value: "elsewhere" }) }, "put the other");
      document.querySelector(".ui-root").append(box);
      box.querySelector("[data-live=value]").value = "by hand"; box.querySelector("[data-live=elsewhere]").value = "from elsewhere";
      click(box.querySelector("button")); await until(() => slot("toasted") === "=by hand");
      const asked = !!document.querySelector("dialog[open]");
      // (the drawing made again does not hold what a script added: the box is put back)
      if (!box.isConnected) document.querySelector(".ui-root").append(box);
      click(box.querySelector("button.named")); await until(() => slot("honoured") === "=from elsewhere");
      box.remove();
      return [slot("toasted"), slot("honoured"), asked, !!document.querySelector("dialog[open]")]`),
    ["=by hand", "=from elsewhere", false, false]);

  // ------------------------------- an object wanted: pointed at, or named in a sheet
  const naming = `{:ui/title "Naming"
 :ui/state {:picked nil}
 :ui/sources {:people {:query [:find ?p ?b :where [?p :person/born ?b]]}}
 :ui/commands {:pick {:doc "Pick them" :args [[:who :person]] :do [[:set :picked :who]]}
               :start-over {:doc "Start over" :args [] :do [[:clear :picked]]
                            :toolbar "naming" :label "Start Over" :symbol "arrow.counterclockwise"}}
 :ui/layout [:stack [:table {:source :people}] [:button {:command [:pick] :label "Pick…"}]
             [:value {:slot :picked :label "picked"}]]}`;
  const aPerson = `{:ui/title "A person"
 :ui/view {:accepts {:type :person} :value :picked
           :props {:label {:type :string} :value {:type :string}}}
 :ui/state {:label nil :value nil}
 :ui/sources {:people {:query [:find ?p :where [?p :person/born _]]}
              :picked {:from :chosen :relation :value}}
 :ui/layout [:menu {:as :chosen :source :people :label [:state :label]}]}`;
  const NAMING = `const slot = (k) => new URLSearchParams(location.search).get(k);
      const pick = () => [...document.querySelectorAll(".ui-root .ui-button")].find((b) => b.textContent === "Pick…");
      const bar = () => document.querySelector(".ui-root .ui-accept-bar");
      const sheet = () => document.querySelector("dialog.ui-accepting-values[open]");
      const slash = () => document.dispatchEvent(new KeyboardEvent("keydown", { key: "/", bubbles: true, cancelable: true }));`;
  check("a document whose command lacks an object is saved",
    await page(`return (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name: "naming", source: ${JSON.stringify(naming)} }) })).json()).problems`),
    0);
  await goto("/ui/naming");
  check("while an object is pointed at a line says so, with a way to name it and to give up; / opens a sheet of the one field, completing among the type's objects; cancelled, it is still pointed at; what is named answers it",
    await page(`${NAMING}
      await until(() => pick());
      click(pick());
      await until(() => bar());
      const shown = [bar().querySelector(".ui-accept-prompt").textContent, [...bar().querySelectorAll("button")].map((b) => b.textContent)];
      slash();
      await until(() => sheet());
      const field = sheet().querySelector('input[data-live="arg-0/value"]');
      const asked = [sheet().querySelector(".ui-sheet-title").textContent, field.hasAttribute("data-strict"), sheet().querySelectorAll("datalist option").length > 1];
      click(sheet().querySelector(".ui-sheet-cancel"));
      await until(() => !sheet());
      await drawn();
      const still = [!sheet(), !!bar(), slot("picked")];
      click(bar().querySelector(".ui-accept-name"));
      await until(() => sheet());
      const again = sheet().querySelector('input[data-live="arg-0/value"]');
      again.value = "nobody";
      again.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await drawn();
      const refused = [!!sheet(), again.getAttribute("aria-invalid")];
      again.value = "person:2";
      again.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await until(() => slot("picked") === "person:2" && !bar());
      return [shown, asked, still, refused, [slot("picked"), !!bar(), !!document.querySelector("dialog.ui-accepting-values")]]`),
    [["Pick them: who — a person", ["name it…", "cancel"]], ["Pick them: who", true, true], [true, true, null], [true, "true"], ["person:2", false, false]]);
  check("its cancel gives the command up, as Escape does; Escape in the sheet closes only the sheet",
    await page(`${NAMING}
      click(pick());
      await until(() => bar());
      slash();
      await until(() => sheet());
      document.dispatchEvent(new KeyboardEvent("keydown", { key: "Escape", bubbles: true, cancelable: true }));
      await drawn();
      const kept = !!bar() && !!sheet();
      sheet().dispatchEvent(new Event("cancel", { cancelable: true }));
      await until(() => !sheet());
      const still = !sheet() && !!bar();
      click(bar().querySelector(".ui-accept-cancel"));
      await until(() => !bar());
      await drawn();
      return [kept, still, !!bar(), slot("picked"), document.querySelectorAll(".ui-acceptable").length]`),
    [true, true, false, "person:2", 0]);
  check("a view that accepts a type is saved, and is then the field of an argument of that type",
    await page(`${NAMING}
      const problems = (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name: "view:a-person", source: ${JSON.stringify(aPerson)} }) })).json()).problems;
      click(pick());
      await until(() => bar());
      click(bar().querySelector(".ui-accept-name"));
      await until(() => sheet());
      const menu = sheet().querySelector('select[data-live="arg-0.chosen/value"]');
      const made = [!!menu, !!sheet().querySelector("input[data-strict]"), menu && [...menu.options].some((o) => o.value === "person:1")];
      menu.value = "person:1";
      click(sheet().querySelector(".ui-sheet-ok"));
      await until(() => slot("picked") === "person:1" && !bar());
      return [problems, made, slot("picked")]`),
    [0, [true, false, true], "person:1"]);

  // ------------------------------------------------ the palette: every command by name
  const PALETTE = `${NAMING}
      const palette = () => document.querySelector("dialog.ui-palette[open]");
      const listed = () => [...palette().querySelectorAll(".ui-palette-item")].map((b) => b.dataset.paletteCommand);
      const type = (text) => { const f = palette().querySelector('input[data-live="palette"]'); f.value = text; f.dispatchEvent(new Event("input", { bubbles: true })); return f; };
      const mac = /Mac|iPhone|iPad/.test(navigator.platform);
      const chord = () => document.dispatchEvent(new KeyboardEvent("keydown", { key: "P", shiftKey: true, metaKey: mac, ctrlKey: !mac, bubbles: true, cancelable: true }));`;
  // ------------------------------------------------ the toolbar: the commands in force that name a group
  await goto("/ui/naming?picked=person:2");
  check("the frame's toolbar holds the commands in force that name a toolbar group: a document's own while it is shown — run from there — before the palette's, which is last; it is in the flow, over nothing; on another document the document's is gone",
    await page(`${NAMING}
      const items = () => [...document.querySelectorAll("#shell .ui-toolbar .ui-toolbar-item")].filter((b) => !b.hidden);
      const keys = () => items().map((b) => b.dataset.key);
      await until(() => pick() && slot("picked") === "person:2" && keys().includes("start-over"));
      const toolbar = document.querySelector("#shell .ui-toolbar");
      const shown = [keys(), items().map((b) => b.textContent), items()[0].title, items()[0].dataset.group];
      const box = (el) => el.getBoundingClientRect();
      const placed = [getComputedStyle(toolbar).position, box(toolbar).bottom <= box(document.querySelector("#article")).top + 1,
                      box(toolbar).left >= box(document.querySelector("#shell .moldable-nav")).right - 1];
      click(items()[0]);
      await until(() => slot("picked") === null);
      const ran = [slot("picked"), keys()];
      click(document.querySelector('#shell .moldable-nav a[href="/ui/schema"]'));
      await until(() => location.pathname === "/ui/schema" && document.querySelector(".ui-schema") && !keys().includes("start-over"));
      const away = [keys(), document.querySelector("#shell .ui-toolbar") === toolbar];
      history.back();
      await until(() => location.pathname === "/ui/naming" && pick() && keys().includes("start-over"));
      return [shown, placed, ran, away, keys()]`),
    [[["start-over", "command-palette"], ["Start Over", "Commands"], "Start over", "naming"], ["static", true, true],
     [null, ["start-over", "command-palette"]], [["command-palette"], true], ["start-over", "command-palette"]]);
  await goto("/ui/naming");
  check("the frame's control opens the palette: the commands of the table in force by what they do, each with its name and its key — the document's own among them, no gadget's; what is typed narrows the list",
    await page(`${PALETTE}
      await until(() => pick());
      const control = document.querySelector("#shell .ui-toolbar [data-key=command-palette]");
      click(control);
      await until(() => palette());
      const all = listed();
      const row = (name) => palette().querySelector('.ui-palette-item[data-palette-command="' + name + '"]');
      const shown = [palette().querySelector(".ui-sheet-title").textContent, row("pick").querySelector(".ui-palette-doc").textContent, row("pick").querySelector(".ui-palette-name").textContent,
                     row("show-home").querySelector(".ui-palette-key").textContent === (mac ? "⇧⌘H" : "Ctrl+Shift+H"),
                     document.activeElement === palette().querySelector('input[data-live="palette"]')];
      const left = ["sheet-accept", "set-slot", "sort-view", "command-palette", "palette-run"].filter((n) => all.includes(n));
      type("pick th");
      await until(() => listed().length === 1);
      const narrowed = listed();
      type("no such command");
      await until(() => palette().querySelector(".ui-palette-none"));
      const none = listed().length;
      type("");
      await until(() => listed().length === all.length);
      click(palette().querySelector(".ui-sheet-cancel"));
      await until(() => !palette());
      return [control.textContent, shown, all.includes("open") && all.includes("inspect") && all.includes("show-ui"), left, narrowed, none, !palette(), !!bar()]`),
    ["Commands", ["Commands", "Pick them", "pick", true, true], true, [], ["pick"], 0, true, false]);
  check("its chord opens it too; Enter runs the first of what was typed, as a key would run it: an object it lacks is then pointed at",
    await page(`${PALETTE}
      chord();
      await until(() => palette());
      const f = type("pick");
      f.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await until(() => bar() && !palette());
      const wanted = bar().querySelector(".ui-accept-prompt").textContent;
      chord();
      await drawn();
      const notOver = !palette();
      click(document.querySelector('.ui-root .ui-view a[data-pobj="person:2"]'));
      await until(() => slot("picked") === "person:2" && !bar());
      return [wanted, notOver, slot("picked")]`),
    ["Pick them: who — a person", true, "person:2"]);
  check("a command chosen from the list is run as any is: a value it lacks is asked for in its sheet; with nothing typed, accepting runs nothing",
    await page(`${PALETTE}
      chord();
      await until(() => palette());
      click(palette().querySelector(".ui-sheet-ok"));
      await until(() => !palette());
      await drawn();
      const nothing = [location.pathname, !!bar(), !!sheet()];
      chord();
      await until(() => palette());
      click(palette().querySelector('.ui-palette-item[data-palette-command="show-ui"] .ui-palette-doc'));
      const asking = await until(() => !palette() && sheet() && sheet().querySelector("input[type=text]") && sheet());
      const title = asking.querySelector(".ui-sheet-title").textContent;
      const field = asking.querySelector("input[type=text]");
      field.value = "schema";
      field.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await until(() => location.pathname === "/ui/schema" && document.querySelector(".ui-schema"));
      return [nothing, title, location.pathname]`),
    [["/ui/naming", false, false], "Show a UI", "/ui/schema"]);
  // (ticket:c033c876) the list walked with the arrow keys, and a chord a browser that keeps the first lets through
  await goto("/ui/naming");
  check("a second chord opens the palette (cmd+/: Firefox keeps the first for itself); no row is selected before anything is typed or an arrow pressed; Down selects the first and then the next, Up from the first goes round to the last — the field keeping the focus; what is typed selects the first it finds; Enter runs the row the arrows left it on, not the first",
    await page(`${PALETTE}
      await until(() => pick());
      document.dispatchEvent(new KeyboardEvent("keydown", { key: "/", metaKey: mac, ctrlKey: !mac, bubbles: true, cancelable: true }));
      await until(() => palette());
      const field = palette().querySelector('input[data-live="palette"]');
      const selected = () => [...palette().querySelectorAll(".ui-palette-item")].findIndex((b) => b.getAttribute("aria-selected") === "true");
      const arrow = (k) => { const ev = new KeyboardEvent("keydown", { key: k, bubbles: true, cancelable: true }); field.dispatchEvent(ev); return ev.defaultPrevented; };
      const n = listed().length;
      const walked = [selected()];
      const prevented = arrow("ArrowDown"); await until(() => selected() === 0); walked.push(selected());
      arrow("ArrowDown"); await until(() => selected() === 1); walked.push(selected());
      arrow("ArrowUp"); await until(() => selected() === 0);
      arrow("ArrowUp"); await until(() => selected() === n - 1); walked.push(selected() === n - 1);
      const one = palette().querySelectorAll('.ui-palette-item[aria-selected="true"]').length;
      const focus = document.activeElement === field;
      // typed: the first of what it finds is selected; then the arrows go on from there
      type("show");
      await until(() => listed().length < n && selected() === 0);
      const found = listed();
      arrow("ArrowDown"); await until(() => selected() === 1);
      const kept = [field.value, document.activeElement === field];
      // … down to the document's own command, which Enter then runs though it is not the first
      type("");
      await until(() => listed().length === n && selected() === -1);
      const at = listed().indexOf("pick");
      for (let i = 0; i <= at; i++) { arrow("ArrowDown"); await until(() => selected() === i); }
      field.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await until(() => bar() && !palette());
      const wanted = bar().querySelector(".ui-accept-prompt").textContent;
      click(bar().querySelector(".ui-accept-cancel"));
      await until(() => !bar());
      return [walked, prevented, one, focus, found.length > 1, kept, at > 0, wanted]`),
    [[-1, 0, 1, true], true, 1, true, true, ["show", true], true, "Pick them: who — a person"]);

  // ------------------- a completing field searches beyond what it holds (ticket:c425d2f6)
  const stars = `{:ui/title "Stars"
 :ui/state {:taken nil}
 :ui/types {:giant {:isa :star}}
 :ui/commands {:take {:doc "Take one" :args [[:what :star]] :do [[:set :taken :what]]}
               :take-giant {:doc "Take a giant" :args [[:what :giant]] :do [[:set :taken :what]]}}
 :ui/layout [:stack [:button {:command [:take] :label "Take…"}] [:button {:command [:take-giant] :label "Giant…"}]
             [:value {:slot :taken :label "taken"}]]}`;
  check("sixty objects of one type are imported, and a document whose commands want one — and one of a type only it declares — is saved",
    await page(`const csv = "id,name\\n" + Array.from({ length: 60 }, (_, i) => (i + 1) + "," + (i === 56 ? "Vega" : "Star " + String(i + 1).padStart(2, "0"))).join("\\n") + "\\n";
      await fetch("/api/import-file?name=stars.csv", { method: "POST", body: csv });
      const said = await (await fetch("/api/import", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ file: "stars.csv", form: { type: "star", id: "id", title: "name", "attr:name": ":star/name" } }) })).json();
      const problems = (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name: "stars", source: ${JSON.stringify(stars)} }) })).json()).problems;
      return [said.type, said.count, problems]`),
    ["star", 60, 0]);
  await goto("/ui/stars");
  const STARS = `const slot = (k) => new URLSearchParams(location.search).get(k);
      const button = (t) => [...document.querySelectorAll(".ui-root .ui-button")].find((b) => b.textContent === t);
      const bar = () => document.querySelector(".ui-root .ui-accept-bar");
      const sheet = () => document.querySelector("dialog.ui-accepting-values[open]");
      const offered = (f) => [...f.list.options].map((o) => o.value);
      const type = (f, text) => { f.value = text; f.dispatchEvent(new Event("input", { bubbles: true })); };
      const enter = (f) => f.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));`;
  check("a strict field of a type with more objects than it is sent with comes with the first fifty and asks the store for those that fit as it is typed: its completions change under it while it keeps the focus and its text, and an answer to what is no longer typed is not drawn",
    await page(`${STARS}
      await until(() => button("Take…"));
      click(button("Take…")); await until(() => bar());
      click(bar().querySelector(".ui-accept-name"));
      const f = await until(() => sheet() && sheet().querySelector('input[data-live="arg-0/value"]'));
      const came = [f.hasAttribute("data-strict"), !!f.dataset.completeQ, offered(f).length, offered(f).includes("star:57"), f.list.options[0].label];
      f.focus();
      type(f, "veg");
      await until(() => offered(f).length === 1);
      const found = [offered(f), f.list.options[0].label, document.activeElement === f, f.value];
      type(f, "star 1");
      await until(() => offered(f)[0] === "star:10");
      const ten = offered(f).slice(0, 2);
      // typed on before the answer comes: only what is typed last is drawn
      type(f, "star 2"); type(f, "star 60");
      await until(() => offered(f).length === 1 && offered(f)[0] === "star:60");
      await drawn();
      const last = offered(f);
      return [came, found, ten, last]`),
    [[true, true, 50, false, "Star 01"], [["star:57"], "Vega", true, "veg"], ["star:10", "star:11"], ["star:60"]]);
  check("what a field asked the store for is aborted when it is typed in again before the answer (ticket:078c3b07): the request for the text before ends, and what is offered is for the text that stands",
    await page(`${STARS}
      const f = sheet().querySelector('input[data-live="arg-0/value"]');
      const n0 = __e2eNet().aborted.length; const real = window.fetch; let held = 0;
      window.fetch = (u, o) => (String(u).includes("fn=options") && held++ === 0 ? new Promise((r) => setTimeout(r, 400)).then(() => real(u, o)) : real(u, o));
      type(f, "star 1");
      await until(() => held === 1);
      type(f, "veg");
      await drawn();
      window.fetch = real;
      const gone = __e2eNet().aborted.slice(n0);
      return [gone.length, gone.every((u) => u.includes("fn=options")), offered(f), f.value]`),
    [1, true, ["star:57"], "veg"]);
  check("what is typed is settled by the store among all of them: a name only one has — though it was never sent — becomes its object; what is not one of them is refused, the sheet staying; a ref never sent is accepted",
    await page(`${STARS}
      const f = sheet().querySelector('input[data-live="arg-0/value"]');
      f.value = "Star"; enter(f);
      await until(() => f.getAttribute("aria-invalid") === "true");
      const part = [!!sheet(), sheet().querySelector(".ui-pointer-doc").textContent];
      f.value = "nothing at all"; enter(f);
      await drawn();
      const none = [!!sheet(), f.getAttribute("aria-invalid")];
      f.value = "vega"; enter(f);
      await until(() => slot("taken") === "star:57" && !bar() && !sheet());
      const named = slot("taken");
      click(button("Take…")); await until(() => bar());
      click(bar().querySelector(".ui-accept-name"));
      const g = await until(() => sheet() && sheet().querySelector('input[data-live="arg-0/value"]'));
      g.value = "star:58"; enter(g);
      await until(() => slot("taken") === "star:58" && !bar());
      return [part, none, named, slot("taken")]`),
    [[true, "“Star” is not one of the choices"], [true, "true"], "star:57", "star:58"]);
  check("an argument of a type only the document declares is asked for by the view that accepts its supertype: the sheet is told the document",
    await page(`${STARS}
      const view = '{:ui/title "A star" :ui/view {:accepts {:type :star} :value :picked :props {:label {:type :string}}} :ui/state {:label nil} :ui/sources {:stars {:query [:find ?s :where [?s :object/type "star"]]} :picked {:from :chosen :relation :value}} :ui/layout [:menu {:as :chosen :source :stars :label [:state :label]}]}';
      const problems = (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name: "view:a-star", source: view }) })).json()).problems;
      click(button("Giant…")); await until(() => bar());
      click(bar().querySelector(".ui-accept-name"));
      // (the view's menu is over more than a menu is sent with: a field that completes
      // among them and accepts nothing else, sent the first fifty — ticket 6a2d885c)
      const menu = await until(() => sheet() && sheet().querySelector('input[data-live="arg-0.chosen/value"]'));
      const made = [!!menu, menu.hasAttribute("data-strict"), !!menu.dataset.completeQ, menu.list.options.length, !sheet().querySelector("select")];
      menu.value = "vega";
      click(sheet().querySelector(".ui-sheet-ok"));
      await until(() => slot("taken") === "star:57" && !bar());
      return [problems, made, slot("taken")]`),
    [0, [true, true, true, 50, true], "star:57"]);

  // ------------------- a drawing says when it is done: the promise of it (ticket:3d310ca7)
  await goto("/ui/naming");
  const DRAWN = `${NAMING}
      const shown = () => { const a = document.querySelector('.ui-root .ui-value[data-slot="picked"] a[data-pobj]'); return a ? a.dataset.pobj : null; };`;
  check("the page gives a promise of the drawing in flight: nothing in flight, it is resolved; a command issued, it resolves when the state it left is on the page — the slot in the address and the value drawn again, with nothing asked twice",
    await page(`${DRAWN}
      await until(() => pick());
      await window.moldable.drawn();
      let before = "pending";
      Promise.race([window.moldable.drawn(), Promise.resolve("at once")]).then((v) => { before = v === "at once" ? "pending" : "resolved"; });
      await null; await null;
      window.uiRunCommand(["pick", "person:1"]);
      let during = "pending";
      const flying = window.moldable.drawn();
      Promise.race([flying, new Promise((r) => setTimeout(() => r("later"), 0))]).then((v) => { during = v === "later" ? "pending" : "resolved"; });
      const out = await flying;
      return [before, during, slot("picked"), shown(), out.superseded]`),
    ["resolved", "pending", "person:1", "person:1", 0]);
  check("a command that stops to ask the person for something is not in flight while it waits: the promise resolves with the line that asks on the page, and again — after what is pointed at — with the answer drawn",
    await page(`${DRAWN}
      click(pick());
      await drawn();
      const asking = [!!bar(), slot("picked")];
      click(document.querySelector('.ui-root .ui-view a[data-pobj="person:2"]'));
      await drawn();
      return [asking, !!bar(), slot("picked"), shown()]`),
    [[true, "person:1"], false, "person:2", "person:2"]);
  check("a drawing superseded does not leave its promise unanswered: two commands issued together, the promise resolves once, with the last one's state drawn, and says one drawing was superseded",
    await page(`${DRAWN}
      window.uiRunCommand(["pick", "person:1"]); window.uiRunCommand(["start-over"]);
      const out = await drawn();
      return [out && out.superseded, slot("picked"), shown()]`),
    [1, null, null]);

  // ------------------- a request superseded is aborted (ticket:078c3b07)
  check("a drawing asked for while another is on its way ends that one's request: it is aborted — not answered and dropped — and the last one's state is what is drawn",
    await page(`${DRAWN}
      const n0 = __e2eNet().aborted.length;
      window.uiRunCommand(["pick", "person:1"]); window.uiRunCommand(["pick", "person:2"]);
      const out = await drawn();
      const gone = __e2eNet().aborted.slice(n0);
      return [gone.length, gone.every((u) => u.includes("/api/ui-records")), slot("picked"), shown(), out.superseded]`),
    [1, true, "person:2", "person:2", 1]);

  // ------------------------- the history of presentations: what was last pointed at
  await goto("/ui/naming");
  check("an object wanted is offered the last pointed at that fits: none before anything was pointed at; then the one a gesture was last made on, by what it was called — taken by its button or by Enter, never unasked",
    await page(`${PALETTE}
      const person = (n) => document.querySelector('.ui-root .ui-view a[data-pobj="person:' + n + '"]');
      const offer = () => bar().querySelector(".ui-accept-default");
      await until(() => pick() && person(1));
      click(pick());
      await until(() => bar());
      const first = [!!offer(), [...bar().querySelectorAll("button")].map((b) => b.textContent)];
      click(person(1));
      await until(() => slot("picked") === "person:1" && !bar());
      click(pick());
      await until(() => bar());
      const answered = offer() && offer().textContent;
      click(bar().querySelector(".ui-accept-cancel"));
      await until(() => !bar());
      person(2).dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, button: 0, altKey: true }));
      const described = await until(() => document.querySelector("dialog.ui-describing[open]"));
      click(described.querySelector(".ui-sheet-cancel"));
      await until(() => !document.querySelector("dialog.ui-describing[open]"));
      click(pick());
      await until(() => bar());
      const pointed = [offer().textContent, slot("picked")];
      await drawn();
      const unasked = [!!bar(), slot("picked")];
      document.dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await until(() => slot("picked") === "person:2" && !bar());
      const byEnter = slot("picked");
      click(pick());
      await until(() => bar());
      click(person(1));
      await until(() => slot("picked") === "person:1" && !bar());
      chord();
      await until(() => palette());
      type("pick").dispatchEvent(new KeyboardEvent("keydown", { key: "Enter", bubbles: true, cancelable: true }));
      await until(() => bar() && !palette());
      const fromPalette = offer().textContent;
      click(person(2));
      await until(() => slot("picked") === "person:2" && !bar());
      click(pick());
      await until(() => bar());
      const again = offer().textContent;
      click(offer());
      await until(() => !bar());
      return [first, answered, pointed, unasked, byEnter, fromPalette, again, slot("picked")]`),
    [[false, ["name it…", "cancel"]], "use Ada Lovelace", ["use Grace Hopper", "person:1"], [true, "person:1"], "person:2",
     "use Ada Lovelace", "use Grace Hopper", "person:2"]);

  // ------------------------------- a value edited in place, through the view that edits its kind
  const rowsEditor = `{:ui/title "Rows"
 :ui/view {:edits "rows" :value :edited :props {:value {:type :string}}}
 :ui/state {:value nil}
 :ui/sources {:edited {:from :table :relation :value}}
 :ui/layout [:grid {:as :table :rows [:state :value] :columns ["a" "b"]}]}`;
  const editing = `{:ui/title "Editing"
 :ui/state {:rows "=[[\\"x\\" \\"y\\"]]" :word "=hello"}
 :ui/layout [:stack
             [:edit {:is "rows" :value [:state :rows] :command [:set-slot :rows] :label "Rows"}]
             [:edit {:value [:state :word] :command [:set-slot :word] :label "Word"}]
             [:value {:slot :word :label "word"}]]}`;
  check("a view that edits a kind of value and a document that edits a slot's value in place are saved",
    await page(`const save = async (name, source) => (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name, source }) })).json()).problems;
      return [await save("view:rows-editor", ${JSON.stringify(rowsEditor)}), await save("editing", ${JSON.stringify(editing)})]`),
    [0, 0]);
  await goto("/ui/editing");
  check("a value edited in place: the slot's value shown in the view found for its kind (a field where none is said); a change there runs the command with the new value, and the UI is drawn again from the slot — the field kept, a row added kept once",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const edits = () => $$(".ui-root .ui-edit");
      await until(() => edits().length === 2);
      const [rows, word] = edits();
      const shown = [!!rows.querySelector(".ui-grid"), rows.querySelector(".ui-grid-value").value, word.querySelector("input").value,
                     rows.dataset.editLive === rows.querySelector(".ui-grid-value").dataset.live];
      const field = word.querySelector("input");
      field.focus();
      field.value = "goodbye";
      field.dispatchEvent(new Event("change", { bubbles: true }));
      await until(() => slot("word") === "=goodbye"); await idle();
      const typed = [slot("word"), document.querySelector('.ui-root .ui-value[data-slot="word"]').textContent.includes("goodbye"),
                     edits()[1].querySelector("input") === field];
      const cell = edits()[0].querySelector("tbody td input");
      cell.value = "z";
      cell.dispatchEvent(new Event("change", { bubbles: true }));
      await until(() => slot("rows") === '=[["z" "y"]]');
      const celled = slot("rows");
      click(edits()[0].querySelector("[data-grid-add]"));
      await until(() => edits()[0].querySelectorAll("tbody tr").length === 2);
      const added = edits()[0].querySelectorAll("tbody tr")[1].querySelector("td input");
      added.value = "w";
      added.dispatchEvent(new Event("change", { bubbles: true }));
      await until(() => slot("rows") === '=[["z" "y"] ["w"]]');
      await drawn();
      return [shown, typed, celled, slot("rows"), edits()[0].querySelectorAll("tbody tr").length,
              $$("tbody td input", edits()[0]).map((i) => i.value)]`),
    [[true, '[["x" "y"]]', "hello", true], ["=goodbye", true, true], '=[["z" "y"]]', '=[["z" "y"] ["w"]]', 2, ["z", "y", "w", ""]]);

  // ------------- a value read from a source edited where it stands; the editors by role;
  // ------------- a menu of more than a menu holds; the sheet that follows what is typed
  const held = `{:ui/title "Held"
 :ui/state {:who nil :star nil}
 :ui/sources {:name  {:query [:find ?n :where [?e :object/id "person:1"] [?e :person/nick ?n]]}
              :note  {:query [:find ?n :where [?e :object/id "person:1"] [?e :person/note ?n]]}
              :stars {:query [:find ?s :where [?s :object/type "star"]]}}
 :ui/layout [:stack
             [:edit {:current :name :command [:change "person:1" ":person/nick"] :label "Name"}]
             [:edit {:is "text" :current :note :command [:change "person:1" ":person/note"] :label "Note"}]
             [:edit {:is "ref" :value [:state :who] :command [:set-slot :who] :label "Who"}]
             [:menu {:source :stars :command [:set-slot :star] :label "Star"}]
             [:button {:command [:change "person:1"] :label "Change…"}]]}`;
  check("attributes a view may change are declared, and a document that edits them where they stand is saved",
    await page(`const post = async (path, body) => (await fetch(path, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(body) }));
      const set = async (m) => (await post("/api/schema", { set: m })).status;
      // (attributes of their own, asserted as facts: what an import brought in is the import's)
      return [await set({ ident: ":person/nick", writable: true }), await set({ ident: ":person/note", writable: true }),
              await set({ ident: ":person/friend", kind: "ref", writable: true }),
              (await post("/api/facts", { assert: { ref: "person:1", attr: ":person/nick", value: "Ada Lovelace" } })).status,
              (await (await post("/api/ui-save", { name: "held", source: ${JSON.stringify(held)} })).json()).problems]`),
    [200, 200, 200, 200, 0]);
  await goto("/ui/held");
  const HELD = `const slot = (k) => new URLSearchParams(location.search).get(k);
      const edits = () => $$(".ui-root .ui-edit");
      const holds = async (attr) => (await (await fetch("/api/graph?fn=q&args=" + encodeURIComponent(JSON.stringify(['[:find ?v . :where [?e :object/id "person:1"] [?e ' + attr + ' ?v]]'])))).json()).result;
      const from = (edit) => JSON.parse(edit.dataset.editCommand).at(-1).value;
      const change = (el, text) => { el.value = text; el.dispatchEvent(new Event("change", { bubbles: true })); };
      const sheet = () => document.querySelector("dialog.ui-accepting-values[open]");
      const arg = (i) => sheet() && sheet().querySelector('[data-live="arg-' + i + '/value"]');`;
  check("an attribute of an object is edited where it stands: the view shows what the query holds, and a change there runs the command from that value to the new one — the graph holds it, and the UI drawn again is changed from the new value; one that holds nothing is changed from nothing, in the view that edits prose",
    await page(`${HELD}
      await until(() => edits().length === 3);
      const [name, note] = edits();
      const came = [name.querySelector("input").value, from(name), note.querySelector("textarea").value, from(note), JSON.parse(name.dataset.editCommand).slice(0, 3)];
      change(name.querySelector("input"), "Ada King");
      await until(async () => (await holds(":person/nick")) === "Ada King");
      await until(() => from(edits()[0]) === "Ada King");
      const named = [await holds(":person/nick"), from(edits()[0]), edits()[0].querySelector("input").value];
      change(note.querySelector("textarea"), "wrote the first program");
      await until(async () => (await holds(":person/note")) === "wrote the first program");
      await until(() => from(edits()[1]) === "wrote the first program");
      return [came, named, await holds(":person/note"), edits()[1].querySelector("textarea").value]`),
    [["Ada Lovelace", "Ada Lovelace", "", "", ["change", "person:1", ":person/nick"]], ["Ada King", "Ada King", "Ada King"],
     "wrote the first program", "wrote the first program"]);
  check("an object is chosen in the view that edits a ref: a field that completes among every object and accepts nothing else — what names none runs nothing and is marked; what one is called becomes its ref, and the command is run with that",
    await page(`${HELD}
      const who = edits()[2].querySelector("input");
      const came = [who.hasAttribute("data-strict"), !!who.list];
      change(who, "nobody at all");
      await until(() => who.getAttribute("aria-invalid") === "true");
      const refused = [slot("who"), who.getAttribute("aria-invalid")];
      change(edits()[2].querySelector("input"), "vega");
      await until(() => slot("who") === "=star:57");
      return [came, refused, slot("who"), edits()[2].querySelector("input").value]`),
    [[true, true], [null, "true"], "=star:57", "star:57"]);
  check("a menu over more than a menu is sent with is a field that is searched, not a select of every row: it comes with the first fifty, and its command is run with the choice what was typed names — one never sent — and with nothing where it names none",
    await page(`${HELD}
      const menu = () => document.querySelector(".ui-root input[data-choice-command]");
      const came = [!document.querySelector(".ui-root select"), menu().list.options.length, !!menu().dataset.completeQ, menu().hasAttribute("data-strict")];
      change(menu(), "no such star");
      await until(() => menu().getAttribute("aria-invalid") === "true");
      const refused = slot("star");
      change(menu(), "Vega");
      await until(() => slot("star") === "star:57");
      return [came, refused, slot("star")]`),
    [[true, 50, true, true], null, "star:57"]);
  check("the sheet that asks for a change follows the attribute typed in it: its new value begins on what the object holds, the attribute's field kept as it is; an attribute that holds another object is asked for in the view that chooses one; accepted while it has not followed, it is made again and stays; then the change is made",
    await page(`${HELD}
      const button = [...document.querySelectorAll(".ui-root .ui-button")].find((b) => b.textContent === "Change…");
      click(button);
      await until(() => arg(3));
      const attribute = arg(1);
      const came = [arg(0).value, attribute.value, arg(3).value, arg(3).tagName, attribute.hasAttribute("data-decides"), arg(3).hasAttribute("data-decides")];
      attribute.focus();
      change(attribute, ":person/nick");
      await until(() => arg(3).value === "Ada King");
      const followed = [arg(3).value, arg(1) === attribute, attribute.value, !!sheet()];
      change(attribute, ":person/friend");
      await until(() => arg(3).hasAttribute("data-strict"));
      const chooser = [arg(3).hasAttribute("data-strict"), !!arg(3).list, arg(1) === attribute];
      attribute.value = ":person/nick";
      click(sheet().querySelector(".ui-sheet-ok"));
      await until(() => !arg(3).hasAttribute("data-strict") && arg(3).value === "Ada King");
      const stayed = [!!sheet(), arg(3).value, sheet().querySelector(".ui-pointer-doc").textContent];
      arg(2).value = "Ada King";
      arg(3).value = "Ada Lovelace";
      click(sheet().querySelector(".ui-sheet-ok"));
      await until(async () => !sheet() && (await holds(":person/nick")) === "Ada Lovelace");
      return [came, followed, chooser, stayed, await holds(":person/nick")]`),
    [["person:1", "", "", "INPUT", true, false], ["Ada King", true, ":person/nick", true], [true, true, true],
     [true, "Ada King", "asked again by what was typed: accept it once more"], "Ada Lovelace"]);

  // ticket:c9519085 — an inspector works out only the view it shows; the page draws another
  // from its data when its tab is chosen (co.fwoar.moldable.local)
  await page(`await fetch("/api/facts", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ assert: { ref: "person:1", attr: ":object/text", value: "# Ada\\n\\nAn *analyst*." } }) });`);
  await goto("/ui/inspect?path=person%3A1");
  check("an inspector's other view is drawn in the page from its data when its tab is chosen: one request for the data, no new address, no history entry, the drawing the server would have made",
    await page(`const pane = await until(() => document.querySelector(".ui-columns .ui-pane .ui-tabs") && document.querySelector(".ui-columns .ui-pane"));
      const panels = () => $$(".ui-tab-panel", pane).map((p) => p.dataset.tab + (p.dataset.pending ? "?" : "") + (p.hidden ? "" : "*"));
      const before = panels();
      const href = location.href, entries = history.length;
      const answers = []; const realFetch = window.fetch;
      window.fetch = async (u, o) => { const r = await realFetch(u, o); if (String(u).includes("ui-view")) answers.push(Object.keys(await r.clone().json()).sort()); return r; };
      click($$('[role="tab"]', pane).find((t) => t.textContent === "Facts"));
      const panel = pane.querySelector(".ui-tab-panel[data-tab=object-facts]");
      await until(() => !panel.dataset.pending && panel.querySelector(".ui-facts .ui-form"));
      window.fetch = realFetch;
      const state = { path: "person:1" };
      const server = await (await fetch("/api/ui-view", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name: "inspect", state, object: "person:1", view: "object-facts", draw: true }) })).json();
      const rows = (root) => $$(".ui-facts tbody tr", root).map((r) => r.children[0].textContent);
      const drawn = document.createElement("div"); drawn.innerHTML = server.html;
      return [before, panels(), location.href === href, history.length === entries, answers.length, answers[0].includes("answers") && !answers[0].includes("html"),
              JSON.stringify(rows(panel)) === JSON.stringify(rows(drawn)), rows(panel).includes(":object/text"), !!panel.querySelector("a.ui-design-link")]`),
    [["object-text*", "person-elder?", "person-hail?", "object-facts?"], ["object-text", "person-elder?", "person-hail?", "object-facts*"], true, true, 1, true, true, true, true]);
  check("a view drawn in the page keeps its data between drawings of the UI (ticket:9a8e6616): drawn again over the same graph, or its tab chosen again, it is drawn from what is kept and nothing is asked; a fact written, the next drawing asks for it again",
    await page(`const pane = () => document.querySelector(".ui-columns .ui-pane");
      const panel = () => $$(".ui-tab-panel", pane()).find((p) => p.dataset.tab === "object-facts");
      const tab = (t) => $$(".ui-tabs [data-tab]", pane()).find((b) => b.dataset.tab === t);
      const facts = () => !panel().hidden && !panel().dataset.pending && !!panel().querySelector(".ui-facts .ui-form");
      const asked = []; const real = window.fetch;
      window.fetch = (u, o) => { if (String(u).includes("/api/ui-view")) asked.push(String(u)); return real(u, o); };
      const was = facts();
      window.uiRunCommand(["set-slot", "path", "person:1"]);
      await drawn(); await idle();
      const redrawn = [asked.length, facts()];
      click(tab("object-text")); click(tab("object-facts"));
      await idle();
      const chosen = [asked.length, facts()];
      await real("/api/facts", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ assert: { ref: "person:1", attr: ":person/nick", value: "Countess" } }) });
      window.uiRunCommand(["set-slot", "path", "person:1"]);
      await drawn();
      await until(() => asked.length === 1 && facts() && panel().textContent.includes("Countess"));
      window.fetch = real;
      return [was, redrawn, chosen, asked.length, panel().textContent.includes("Countess")]`),
    [true, [0, true], [0, true], 1, true]);
  check("a panel asked for again before its view came ends the first request (ticket:078c3b07): the UI drawn again over another graph while a tab's view is on its way, that request is aborted and the view is drawn once, of what shows now",
    await page(`const pane = () => document.querySelector(".ui-columns .ui-pane");
      const panel = () => $$(".ui-tab-panel", pane()).find((p) => p.dataset.tab === "person-hail");
      const n0 = __e2eNet().aborted.length; const real = window.fetch; let held = 0;
      window.fetch = (u, o) => (String(u).includes("/api/ui-view") && held++ === 0 ? new Promise((r) => setTimeout(r, 400)).then(() => real(u, o)) : real(u, o));
      click($$(".ui-tabs [data-tab]", pane()).find((b) => b.dataset.tab === "person-hail"));
      await until(() => held === 1);
      // (another graph: what the view read may be another; over the same it is kept, ticket:9a8e6616)
      await real("/api/facts", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ assert: { ref: "person:2", attr: ":person/nick", value: "Bab" } }) });
      window.uiRunCommand(["set-slot", "path", "person:1"]);
      await drawn();
      window.fetch = real;
      const gone = __e2eNet().aborted.slice(n0).filter((u) => u.includes("/api/ui-view"));
      return [gone.length, held, !panel().hidden, !panel().dataset.pending, !panel().querySelector(".ui-waiting")]`),
    [1, 2, true, true, true]);
  // what a view drew of an object is, all of it, a presentation of the object
  // (ticket:69c71ea7): the view here has nothing in it but words
  const line = `{:ui/title "Line" :ui/view {:presents :person} :ui/state {:object "person:1"}
 :ui/layout [:stack [:text "a line about them"]]}`;
  const regions = `{:ui/title "Regions"
 :ui/state {:shown "person:1" :picked nil :met nil}
 :ui/sources {:people {:query [:find ?p ?b :where [?p :person/born ?b]]}}
 :ui/commands {:pick {:doc "Pick them" :args [[:who :person]] :do [[:set :picked :who]]}
               :meet {:doc "Introduce them" :args [[:who :person] [:whom :person]] :do [[:set :met :whom]]}}
 :ui/translators [{:from :person :gesture :menu :command [:pick :object]}
                  {:from :person :gesture :drop :onto :person :command [:meet :object :target]}]
 :ui/layout [:stack [:table {:source :people}] [:object-view {:object [:state :shown] :view "person-line"}]
             [:button {:command [:pick] :label "Pick one"}]]}`;
  check("a view is a presentation of its object: its menu, a drop on it and the answer to a command are the object's, and a plain click does nothing",
    await page(`const save = async (name, source) => (await (await fetch("/api/ui-save", { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify({ name, source }) })).json()).problems;
      return [await save("view:person-line", ${JSON.stringify(line)}), await save("regions", ${JSON.stringify(regions)})]`), [0, 0]);
  await goto("/ui/regions");
  check("… by its region, where nothing inside it answers",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const region = () => document.querySelector(".ui-root [data-presents]");
      const words = () => [...region().querySelectorAll("p")].find((p) => p.textContent === "a line about them");
      await until(() => region() && words());
      click(words());
      await new Promise((done) => setTimeout(done, 150));
      const plain = [slot("picked"), slot("met"), region().classList.contains("ui-sensitive")];
      words().dispatchEvent(new MouseEvent("contextmenu", { bubbles: true, cancelable: true, button: 2, clientX: 40, clientY: 40 }));
      const menu = await until(() => document.querySelector(".ui-menu"));
      const pick = menu && [...menu.querySelectorAll("button")].find((b) => b.textContent.startsWith("Pick them"));
      if (pick) click(pick);
      await until(() => slot("picked"));
      const chosen = slot("picked");
      const other = await until(() => document.querySelector('.ui-root a[data-pobj="person:2"]'));
      const data = new DataTransfer();
      const drag = (el, type) => el.dispatchEvent(new DragEvent(type, { bubbles: true, cancelable: true, dataTransfer: data }));
      drag(other, "dragstart"); drag(words(), "dragover"); drag(words(), "drop"); drag(other, "dragend");
      await until(() => slot("met"));
      return [plain, chosen, slot("met")]`),
    [[null, null, false], "person:1", "person:1"]);
  await goto("/ui/regions");
  check("… and while a command asks for such an object, the region is marked and a click on it answers",
    await page(`const slot = (k) => new URLSearchParams(location.search).get(k);
      const button = await until(() => [...document.querySelectorAll(".ui-root button.ui-button")].find((b) => b.textContent === "Pick one"));
      click(button);
      const region = await until(() => document.querySelector(".ui-root [data-presents].ui-acceptable"));
      click(region.querySelector("p"));
      await until(() => slot("picked"));
      return slot("picked")`), "person:1");
  // a source followed (:follow, co.fwoar.moldable.progress): the application's own server
  // streams it (POST /api/follow, co.fwoar.moldable.follow), so a fact asserted while the
  // UI is shown is drawn in place; where the stream is refused, the view says it is not followed
  const chores = `{:ui/title "Chores" :ui/state {:kind "chore"}
 :ui/sources {:chores {:query [:find ?t :in $ ?k :where [?e :object/type ?k] [?e :object/title ?t]] :inputs [[:state :kind]] :follow true}}
 :ui/layout [:stack [:table {:source :chores :title "Chores"}]]}`;
  check("a followed source is saved in a UI of the project's own",
    await page(`const post = (u, b) => fetch(u, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(b) });
      await post("/api/facts", { assert: { ref: "chore:1", attr: ":object/type", value: "chore" } });
      await post("/api/facts", { assert: { ref: "chore:1", attr: ":object/title", value: "sweep" } });
      return (await (await post("/api/ui-save", { name: "chores", source: ${JSON.stringify(chores)} })).json()).problems`), 0);
  await goto("/ui/chores");
  check("the library's own app follows it: a fact asserted while it is shown is drawn in the same view, and nothing else is drawn again",
    await page(`const fig = await until(() => document.querySelector(".ui-root [data-view=table][data-follow]"));
      const titles = () => [...fig.querySelectorAll("tbody tr")].map((r) => r.textContent.trim()).sort();
      const heading = fig.querySelector(".ui-view-head");
      await until(() => titles().includes("sweep"));
      const post = (u, b) => fetch(u, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(b) });
      await post("/api/facts", { assert: { ref: "chore:2", attr: ":object/type", value: "chore" } });
      await post("/api/facts", { assert: { ref: "chore:2", attr: ":object/title", value: "dust" } });
      const came = await until(() => titles().includes("dust"));
      return [!!came, titles(), fig === document.querySelector(".ui-root [data-view=table][data-follow]"), heading === fig.querySelector(".ui-view-head"),
              !fig.querySelector(".ui-follow-off")]`),
    [true, ["dust", "sweep"], true, true, true]);
  check("a host with no stream of a followed source: the view stays as it was drawn and says it is not followed",
    await page(`const real = window.fetch;
      window.fetch = (u, o) => (String(u).includes("/api/follow") ? Promise.resolve(new Response("{}", { status: 404 })) : real(u, o));
      window.uiRunCommand(["set-slot", "kind", "errand"]);
      await drawn(); await idle();
      const note = await until(() => document.querySelector(".ui-root [data-view=table][data-follow] .ui-follow-off"));
      window.fetch = real;
      return [!!note, note && /^not followed: this server does not keep it current/.test(note.textContent),
              !!document.querySelector(".ui-root [data-view=table][data-follow-off]")]`),
    [true, true, true]);
  // the stream lost before it opened is opened again, after a wait that grows (full
  // jitter: co.fwoar.moldable.progress/stream-lost, facts#8fc2b25f); one refused is not.
  // (the page's fetch is stubbed before its script runs, so its first opening is the
  // one that fails)
  const stubFollow = async (answers) => (await send("Page.addScriptToEvaluateOnNewDocument", { source: `(() => {
      const answers = ${answers}, real = window.fetch;
      window.__followTries = 0;
      window.fetch = (u, o) => {
        if (new URL(String(u), location.href).pathname !== "/api/follow") return real(u, o);
        const a = answers[window.__followTries++];
        return a === "lost" ? Promise.reject(new TypeError("Failed to fetch"))
          : a ? Promise.resolve(new Response("{}", { status: a })) : real(u, o);
      };
    })()` })).result.identifier;
  const unstub = (identifier) => send("Page.removeScriptToEvaluateOnNewDocument", { identifier });
  let stub = await stubFollow(`["lost", 503]`);
  await goto("/ui/chores");
  check("a stream lost before it opened, then answered 503, is opened again, and the view follows: a fact asserted then is drawn, and nothing says it is not followed",
    await page(`const fig = await until(() => document.querySelector(".ui-root [data-view=table][data-follow]"));
      const titles = () => [...fig.querySelectorAll("tbody tr")].map((r) => r.textContent.trim()).sort();
      const tried = await until(() => window.__followTries >= 3 && window.__followTries);
      await idle();
      const post = (u, b) => fetch(u, { method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(b) });
      await post("/api/facts", { assert: { ref: "chore:3", attr: ":object/type", value: "chore" } });
      await post("/api/facts", { assert: { ref: "chore:3", attr: ":object/title", value: "mop" } });
      const came = await until(() => titles().includes("mop"));
      return [tried, !!came, !document.querySelector(".ui-root .ui-follow-off"), !document.querySelector(".ui-root [data-follow-off]")]`),
    [3, true, true, true]);
  await unstub(stub);
  stub = await stubFollow(`[403]`);
  await goto("/ui/chores");
  check("a stream refused as it is opened (403) is not opened again: the view says it is not followed, and why",
    await page(`const note = await until(() => document.querySelector(".ui-root [data-view=table][data-follow] .ui-follow-off"));
      await new Promise((r) => setTimeout(r, 2500));
      return [!!note, note && note.textContent, window.__followTries]`),
    [true, "not followed: server returned 403 — what is shown is as it was drawn", 1]);
  await unstub(stub);
} catch (e) {
  failed++;
  stopped = e.unanswered ? 3 : 1;
  console.log(`FAIL - the run stopped: ${e.message}${waitsRunOut().map((w) => `\n         a wait before it ran out — ${w}`).join("")}`);
} finally {
  console.log(`\n${passed}/${passed + failed} checks passed`);
  await close();
}
// (3: the browser gave no answer — test/run-browser.sh then keeps the server's log)
process.exit(stopped === 3 ? 3 : failed ? 1 : 0);
