// The framework running by itself, exercised in headless Chrome (see test/run-browser.sh):
//   node test/browser.mjs http://127.0.0.1:PORT
// No dependencies: Chrome's DevTools protocol over node's own WebSocket.
import { spawn } from "node:child_process";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const base = process.argv[2];
const chromePath = process.env.CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
const profile = mkdtempSync(join(tmpdir(), "moldable-e2e-"));
const port = 9300 + Math.floor(Math.random() * 500);
const chrome = spawn(chromePath, ["--headless=new", "--disable-gpu", `--remote-debugging-port=${port}`,
  "--window-size=1400,1000", `--user-data-dir=${profile}`, "about:blank"], { stdio: "ignore" });
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
let target;
for (let i = 0; i < 75 && !target; i++) {
  await sleep(200);
  try { target = (await (await fetch(`http://127.0.0.1:${port}/json`)).json()).find((t) => t.type === "page"); } catch { /* not up yet */ }
}
if (!target) { console.error(`could not start Chrome at ${chromePath} (set CHROME)`); process.exit(2); }
const ws = new WebSocket(target.webSocketDebuggerUrl);
await new Promise((r) => (ws.onopen = r));
let seq = 0;
const pending = new Map();
ws.onmessage = (m) => { const d = JSON.parse(m.data); if (d.id && pending.has(d.id)) { pending.get(d.id)(d); pending.delete(d.id); } };
const send = (method, params = {}) => new Promise((r) => { pending.set(++seq, r); ws.send(JSON.stringify({ id: seq, method, params })); });
await send("Page.enable");
await send("Runtime.enable");

const PRELUDE = `
  const wait = (ms) => new Promise((r) => setTimeout(r, ms));
  const $$ = (sel, root = document) => [...root.querySelectorAll(sel)];
  const click = (el) => el.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, button: 0 }));
  const until = async (f, ms = 12000) => { const t = Date.now(); for (;;) { try { const v = await f(); if (v) return v; } catch {} if (Date.now() - t > ms) return null; await wait(60); } };
`;
async function goto(path) {
  await send("Page.navigate", { url: base + path });
  await sleep(300);
  await page(`return until(() => document.readyState === "complete" && document.querySelector("#article").children.length > 0)`);
}
async function page(body) {
  const r = await send("Runtime.evaluate", { expression: `(async () => { ${PRELUDE} ${body} })()`, awaitPromise: true, returnByValue: true });
  if (r.result?.exceptionDetails) throw new Error(r.result.exceptionDetails.exception?.description || "page error");
  return r.result?.result?.value;
}

let passed = 0, failed = 0;
function check(name, got, want) {
  const ok = JSON.stringify(got) === JSON.stringify(want);
  if (ok) { passed++; console.log(`ok   - ${name}`); }
  else { failed++; console.log(`FAIL - ${name}\n         got  ${JSON.stringify(got)}\n         want ${JSON.stringify(want)}`); }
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

  await goto("/ui/facts?object=%3Dperson%3A1");
  check("a fact is asserted about an object in the page, and retracted",
    await page(`const form = await until(() => document.querySelector(".ui-facts .ui-form"));
      const before = [...document.querySelectorAll(".ui-facts tbody tr")].map((r) => r.children[0].textContent).sort();
      form.querySelector('[data-field="attr"]').value = ":person/nickname";
      form.querySelector('[data-field="value"]').value = "Countess";
      click(form.querySelector("[data-form-command]"));
      const row = () => [...document.querySelectorAll(".ui-facts tbody tr")].find((r) => r.children[0].textContent === ":person/nickname");
      const added = await until(() => row() && row().children[1].textContent);
      click(row().querySelector("[data-command]"));
      const gone = await until(() => !row());
      return [before.includes(":person/born"), added, !!gone]`),
    [true, "Countess", true]);
} finally {
  console.log(`\n${passed}/${passed + failed} checks passed`);
  ws.close();
  chrome.kill();
  await sleep(300); // Chrome is still writing its profile as it goes
  try { rmSync(profile, { recursive: true, force: true }); } catch { /* left for the system to clear */ }
}
process.exit(failed ? 1 : 0);
