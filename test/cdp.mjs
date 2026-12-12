// What the browser tests stand on (test/browser.mjs here; the wiki's test/ui/e2e.mjs):
// headless Chrome driven over its DevTools protocol, by node's own WebSocket — no
// dependencies.
//
// Every wait has a bound, and a wait that runs out says where it was. Nothing here
// can wait for ever: a command to the browser is answered within `bound` or the run
// stops, naming the line of the test that was waiting, what the page was asking the
// server for, and what the page last said in its console. (A run once stood still for
// 25 minutes and nothing could be learnt from it.)
//
//   E2E_BOUND   seconds one command to the browser may take (default 300)
//   E2E_UNTIL   seconds a wait on a condition in the page lasts at least (default 60)
//   E2E_TIMES   "1": say at the end how long each part of the test took
//   E2E_SLOW    make the machine slow on purpose, to find the waits that only pass on a
//               quick one: "cpu=4" (the page's own work four times slower),
//               "latency=400" (every answer from the server 400 ms late), or both
//               ("cpu=4,latency=400"). A wait on a condition passes however slow; a wait
//               on a time does not.
//
// A wait on what the page itself is doing is a wait on its promise (`drawn` in the page:
// window.moldable.drawn, resolved when the command issued and the drawing it asked for
// are done): one event, awaited, where nothing need be asked twice.
// A wait on a condition (`until` in the page) is not a wait of that length: it ends
// when the condition holds. Its bound only turns "never" into a failure, so it is
// long, and a bound written at a call is raised to it — a loaded machine answers
// late, not never. A check that must see that something does *not* happen says so
// with `never` (which does wait its whole time).
import { execFileSync, spawn } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

export const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const BOUND = 1000 * Number(process.env.E2E_BOUND || 300);
const UNTIL = 1000 * Number(process.env.E2E_UNTIL || 60);

// Put in every document before its own scripts: the requests the page has out are
// counted, so that a test can wait for the page to have nothing more to hear from the
// server (`idle`) instead of waiting a time it hopes is long enough. A request is
// out until its body has been read and what waited on it has run.
const COUNTING = `(() => {
  if (window.__e2eNet) return;
  const orig = window.fetch;
  let out = 0, last = performance.now();
  const urls = new Map(); let id = 0;
  // (the requests the page aborted — its own signal's — so that a check can see that
  // a request superseded was ended, not only that its answer was not drawn)
  const aborted = []; const gaveUp = (k, e) => { if (e && e.name === "AbortError") aborted.push(urls.get(k)); };
  const ended = (k) => setTimeout(() => { out--; urls.delete(k); last = performance.now(); }, 0);
  window.fetch = function (...a) {
    const k = ++id;
    out++; urls.set(k, String(a[0] && a[0].url ? a[0].url : a[0]));
    return orig.apply(this, a).then((r) => {
      let read = false, over = false;
      const end = () => { if (!over) { over = true; ended(k); } };
      for (const m of ["json", "text", "blob", "arrayBuffer", "formData"]) {
        const f = r[m].bind(r);
        r[m] = (...x) => { read = true; const p = f(...x); p.then(end, (e) => { gaveUp(k, e); end(); }); return p; };
      }
      // (a body nobody reads, or one read as a stream: the answer itself ends it)
      setTimeout(() => setTimeout(() => { if (!read) end(); }, 0), 0);
      return r;
    }, (e) => { gaveUp(k, e); ended(k); throw e; });
  };
  window.__e2eNet = () => ({ out, quiet: performance.now() - last, urls: [...urls.values()], aborted: [...aborted] });
})();`;

// helpers every page expression has
const PRELUDE = `
  const __ranOut = [];
  const __sleep = (ms) => new Promise((r) => setTimeout(r, ms));
  const $$ = (sel, root = document) => [...root.querySelectorAll(sel)];
  const click = (el, o = {}) => el.dispatchEvent(new MouseEvent("click", { bubbles: true, cancelable: true, button: 0, ...o }));
  const __poll = async (f, ms) => { const t = Date.now(); for (;;) { try { const v = await f(); if (v) return v; } catch {} if (Date.now() - t > ms) return null; await __sleep(60); } };
  const __answered = async (quiet) => {
    const net = () => (window.__e2eNet ? window.__e2eNet() : { out: 0, quiet: 1e9, urls: [] });
    const v = await __poll(() => { const n = net(); return n.out === 0 && n.quiet >= quiet; }, ${UNTIL});
    if (!v) __ranOut.push("the page is still asking the server for " + net().urls.join(", "));
    return v;
  };
  // wait for a condition: its value once it holds, null (and a note with the check) if it never does
  // (with what the page had out with the server when it gave up: a server that had not answered, or nothing — the page was not going to)
  const until = async (f, ms = 0) => { const v = await __poll(f, Math.max(ms, ${UNTIL})); if (!v) { const asking = window.__e2eNet ? window.__e2eNet().urls : []; __ranOut.push(String(f).replace(/\\s+/g, " ").slice(0, 240) + " — the server then owed the page " + (asking.length ? asking.join(", ") : "nothing")); } return v; };
  // see that something does not come about in a time: null if it did not
  const never = (f, ms) => __poll(f, ms);
  // wait until the page has drawn a frame, has nothing out with the server and has had nothing for a moment
  const idle = async (quiet = 100) => { await new Promise((r) => requestAnimationFrame(() => setTimeout(r, 30))); return __answered(quiet); };
  // wait for the page to have done what it is doing — the command just issued, the
  // drawing it asked for, what that drawing asked for in turn: the promise the page
  // itself gives of it (window.moldable.drawn), an event and not a question asked over
  // and over. -> what it resolves with ({superseded: n}: the drawings asked for
  // meanwhile and not drawn, a later one having been asked for); null, and a note, if
  // it never came. (What was just dispatched is given its turn first: a command a
  // listener issues after a promise of its own has begun by then.)
  const drawn = async () => {
    await __sleep(0);
    if (!(window.moldable && window.moldable.drawn)) { __ranOut.push("the page gives no promise of its drawing (window.moldable.drawn)"); return null; }
    let timer;
    const v = await Promise.race([window.moldable.drawn(), new Promise((r) => { timer = setTimeout(() => r(null), ${UNTIL}); })]);
    clearTimeout(timer);
    if (!v) { const asking = window.__e2eNet ? window.__e2eNet().urls : []; __ranOut.push("the drawing in flight was never done — the server then owed the page " + (asking.length ? asking.join(", ") : "nothing")); }
    return v;
  };
  // A time for what the page does by itself in a time (a timer of its own, an animation) —
  // and then, since what was done may have asked the server for something, for the
  // answer: so a time written in a check is never a guess at how quick the server is.
  // (The page's timers and this one are on one clock, whatever the load. Under 100 ms
  // it is the time alone: a pause between two events, with nothing to hear.)
  const wait = async (ms) => { await __sleep(ms); if (ms >= 100) await __answered(0); };
`;

/** Where in a test the call now running was made: "file:line", and that line's text. */
function where() {
  const own = fileURLToPath(import.meta.url);
  for (const line of new Error().stack.split("\n").slice(1)) {
    const m = /\(?(file:\/\/[^)]+?):(\d+):\d+\)?$/.exec(line.trim());
    if (!m) continue;
    const file = fileURLToPath(m[1]);
    if (file === own) continue;
    let text = "";
    try {
      const lines = readFileSync(file, "utf8").split("\n");
      const n = Number(m[2]);
      // the check's name is on the line of the call or the one before it
      text = lines.slice(Math.max(0, n - 2), n).map((l) => l.trim().slice(0, 200)).join("\n      ");
    } catch { /* the line number will do */ }
    return { at: `${file.split("/").slice(-1)[0]}:${m[2]}`, text };
  }
  return { at: "?", text: "" };
}

/**
 * Start Chrome and attach to its page -> the handles a test drives it with.
 * `prelude` is more JavaScript for every page expression.
 */
export async function browser({ base, window = "1700,1200", profile = "e2e-", prelude = "" }) {
  const chromePath = process.env.CHROME || "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome";
  const dir = mkdtempSync(join(tmpdir(), profile));
  const port = 9300 + Math.floor(Math.random() * 500);
  const chrome = spawn(chromePath,
    ["--headless=new", "--disable-gpu", `--remote-debugging-port=${port}`, `--window-size=${window}`,
     `--user-data-dir=${dir}`, "about:blank"],
    { stdio: "ignore" });
  let target;
  for (let i = 0; i < 150 && !target; i++) {
    await sleep(200);
    try { target = (await (await fetch(`http://127.0.0.1:${port}/json`)).json()).find((t) => t.type === "page"); } catch { /* not up yet */ }
  }
  if (!target) {
    console.error(`could not start Chrome at ${chromePath} (set CHROME)`);
    chrome.kill();
    process.exit(2);
  }
  const ws = new WebSocket(target.webSocketDebuggerUrl);
  await new Promise((r) => (ws.onopen = r));

  let seq = 0;
  const pending = new Map(); // id -> { resolve, reject, timer }
  const said = []; // what the page last wrote to its console, and its uncaught errors
  const out = new Map(); // requestId -> { url, since }: what the page is asking the server for
  const dialogs = [];
  let gone = null; // why the browser can no longer answer
  const note = (line) => { said.push(line.slice(0, 400)); if (said.length > 40) said.shift(); };
  const lose = (why) => {
    gone = gone || why;
    for (const { reject, timer } of pending.values()) { clearTimeout(timer); reject(new Error(gone)); }
    pending.clear();
  };
  ws.onclose = () => lose("the connection to Chrome closed (Chrome has stopped?)");
  ws.onerror = () => lose("the connection to Chrome failed");
  chrome.on("exit", (code, signal) => lose(`Chrome exited (${signal || code})`));
  ws.onmessage = (m) => {
    const d = JSON.parse(m.data);
    if (d.id && pending.has(d.id)) {
      const { resolve, timer } = pending.get(d.id);
      clearTimeout(timer);
      pending.delete(d.id);
      resolve(d);
      return;
    }
    const p = d.params || {};
    switch (d.method) {
      case "Runtime.consoleAPICalled":
        note(`${p.type}: ${(p.args || []).map((a) => a.value ?? a.description ?? a.type).join(" ")}`);
        break;
      case "Runtime.exceptionThrown":
        note(`uncaught: ${p.exceptionDetails?.exception?.description || p.exceptionDetails?.text}`);
        break;
      case "Network.requestWillBeSent":
        out.set(p.requestId, { url: p.request.url, since: Date.now() });
        break;
      case "Network.loadingFinished":
      case "Network.loadingFailed":
        out.delete(p.requestId);
        break;
      case "Inspector.targetCrashed":
        lose("the page crashed");
        break;
      case "Page.javascriptDialogOpening":
        // a dialog of the browser's own stops the page until it is answered, and
        // nobody is here to answer it: it is answered, and said
        dialogs.push(`${p.type}: ${p.message}`);
        console.log(`note - the page opened a ${p.type} dialog of the browser's own (${JSON.stringify(p.message)}): accepted`);
        ws.send(JSON.stringify({ id: ++seq, method: "Page.handleJavaScriptDialog", params: { accept: true } }));
        break;
      default:
    }
  };

  /** What is known of a browser that did not answer, for the failure's message. */
  const state = () => {
    const now = Date.now();
    const asking = [...out.values()].map((r) => `${r.url.replace(base, "")} (${Math.round((now - r.since) / 1000)} s)`);
    return [
      `  the page is asking the server for: ${asking.length ? asking.join(", ") : "nothing"}`,
      ...(dialogs.length ? [`  dialogs it opened: ${dialogs.join("; ")}`] : []),
      `  the page's console, last:${said.length ? "\n    " + said.slice(-15).join("\n    ") : " nothing"}`,
    ].join("\n");
  };

  /** One command to the browser -> its answer; an error if none comes in `ms`. */
  const send = (method, params = {}, ms = BOUND) => {
    const from = where();
    return new Promise((resolve, reject) => {
      if (gone) { reject(new Error(`${gone}, at ${from.at}\n      ${from.text}`)); return; }
      const id = ++seq;
      const timer = setTimeout(() => {
        pending.delete(id);
        const e = new Error(`no answer from the browser to ${method} in ${Math.round(ms / 1000)} s, at ${from.at}\n      ${from.text}\n${state()}`);
        e.unanswered = true;
        reject(e);
      }, ms);
      pending.set(id, { resolve, reject: (e) => reject(new Error(`${e.message}, at ${from.at}\n      ${from.text}\n${state()}`)), timer });
      ws.send(JSON.stringify({ id, method, params }));
    });
  };
  await send("Page.enable");
  await send("Runtime.enable");
  await send("Network.enable");
  await send("Page.addScriptToEvaluateOnNewDocument", { source: COUNTING });
  const slow = Object.fromEntries(String(process.env.E2E_SLOW || "").split(",").filter(Boolean).map((kv) => kv.trim().split("=")));
  if (slow.cpu) await send("Emulation.setCPUThrottlingRate", { rate: Number(slow.cpu) });
  if (slow.latency) {
    await send("Network.emulateNetworkConditions", { offline: false, latency: Number(slow.latency), downloadThroughput: -1, uploadThroughput: -1 });
  }

  // When a wait runs out, what the server is doing is asked for while it is doing it:
  // its JVM writes its threads to its log on SIGQUIT (the run script keeps the log of
  // a run that failed). Three times in a run at most.
  let dumps = 0;
  function serverThreads() {
    if (dumps >= 3) return;
    dumps++;
    try {
      // (only a JVM: the signal that makes one write its threads ends most other programs)
      const pids = execFileSync("lsof", ["-ti", `tcp:${new URL(base).port}`, "-sTCP:LISTEN"], { encoding: "utf8" }).split("\n").filter(Boolean)
        .filter((pid) => /(^|\/)java$/.test(execFileSync("ps", ["-o", "comm=", "-p", pid], { encoding: "utf8" }).trim()));
      for (const pid of pids) process.kill(Number(pid), "SIGQUIT");
      if (pids.length) console.log(`note - a wait ran out at ${new Date().toISOString()}: the server's threads as they stood are in its log`);
    } catch { /* no such server, or not ours to signal */ }
  }
  const ranOut = []; // the waits in the page that ended without their condition
  /** Run `body` (the inside of an async function) in the page -> what it returns. */
  async function page(body, ms = BOUND) {
    const r = await send("Runtime.evaluate", {
      // (what is thrown in the page is brought back with the waits that had run out before it)
      expression: `(async () => { ${PRELUDE} ${prelude} try { const __v = await (async () => { ${body} })(); return { v: __v, ranOut: __ranOut }; } catch (e) { return { threw: String((e && e.stack) || e), ranOut: __ranOut }; } })()`,
      awaitPromise: true,
      returnByValue: true,
    }, ms);
    if (r.error) throw new Error(`the browser refused the expression at ${where().at}: ${r.error.message}`);
    if (r.result?.exceptionDetails) {
      throw new Error(r.result.exceptionDetails.exception?.description || "page error");
    }
    const got = r.result?.result?.value;
    for (const w of got?.ranOut || []) ranOut.push(`${where().at}: ${w}`);
    if (got?.ranOut?.length) serverThreads();
    if (got?.threw) throw new Error(`${got.threw}\n  at ${where().at}`);
    return got?.v;
  }
  /** The waits that ran out since this was last asked (a check says them, passed or failed). */
  const waitsRunOut = () => ranOut.splice(0);

  /** Open an address of the server's and wait for its page to be drawn. */
  async function goto(path, drawn = `document.querySelector("#article").children.length > 0`) {
    // (the document being left is marked, so that it is not taken for the one asked for)
    // (a document on its way out already cannot be marked, and need not be)
    await page(`window.__e2eLeaving = true`).catch((e) => { if (e.unanswered) throw e; });
    const went = await send("Page.navigate", { url: base + path });
    if (went.result?.errorText) throw new Error(`${path} could not be opened (${went.result.errorText}), at ${where().at}`);
    // (an address that differs only after its # is the same document still)
    const fresh = went.result?.loaderId ? "!window.__e2eLeaving && " : "";
    const ok = await page(`return until(() => ${fresh}document.readyState === "complete" && ${drawn})`);
    if (!ok) throw new Error(`${path} was not drawn in ${UNTIL / 1000} s, at ${where().at}\n${state()}`);
  }

  // Real input, hit-tested by the browser as a person's would be (a dispatched event
  // goes straight to its element, whatever is in front of it or whether it takes
  // pointer events at all).
  // (The place is taken once the element has stopped moving: it is where it was a
  // frame ago. A page still being drawn — a late drawing, a typeface arriving, a
  // scroll under way — moves what is on it, and a click at the place it had would
  // land on something else.)
  async function centre(expr) {
    return page(`const find = () => (${expr}); if (!find()) return null; find().scrollIntoView({ block: "center" });
      const frame = () => new Promise((r) => requestAnimationFrame(() => requestAnimationFrame(r)));
      const box = () => { const el = find(); if (!el) return null; const r = el.getBoundingClientRect(); return [r.x, r.y, r.width, r.height]; };
      let last = null;
      const still = await until(async () => { await frame(); const now = box(); const same = now && String(now) === String(last); last = now; return same && now; });
      return still && { x: still[0] + still[2] / 2, y: still[1] + still[3] / 2 };`);
  }
  async function mouse(type, { x, y }, more = {}) {
    await send("Input.dispatchMouseEvent", { type, x, y, button: "left", buttons: type === "mouseReleased" ? 0 : 1, clickCount: 1, ...more });
  }
  /** Put the pointer on an element, once the page is still and has nothing out with the server. */
  async function hover(expr) {
    await page(`await idle(); await document.fonts.ready; return true`);
    const at = await centre(expr);
    if (!at) return false;
    await mouse("mouseMoved", at, { button: "none", buttons: 0 });
    return true;
  }
  /** After real input: the page has drawn a frame and has nothing out with the server. */
  const settled = () => page(`await idle(); return true`);
  async function realClick(expr) {
    const at = await centre(expr);
    if (!at) return false;
    await mouse("mouseMoved", at, { button: "none", buttons: 0 });
    await mouse("mousePressed", at);
    await mouse("mouseReleased", at);
    await settled();
    return true;
  }
  async function realDragBy(expr, dx, dy) {
    const at = await centre(expr);
    if (!at) return false;
    await mouse("mouseMoved", at, { button: "none", buttons: 0 });
    await mouse("mousePressed", at);
    for (let i = 1; i <= 4; i++) await mouse("mouseMoved", { x: at.x + (dx * i) / 4, y: at.y + (dy * i) / 4 });
    await mouse("mouseReleased", { x: at.x + dx, y: at.y + dy });
    await settled();
    return true;
  }

  async function close() {
    try { ws.close(); } catch { /* already closed */ }
    chrome.removeAllListeners("exit");
    chrome.kill();
    await sleep(300); // Chrome is still writing its profile as it goes
    try { rmSync(dir, { recursive: true, force: true }); } catch { /* left for the system to clear */ }
  }

  return { send, page, goto, mouse, centre, hover, realClick, realDragBy, settled, waitsRunOut, state, close };
}

/**
 * The parts of a test that are to run: all of them, or those `only` names (a
 * comma-separated list; a part runs if its title contains one of them, whatever the
 * case) with the parts those need — `needs`, {title [titles of earlier parts whose
 * work it stands on]}. -> a function of a part's title that says whether it runs, and
 * notes it; its `on` says again whether a part already met runs.
 */
export function parts(only, needs = {}) {
  const wanted = String(only || "").split(",").map((s) => s.trim().toLowerCase()).filter(Boolean);
  const named = (title) => wanted.some((w) => title.toLowerCase().includes(w));
  // (a part runs for a part that needs it, and for one that needs that)
  const needed = (title, by = Object.keys(needs)) => by.some((t) => needs[t].includes(title) && (named(t) || needed(t, by.filter((x) => x !== t))));
  const seen = [];
  const part = (title) => {
    const runs = !wanted.length || named(title) || needed(title);
    const now = Date.now();
    if (seen.length && seen.at(-1).runs && !seen.at(-1).ended) seen.at(-1).ended = now;
    seen.push({ title, runs, began: now });
    part.current = runs ? title : part.current;
    if (runs && wanted.length) console.log(`# ${title}${named(title) ? "" : " (needed by a part that was asked for)"}`);
    return runs;
  };
  part.current = null;
  part.seen = seen;
  // (a part that goes on after something declared for several of them)
  part.on = (title) => seen.some((s) => s.title === title && s.runs);
  part.unmatched = () => wanted.filter((w) => !seen.some((s) => s.title.toLowerCase().includes(w)));
  /** How long each part that ran took, the longest first (E2E_TIMES=1 prints it). */
  part.times = () => {
    const now = Date.now();
    return seen.filter((s) => s.runs).map((s) => [Math.round(((s.ended || now) - s.began) / 1000), s.title]).sort((a, b) => b[0] - a[0]);
  };
  return part;
}
