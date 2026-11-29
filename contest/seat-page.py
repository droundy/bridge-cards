#!/usr/bin/env python3
"""A web page for one seat of a team in the fast-training contest.

    contest/seat-page.py DIR ROLE [--port 8090]

serves http://localhost:PORT/, which draws the question that `contest-seat`
writes to DIR/ROLE/question.json and sends the card clicked to
DIR/ROLE/answer.txt, as `contest-play DIR ROLE --answer CARD` does.  ROLE is
`declarer`, `left` or `right`.  It listens on 127.0.0.1 only, unless
`--host 0.0.0.0` lets a phone on the same network play (the firewall must let
the port in).
"""

import argparse
import http.server
import json
import os
import re

PAGE = r"""<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>Contest Seat</title>
<style>
:root {
  --bg: #f3f1ea; --fg: #1d2420; --muted: #66706a; --panel: #fffdf7; --line: #d9d4c4;
  --felt: #2f6b4f; --felt-edge: #24553e; --on-felt: #eef5ef;
  --card: #fffefa; --card-line: #c9c3b0; --red: #b8322a; --black: #1d2420;
  --legal: #e2a93b; --accent: #2f6b4f;
}
@media (prefers-color-scheme: dark) { :root:not([data-theme="light"]) {
  --bg: #161a18; --fg: #e6e9e4; --muted: #9aa39d; --panel: #1f2421; --line: #333b36;
  --felt: #234f3b; --felt-edge: #1a3d2d; --on-felt: #e6efe8;
  --card: #f4f1e8; --card-line: #8d897c; --red: #c0392b; --black: #1d2420;
  --legal: #f0b94a; --accent: #6fbf95; color-scheme: dark } }
body { margin: 0; background: var(--bg); color: var(--fg);
  font: 15px/1.45 system-ui, -apple-system, "Segoe UI", sans-serif; }
main { max-width: 1100px; margin: 0 auto; padding-block: 16px;
  padding-left: max(16px, env(safe-area-inset-left, 0px));
  padding-right: max(16px, env(safe-area-inset-right, 0px));
  display: grid; grid-template-columns: minmax(0, 1fr) 280px; gap: 16px; }
@media (max-width: 820px) { main { grid-template-columns: minmax(0, 1fr); } }
header { grid-column: 1 / -1; display: flex; flex-wrap: wrap; gap: 8px 24px; align-items: baseline; }
h1 { font-size: 20px; margin: 0; }
.status { font-weight: 600; }
.status.turn { color: var(--accent); }
.note { color: var(--red); font-weight: 600; }
.table { background: radial-gradient(ellipse at center, var(--felt), var(--felt-edge));
  border-radius: 18px; color: var(--on-felt); padding: 16px;
  display: grid; grid-template-columns: 1fr 1.3fr 1fr; grid-template-rows: auto minmax(150px, auto) auto;
  gap: 12px; min-height: 460px; }
.seat { display: flex; flex-direction: column; gap: 6px; align-items: center; justify-content: center; min-width: 0; }
.seat .label { font-size: 13px; letter-spacing: .04em; text-transform: uppercase; opacity: .9; }
.seat .label b { text-transform: none; letter-spacing: 0; }
.top { grid-column: 2; grid-row: 1; } .left { grid-column: 1; grid-row: 2; }
.right { grid-column: 3; grid-row: 2; } .bottom { grid-column: 1 / -1; grid-row: 3; }
.center { grid-column: 2; grid-row: 2; display: grid; grid-template-columns: 1fr 1fr 1fr;
  grid-template-rows: 1fr 1fr 1fr; place-items: center; }
.hidden { font-size: 13px; opacity: .75; }
.hand { display: flex; flex-wrap: wrap; justify-content: center; gap: 4px 10px; }
.suitrow { display: flex; gap: 2px; align-items: center; }
.card { font: 600 17px/1 system-ui, sans-serif; background: var(--card); color: var(--black);
  border: 1px solid var(--card-line); border-radius: 6px; padding: 9px 6px; min-width: 34px;
  text-align: center; cursor: default; }
.card.red { color: var(--red); }
.card.legal { cursor: pointer; box-shadow: 0 0 0 3px var(--legal); }
.card.legal:hover { transform: translateY(-4px); }
.card.dim { opacity: .55; }
.card.small { font-size: 15px; padding: 6px 4px; min-width: 30px; }
.side { display: flex; flex-direction: column; gap: 12px; min-width: 0; }
.panel { background: var(--panel); border: 1px solid var(--line); border-radius: 10px; padding: 12px; }
.panel h2 { font-size: 12px; letter-spacing: .06em; text-transform: uppercase; color: var(--muted); margin: 0 0 8px; }
table.auction { width: 100%; border-collapse: collapse; text-align: center; font-variant-numeric: tabular-nums; }
table.auction th { font-size: 12px; color: var(--muted); font-weight: 600; }
table.auction td { padding: 2px 0; }
.red { color: var(--red); }
.tricklist { display: flex; flex-direction: column; gap: 4px; font-size: 14px; max-height: 320px; overflow-y: auto; }
.tricklist .won { color: var(--muted); }
.big { font-size: 22px; font-weight: 700; }
.table, .seat, .hand { min-width: 0; }
.suitrow { flex-wrap: wrap; justify-content: center; }
@media (max-width: 600px) {
  h1 { font-size: 17px; }
  .table { grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); grid-template-rows: auto; min-height: 0;
    padding: 10px; gap: 10px; border-radius: 12px; }
  .top { grid-column: 1 / -1; grid-row: 1; } .left { grid-column: 1; grid-row: 2; }
  .right { grid-column: 2; grid-row: 2; } .center { grid-column: 1 / -1; grid-row: 3; min-height: 150px; }
  .bottom { grid-column: 1 / -1; grid-row: 4; }
  .card { font-size: 16px; min-width: 30px; padding: 9px 4px; }
  .seat .label { font-size: 12px; text-align: center; }
}
</style></head>
<body><main>
<header><h1>Contest seat: <span id="role"></span></h1><span id="status" class="status">Connecting…</span><span id="note" class="note"></span></header>
<section class="table" id="table">
  <div class="seat top" id="pos-top"></div>
  <div class="seat left" id="pos-left"></div>
  <div class="center" id="trick"></div>
  <div class="seat right" id="pos-right"></div>
  <div class="seat bottom" id="pos-bottom"></div>
</section>
<aside class="side">
  <div class="panel"><h2>Contract</h2><div class="big" id="contract">–</div>
    <div id="tricks"></div></div>
  <div class="panel"><h2>Auction</h2><div id="auction"></div></div>
  <div class="panel"><h2>Tricks</h2><div class="tricklist" id="tricklist"></div></div>
</aside>
</main>
<script>
const SEATS = ["South", "West", "North", "East"];
const SYM = {S: "♠", H: "♥", D: "♦", C: "♣"};
const RANK = r => r === "T" ? "10" : r;
const red = s => s === "H" || s === "D";
const plus = (seat, n) => SEATS[(SEATS.indexOf(seat) + n) % 4];
let shown = "", sending = false;

function cardEl(text, opts = {}) {
  const b = document.createElement(opts.legal ? "button" : "span");
  b.className = "card" + (red(text[0]) ? " red" : "") + (opts.legal ? " legal" : "") +
    (opts.dim ? " dim" : "") + (opts.small ? " small" : "");
  b.textContent = SYM[text[0]] + RANK(text.slice(1));
  if (opts.legal) b.onclick = () => answer(text);
  return b;
}
function call(c) {
  if (c === "P") return "Pass";
  if (c === "X" || c === "XX") return c;
  const s = c.slice(-1);
  if (c.endsWith("NT")) return c;
  const span = document.createElement("span");
  span.textContent = c.slice(0, -1) + SYM[s];
  if (red(s)) span.className = "red";
  return span;
}
function seatLabel(v, seat) {
  const who = seat === v.viewer ? "you" : seat === v.dummy ? "dummy" : seat === v.declarer ? "declarer" :
    (seat === plus(v.declarer, 1) ? "declarer's left" : "declarer's right");
  const d = document.createElement("div"); d.className = "label";
  d.innerHTML = `<b>${seat}</b> · ${who}`;
  return d;
}
function handEl(v, seat) {
  const cards = v.hands[seat], wrap = document.createElement("div"); wrap.className = "hand";
  const mine = v.playing === seat && (seat === v.viewer || v.role === "declarer");
  for (const s of "SHDC") {
    const row = document.createElement("div"); row.className = "suitrow";
    const inSuit = cards.filter(c => c[0] === s);
    if (!inSuit.length) continue;
    for (const c of inSuit) {
      const legal = mine && !sending && v.legal.includes(c);
      row.append(cardEl(c, {legal, dim: mine && !legal}));
    }
    wrap.append(row);
  }
  return wrap;
}
function draw(v) {
  document.getElementById("role").textContent = `${v.viewer}, ${v.role === "declarer" ? "declarer" : "defender on declarer's " + v.role}`;
  const st = document.getElementById("status");
  st.textContent = sending ? "Card sent…" : v.playing === v.viewer ? "Your turn: click a card" : `Your turn: play from dummy (${v.playing})`;
  st.className = "status turn";
  document.title = "▶ Your turn: Contest Seat";
  document.getElementById("note").textContent = v.note || "";
  const places = {bottom: v.viewer, left: plus(v.viewer, 1), top: plus(v.viewer, 2), right: plus(v.viewer, 3)};
  for (const [pos, seat] of Object.entries(places)) {
    const el = document.getElementById("pos-" + pos); el.replaceChildren(seatLabel(v, seat));
    if (v.hands[seat]) el.append(handEl(v, seat));
    else {
      const n = 13 - v.tricks.length - (v.current.length && (SEATS.indexOf(seat) - SEATS.indexOf(v.lead) + 4) % 4 < v.current.length ? 1 : 0);
      const h = document.createElement("div"); h.className = "hidden"; h.textContent = `${n} cards hidden`; el.append(h);
    }
  }
  const tr = document.getElementById("trick"); tr.replaceChildren();
  const cell = {bottom: [2, 1], left: [1, 0], top: [0, 1], right: [1, 2]};
  for (let i = 0; i < v.current.length; i++) {
    const seat = plus(v.lead, i), pos = Object.keys(places).find(p => places[p] === seat);
    const c = cardEl(v.current[i]); c.style.gridRow = cell[pos][0] + 1; c.style.gridColumn = cell[pos][1] + 1;
    tr.append(c);
  }
  if (!v.current.length) { const t = document.createElement("div"); t.style.gridArea = "2 / 2"; t.textContent = "to lead"; t.style.opacity = .7; tr.append(t); }
  document.getElementById("contract").textContent = v.contract;
  document.getElementById("tricks").textContent = `Declarer's side ${v.declarer_tricks} · defenders ${v.defence_tricks}`;
  const tab = document.createElement("table"); tab.className = "auction";
  tab.innerHTML = "<tr>" + ["West", "North", "East", "South"].map(s => `<th>${s[0]}</th>`).join("") + "</tr>";
  const order = ["West", "North", "East", "South"];
  let row = document.createElement("tr"); tab.append(row);
  for (let k = 0; k < order.indexOf(v.dealer); k++) row.append(document.createElement("td"));
  v.auction.forEach((c, k) => {
    if (row.children.length === 4) { row = document.createElement("tr"); tab.append(row); }
    const td = document.createElement("td"); td.append(call(c)); row.append(td);
  });
  document.getElementById("auction").replaceChildren(tab);
  const list = document.getElementById("tricklist"); list.replaceChildren();
  v.tricks.slice().reverse().forEach((t, j) => {
    const d = document.createElement("div"), k = v.tricks.length - j;
    d.append(`${k}. `);
    t.cards.forEach((c, i) => { d.append(cardEl(c, {small: true})); });
    const w = document.createElement("span"); w.className = "won"; w.textContent = ` ${t.winner[0]} (led ${t.leader[0]})`; d.append(w);
    list.append(d);
  });
  if (!v.tricks.length) list.textContent = "None yet.";
}
async function answer(card) {
  if (sending) return;
  sending = true; draw(JSON.parse(shown));
  try { await fetch("answer", {method: "POST", body: card}); } catch (e) {}
}
async function poll() {
  try {
    const r = await fetch("question", {cache: "no-store"}); const text = await r.text(); const v = JSON.parse(text);
    if (v.finished) { document.getElementById("status").textContent = "The games are over. Thank you!"; document.getElementById("status").className = "status"; }
    if (v.finished || v.waiting) document.title = "Contest Seat";
    if (v.finished) {} else if (v.waiting) { sending = false; document.getElementById("status").textContent = "Waiting for the other players…"; document.getElementById("status").className = "status"; disable(); }
    else if (text !== shown) { shown = text; sending = false; draw(v); }
  } catch (e) { document.getElementById("status").textContent = "Lost the seat server; retrying…"; }
  setTimeout(poll, 600);
}
function disable() { document.querySelectorAll(".card.legal").forEach(b => { b.classList.remove("legal"); b.onclick = null; }); }
poll();
</script></body></html>
"""


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("dir")
    parser.add_argument("role", choices=["declarer", "left", "right"])
    parser.add_argument("--port", type=int, default=8090)
    parser.add_argument("--host", default="127.0.0.1")
    args = parser.parse_args()
    here = os.path.join(args.dir, args.role)
    os.makedirs(here, exist_ok=True)

    class Handler(http.server.BaseHTTPRequestHandler):
        def reply(self, body, kind="application/json"):
            data = body.encode()
            self.send_response(200)
            self.send_header("Content-Type", kind + "; charset=utf-8")
            self.send_header("Cache-Control", "no-store")
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            self.wfile.write(data)

        def do_GET(self):
            if self.path in ("/", "/index.html"):
                return self.reply(PAGE, "text/html")
            if self.path == "/question":
                question = os.path.join(here, "question.json")
                if os.path.exists(os.path.join(here, "answer.txt")):
                    return self.reply('{"waiting": true}')
                try:
                    with open(question) as f:
                        return self.reply(f.read())
                except FileNotFoundError:
                    if os.path.exists(os.path.join(args.dir, "finished")):
                        return self.reply('{"finished": true}')
                    return self.reply('{"waiting": true}')
            self.send_error(404)

        def do_POST(self):
            if self.path != "/answer":
                return self.send_error(404)
            card = self.rfile.read(int(self.headers.get("Content-Length", 0))).decode()[:8]
            if re.fullmatch(r"[SHDC][2-9TJQKA]", card) and os.path.exists(os.path.join(here, "question.json")):
                tmp = os.path.join(here, "answer.tmp")
                with open(tmp, "w") as f:
                    f.write(card)
                os.rename(tmp, os.path.join(here, "answer.txt"))
            self.reply('{"ok": true}')

        def log_message(self, *_):
            pass

    server = http.server.ThreadingHTTPServer((args.host, args.port), Handler)
    print(f"Seat {args.role} of {args.dir}: open http://{'localhost' if args.host == '127.0.0.1' else args.host}:{args.port}/")
    server.serve_forever()


if __name__ == "__main__":
    main()
