// Copy mode with Emacs keys, like tmux's. The prefix mod opens it (ctrl-h [).
// The one-cell selection is the cursor. Cmd versions of the Meta keys come from
// "mod:copy-mode" in keys.json: there, cmd-w must copy, not close the tab.

import { View, div } from "gpui-kit";
import { h_flex } from "gpui-base";
import { run, props, closeOverlay, focused, terminals, terminalRows, panes, nextCommand, theme, checking } from "herdr";

const MODIFIERS = ["shift", "control", "ctrl", "alt", "platform", "cmd", "function"];

const CTRL = {
  n: "down", p: "up", f: "right", b: "left", a: "start", e: "end", v: "page_down",
  space: "mark", " ": "mark", "@": "mark", "2": "mark", w: "copy", s: "search", r: "search_back", g: "cancel", c: "exit",
};
const META = { f: "word_right", b: "word_left", v: "page_up", w: "copy", "<": "top", ">": "bottom" };
const PLAIN = {
  down: "down", up: "up", left: "left", right: "right", home: "start", end: "end",
  pageup: "page_up", pagedown: "page_down", q: "exit", escape: "exit", n: "again",
};

// Cursor motions and search over terminal rows. No app calls: `read(from, count)`
// is given (terminalRows for one terminal). In this file, not its own, because
// Herdr refuses imports that resolve outside the mod, as Stow links do.
// A position is {row, col}, rows counted from the oldest history.

const CHUNK = 128;
const WORD = /[\p{L}\p{N}_]/u;

class Buffer {
  constructor(read) {
    this.read = read;
  }

  total() {
    return this.read(0, 1)?.total ?? 0;
  }

  static line(row) {
    let col = 0;
    let text = "";
    const cols = []; // string index -> column
    for (const c of row.cells) {
      const s = c.text || " ";
      for (let i = 0; i < s.length; i++) cols.push(col);
      text += s;
      col += c.wide ? 2 : 1;
    }
    text = text.trimEnd();
    return { text, cols };
  }

  line(row) {
    const r = this.read(row, 1)?.rows?.[0];
    return r ? Buffer.line(r) : { text: "", cols: [] };
  }

  // The string index at a column.
  index(l, col) {
    let i = 0;
    while (i + 1 < l.text.length && l.cols[i + 1] <= col) i++;
    return i;
  }

  at(row, l, i) {
    return { row, col: l.cols[Math.max(0, Math.min(i, l.text.length - 1))] ?? 0 };
  }

  start(p) {
    return { row: p.row, col: 0 };
  }

  end(p) {
    const l = this.line(p.row);
    return this.at(p.row, l, l.text.length - 1);
  }

  // Up or down, keeping the column where the line is long enough.
  vertical(p, by, goal = p.col) {
    const row = Math.max(0, Math.min(this.total() - 1, p.row + by));
    const l = this.line(row);
    return this.at(row, l, this.index(l, goal));
  }

  right(p) {
    const l = this.line(p.row);
    let i = this.index(l, p.col) + 1;
    while (i < l.text.length && l.cols[i] === p.col) i++;
    if (i < l.text.length) return this.at(p.row, l, i);
    return p.row + 1 < this.total() ? { row: p.row + 1, col: 0 } : p;
  }

  left(p) {
    if (p.col > 0) {
      const l = this.line(p.row);
      const i = this.index(l, p.col);
      return i > 0 ? this.at(p.row, l, i - 1) : this.start(p);
    }
    return p.row > 0 ? this.end({ row: p.row - 1, col: 0 }) : p;
  }

  // To the last letter of this word, or of the next one when already there.
  wordRight(p) {
    const total = this.total();
    let l = this.line(p.row);
    let i = this.index(l, p.col) + 1;
    for (let row = p.row; row < total; row++, i = 0) {
      if (row !== p.row) l = this.line(row);
      while (i < l.text.length && !WORD.test(l.text[i])) i++;
      if (i >= l.text.length) continue;
      while (i + 1 < l.text.length && WORD.test(l.text[i + 1])) i++;
      return this.at(row, l, i);
    }
    return this.end({ row: Math.max(0, total - 1), col: 0 });
  }

  // To the first letter of this word, or of the one before.
  wordLeft(p) {
    let l = this.line(p.row);
    let i = p.col === 0 ? -1 : this.index(l, p.col) - 1;
    for (let row = p.row; row >= 0; row--) {
      if (row !== p.row) {
        l = this.line(row);
        i = l.text.length - 1;
      }
      while (i >= 0 && !WORD.test(l.text[i])) i--;
      if (i < 0) continue;
      while (i > 0 && WORD.test(l.text[i - 1])) i--;
      return this.at(row, l, i);
    }
    return { row: 0, col: 0 };
  }

  // The next match from p in direction dir (1 or -1), wrapping around once.
  // `here` lets a match starting at p itself count. Ignores case unless the
  // query has a capital. Matches lie within one row.
  search(query, p, dir, here = false) {
    const total = this.total();
    if (!query || !total) return null;
    const exact = query !== query.toLowerCase();
    const fold = (s) => (exact ? s : s.toLowerCase());
    const q = fold(query);
    let chunk = null;
    let from = -1;
    const lineAt = (row) => {
      const start = Math.floor(row / CHUNK) * CHUNK;
      if (start !== from) {
        chunk = this.read(start, CHUNK)?.rows ?? [];
        from = start;
      }
      return chunk[row - start] ? Buffer.line(chunk[row - start]) : { text: "", cols: [] };
    };
    for (let n = 0; n <= total; n++) {
      const row = (((p.row + dir * n) % total) + total) % total;
      const l = lineAt(row);
      const text = fold(l.text);
      const hits = [];
      for (let i = text.indexOf(q); i >= 0; i = text.indexOf(q, i + 1)) hits.push(l.cols[i] ?? 0);
      if (dir < 0) hits.reverse();
      const hit = hits.find((col) => {
        if (n === 0) return here ? (col - p.col) * dir >= 0 : (col - p.col) * dir > 0;
        return true;
      });
      if (hit !== undefined) return { row, col: hit };
    }
    return null;
  }
}

export default class CopyMode extends View {
  init(_props, cx) {
    this.handle = cx.focus_handle();
    this.handle.focus();
    this.terminal = focused()?.terminal ?? null;
    this.buffer = new Buffer((from, count) => terminalRows(this.terminal, from, count));
    this.cursor = null; // set from the program's cursor, below
    this.goal = null; // the column up and down aim for
    this.mark = null;
    this.query = null; // { text, dir, origin } while typing a search
    this.last = null; // { text, dir }
    this.note = "";
    if (checking() || !this.terminal) return;
    run("terminal.select", { terminal: this.terminal, at: "cursor" });
    cx.timer.after(80, (cx) => {
      this.begin();
      cx.notify();
    });
    cx.spawn(async (cx) => {
      for (;;) {
        this.act(await nextCommand());
        cx.notify();
      }
    });
  }

  close() {
    if (!this.terminal) return;
    run("terminal.clear_selection", { terminal: this.terminal });
    run("terminal.scroll", { terminal: this.terminal, to: "bottom" });
  }

  begin() {
    if (this.cursor) return;
    const s = terminals().find((x) => x.address === this.terminal)?.selection;
    this.cursor = s ? { ...s.end } : { row: Math.max(0, this.buffer.total() - 1), col: 0 };
    this.show();
  }

  show() {
    run("terminal.select", { terminal: this.terminal, at: this.mark ?? this.cursor, to: this.cursor });
  }

  move(to, goal = null) {
    this.cursor = to;
    this.goal = goal;
    this.show();
  }

  page() {
    const len = panes().find((p) => p.terminal === this.terminal)?.scroll?.len ?? 24;
    return Math.max(1, len - 2);
  }

  vertical(by) {
    const goal = this.goal ?? this.cursor.col;
    this.move(this.buffer.vertical(this.cursor, by, goal), goal);
  }

  find(text, dir, from, here) {
    const hit = this.buffer.search(text, from, dir, here);
    this.note = hit || !text ? "" : "Not found";
    if (hit) this.move(hit);
  }

  act(name) {
    if (name === "exit") return closeOverlay(props().overlay);
    this.begin();
    this.note = "";
    const b = this.buffer;
    const c = this.cursor;
    if (this.query) {
      const q = this.query;
      if (name === "cancel") {
        this.query = null;
        return this.move(q.origin);
      }
      if (name === "search" || name === "search_back") {
        q.dir = name === "search" ? 1 : -1;
        if (!q.text) q.text = this.last?.text ?? "";
        return this.find(q.text, q.dir, c, false);
      }
      this.accept(); // any other command ends the search, then runs
    }
    if (name === "up") this.vertical(-1);
    else if (name === "down") this.vertical(1);
    else if (name === "page_up") this.vertical(-this.page());
    else if (name === "page_down") this.vertical(this.page());
    else if (name === "left") this.move(b.left(c));
    else if (name === "right") this.move(b.right(c));
    else if (name === "word_left") this.move(b.wordLeft(c));
    else if (name === "word_right") this.move(b.wordRight(c));
    else if (name === "start") this.move(b.start(c));
    else if (name === "end") this.move(b.end(c));
    else if (name === "top") this.move({ row: 0, col: 0 });
    else if (name === "bottom") this.move(b.end({ row: Math.max(0, b.total() - 1), col: 0 }));
    else if (name === "mark") {
      this.mark = { ...c };
      this.show();
    } else if (name === "cancel") {
      this.mark = null;
      this.show();
    } else if (name === "copy") {
      if (!this.mark) this.note = "Nothing selected: C-Space starts";
      else {
        run("terminal.copy");
        this.mark = null; // as tmux's copy-pipe: the cursor stays
        this.show();
        this.note = "Copied";
      }
    } else if (name === "search" || name === "search_back") {
      this.query = { text: "", dir: name === "search" ? 1 : -1, origin: { ...c } };
    } else if ((name === "again" || name === "again_back") && this.last) {
      this.find(this.last.text, name === "again" ? this.last.dir : -this.last.dir, c, false);
    }
  }

  accept() {
    if (this.query?.text) this.last = { text: this.query.text, dir: this.query.dir };
    this.query = null;
  }

  key(e) {
    const m = e.modifiers ?? {};
    const key = e.key.length === 1 ? e.key.toLowerCase() : e.key;
    if (m.platform) return;
    if (m.control) return CTRL[key] && this.act(CTRL[key]);
    if (m.alt) {
      const k = m.shift && key === "," ? "<" : m.shift && key === "." ? ">" : key;
      return META[k] && this.act(META[k]);
    }
    if (this.query) {
      const q = this.query;
      if (key === "escape") return this.act("cancel");
      if (key === "enter") return this.accept();
      if (key === "backspace") q.text = [...q.text].slice(0, -1).join("");
      else {
        const char = e.key_char ?? (key === "space" ? " " : e.key.length === 1 ? e.key : null);
        if (!char || PLAIN[key] && e.key.length > 1) return PLAIN[key] && this.act(PLAIN[key]);
        q.text += char;
      }
      if (!q.text) return this.move(q.origin);
      return this.find(q.text, q.dir, q.origin, true);
    }
    if (key === "n" && (m.shift || e.key === "N")) return this.act("again_back");
    if (PLAIN[key]) this.act(PLAIN[key]);
  }

  render() {
    const t = theme();
    const q = this.query;
    const left = !this.terminal ? "No terminal here" : q ? `${q.dir > 0 ? "Search" : "Search back"}: ${q.text}▏` : this.mark ? "Selecting" : "Copy mode";
    const hint = this.note || (q ? "C-s / C-r next   Enter accept   Esc cancel" : this.mark ? "M-w copy   C-g cancel" : "C-Space select   C-s search   q exit");
    return h_flex()
      .id("copy-mode")
      .track_focus(this.handle)
      .on_key_down((e, cx) => {
        cx.stop_propagation();
        if (MODIFIERS.includes(e.key)) return;
        if (!this.terminal) return closeOverlay(props().overlay);
        this.key(e);
        cx.notify();
      })
      .size_full().px(14).gap(12).items_center().bg(t.popover).text_size(12)
      .child(div().flex_1().min_w(0).truncate().text_color(t.foreground).child(left))
      .child(div().text_color(this.note === "Copied" ? t.done : t.muted).child(hint));
  }
}
