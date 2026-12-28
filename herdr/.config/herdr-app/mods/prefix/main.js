// tmux-style prefix, imported from ~/.config/rex/init.lua, plus [ for copy mode.
// keys.json opens this on ctrl-h; the next key runs a command and closes it.
// Any other key (or Escape) cancels.
// h/j/k/l pick a pane: they move a mark (my-terminals-pane lights its header)
// and the bar stays open; Enter keeps that pane, Escape goes back.

import { View } from "gpui-kit";
import { h_flex } from "gpui-base";
import { run, props, closeOverlay, focused, panes, setShared, theme } from "herdr";

const GO = { h: "left", j: "down", k: "up", l: "right", left: "left", down: "down", up: "up", right: "right" };
const SHIFTED = { "|": "\\", "_": "-" };

export default class Prefix extends View {
  init(_props, cx) {
    // The pane the prefix was pressed in, before this popup took the keyboard.
    const f = focused();
    this.pane = f?.pane ?? undefined;
    this.terminal = f?.terminal ?? undefined;
    this.handle = cx.focus_handle();
    this.handle.focus();
    this.picking = false;
  }

  close() {
    if (this.picking) setShared("prefix.pane", null);
  }

  // The pane pane.go has reached.
  current() {
    const tab = panes().find((p) => p.pane === this.pane)?.tab;
    return panes().find((p) => p.tab === tab && p.focused)?.pane ?? focused()?.pane ?? this.pane;
  }

  go(direction, cx) {
    this.picking = true;
    run("pane.go", { direction });
    // pane.go gives the pane the keyboard; take it back for the next key.
    cx.timer.after(30, (cx) => {
      this.handle.focus();
      this.target = this.current();
      setShared("prefix.pane", this.target);
      cx.notify();
    });
    cx.notify();
  }

  finish(pane) {
    closeOverlay(props().overlay);
    if (pane) run("pane.focus", { pane });
  }

  key(e, cx) {
    const m = e.modifiers ?? {};
    const plain = !m.control && !m.alt && !m.platform && !m.shift;
    if (plain && GO[e.key] && this.pane) return this.go(GO[e.key], cx);
    if (this.picking) {
      if (e.key === "enter") this.finish(this.current());
      else if (e.key === "escape" || (m.control && e.key === "g")) this.finish(this.pane);
      return;
    }
    const action = this.action(e);
    closeOverlay(props().overlay);
    if (action) run(action[0], action[1]);
  }

  action(e) {
    const m = e.modifiers ?? {};
    const lower = e.key.toLowerCase();
    const key = SHIFTED[lower] ?? lower;
    const shift = !!m.shift || key !== e.key;
    if (m.control && key === "h") return ["terminal.send_key", { keys: "ctrl-h", terminal: this.terminal }];
    if (m.control || m.alt || m.platform) return null;
    if (shift) {
      if (key === "n") return ["space.new", {}];
      if (key === "a") return ["tab.new", {}];
      if (key === "\\") return ["pane.split", { direction: "right", pane: this.pane }];
      return null;
    }
    if (key === "p") return ["tab.prev", {}];
    if (key === "n") return ["tab.next", {}];
    if (key === "[") return ["mod.open", { name: "copy-mode" }];
    if (key === "-") return ["pane.split", { direction: "down", pane: this.pane }];
    return null;
  }

  render(_cx) {
    const t = theme();
    return h_flex()
      .id("prefix")
      .track_focus(this.handle)
      .on_key_down((e, cx) => {
        cx.stop_propagation();
        // Shift, ctrl, ... on their own aren't the second key.
        if (["shift", "control", "ctrl", "alt", "platform", "cmd", "function"].includes(e.key)) return;
        this.key(e, cx);
      })
      .size_full().items_center().justify_center().bg(t.popover)
      .text_size(12).text_color(t.muted)
      .child(this.picking
        ? "h j k l move   Enter select   Esc go back"
        : "^H   p/n tab   A new tab   N new space   - | split   [ copy   hjkl pane");
  }
}
