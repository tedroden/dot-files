// tmux-style prefix, imported from ~/.config/rex/init.lua, plus [ for copy mode.
// keys.json opens this on ctrl-h; the next key runs a command and closes it.
// Any other key (or Escape) cancels.

import { View } from "gpui-kit";
import { h_flex } from "gpui-base";
import { run, props, closeOverlay, focused, theme } from "herdr";

const SHIFTED = { "|": "\\", "_": "-" };

export default class Prefix extends View {
  init(_props, cx) {
    // The pane the prefix was pressed in, before this popup took the keyboard.
    const f = focused();
    this.pane = f?.pane ?? undefined;
    this.terminal = f?.terminal ?? undefined;
    this.handle = cx.focus_handle();
    this.handle.focus();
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
        const action = this.action(e);
        closeOverlay(props().overlay);
        if (action) run(action[0], action[1]);
      })
      .size_full().items_center().justify_center().bg(t.popover)
      .text_size(12).text_color(t.muted)
      .child("^H   p/n tab   A new tab   N new space   - | split   [ copy");
  }
}
