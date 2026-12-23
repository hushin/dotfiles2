// Markdown & Mermaid HTML Preview picker for Herdr agents and sessions.
// Enter: open HTML preview in browser · Tab: toggle Latest / Full conversation
// ↑/↓: navigate · Esc: close

import { View, div, svg } from "gpui-kit";
import { v_flex, h_flex, InputState, Input } from "gpui-base";
import {
  agents,
  panes,
  theme,
  settings,
  props,
  closeOverlay,
  notify,
  pickFiles,
  checking,
} from "herdr";
import { runAgentView, resolveFocusedContext, mapAgentKey, shortPath } from "./runner.js";

const AGENT_COLORS = {
  pi: "ansi6",
  agy: "ansi5",
  claude: "ansi3",
  codex: "ansi2",
  terminal: "ansi4",
  markdown: "accent",
  server: "ansi2",
};

export default class MdPreviewPicker extends View {
  init(_props, cx) {
    this.filter = "";
    this.mode = "single"; // "single" | "all"
    this.at = 0;
    this.scroll = 0;
    this.listHeight = 360;
    this.sessions = [];
    this.serverStatus = null; // { running, url, health }
    this.loading = true;
    this.busy = false;
    this.error = null;
    this.ctx = resolveFocusedContext();
    this.handle = cx.focus_handle();

    this.input = InputState.new({ placeholder: "Filter agents or sessions… (Tab: latest/all)" });
    this.input.on("change", (_e, cx) => {
      this.filter = this.input.value();
      this.at = 0;
      this.scroll = 0;
      cx.notify();
    });
    this.input.on("submit", (_e, cx) => {
      const pickable = this.rows().filter((r) => r.kind !== "head");
      this.openItem(pickable[this.at], this.mode === "all", cx);
    });

    if (checking()) {
      this.loading = false;
      return;
    }

    this.input.focus();
    cx.timer.after(400, () => this.input.focus());
    this.loadSessions(cx);
  }

  close() {
    closeOverlay(props().overlay);
  }

  loadSessions(cx) {
    this.loading = true;
    this.error = null;
    cx.notify();
    cx.spawn(async (cx) => {
      try {
        const args = ["--list-json", "--limit", "30"];
        if (this.ctx.cwd) args.push("--cwd", this.ctx.cwd);
        const [res, statusRes] = await Promise.all([
          runAgentView(args, 15000),
          runAgentView(["--server-status", "--json-result"], 5000).catch(() => null),
        ]);
        const parsed = JSON.parse(res.stdout || "[]");
        this.sessions = Array.isArray(parsed) ? parsed : [];
        if (statusRes?.stdout) {
          try {
            this.serverStatus = JSON.parse(statusRes.stdout.trim());
          } catch {}
        }
      } catch (err) {
        this.error = String(err?.message || err);
        this.sessions = [];
      }
      this.loading = false;
      cx.notify();
    });
  }

  rows() {
    const q = this.filter.trim().toLowerCase();
    const out = [];
    const allAgents = agents();
    const allPanes = panes();
    const paneMap = new Map(allPanes.map((p) => [p.pane, p]));

    // 1. Live agents in Herdr (focused first)
    const liveItems = allAgents.map((a) => {
      const p = paneMap.get(a.pane);
      const agentKey = mapAgentKey(a.program?.key, a.app);
      const cwd = p?.cwd || "";
      const title = a.pane_name || a.program?.name || a.app || a.address;
      const where = `${a.space_name} / ${a.tab_name}`;
      return {
        kind: "agent",
        id: `ag-${a.address}`,
        agentKey,
        address: a.address,
        cwd,
        title,
        where,
        status: a.status,
        focused: a.focused || a.address === this.ctx.terminal,
      };
    });
    liveItems.sort((a, b) => Number(b.focused) - Number(a.focused));

    const filteredLive = liveItems.filter(
      (it) =>
        !q ||
        [it.title, it.agentKey, it.where, it.cwd, it.address].join(" ").toLowerCase().includes(q),
    );
    if (filteredLive.length) {
      out.push({ kind: "head", id: "h-live", title: "Live Agents" });
      out.push(...filteredLive);
    }

    // 2. Recent sessions across pi / agy / claude / codex
    const filteredSessions = this.sessions.filter(
      (s) =>
        !q ||
        [s.agent, s.machine || "", s.title, s.cwd, s.preview, s.model, s.hasMermaid ? "mermaid" : ""]
          .join(" ")
          .toLowerCase()
          .includes(q),
    );
    if (filteredSessions.length) {
      out.push({ kind: "head", id: "h-sessions", title: "Recent Sessions" });
      for (const s of filteredSessions) {
        out.push({ kind: "session", id: `sess-${s.agent}-${s.id}`, session: s });
      }
    }

    // 3. Actions / fallbacks
    const actions = [
      {
        kind: "latest",
        id: "act-latest",
        title: "Latest Session (Auto-follow on reload)",
        sub: this.serverStatus?.url
          ? `Open ${this.serverStatus.url} — reloads always show newest session`
          : "Open live server root — reloads always show newest session",
      },
    ];
    if (this.ctx.focusedTerminal) {
      actions.push({
        kind: "screen",
        id: "act-screen",
        terminal: this.ctx.focusedTerminal,
        cwd: this.ctx.focusedCwd,
        title: `Terminal screen (${this.ctx.focusedTerminal})`,
        sub: "Capture current terminal output via hc read (live on reload)",
      });
    }
    actions.push({
      kind: "file",
      id: "act-file",
      title: "Open Markdown file…",
      sub: "Pick a local .md file and preview via live server",
    });
    if (this.serverStatus?.running) {
      actions.push({
        kind: "stop-server",
        id: "act-stop-server",
        title: "Stop preview server",
        sub: `Stop background server at ${this.serverStatus.url || "localhost"}`,
      });
    }
    const filteredActions = actions.filter(
      (a) => !q || [a.title, a.sub, a.kind].join(" ").toLowerCase().includes(q),
    );
    if (filteredActions.length) {
      out.push({ kind: "head", id: "h-other", title: "Server & Other" });
      out.push(...filteredActions);
    }

    return out;
  }

  openItem(item, fullConv, cx) {
    if (!item || this.busy) return;
    if (item.kind === "stop-server") {
      this.busy = true;
      cx.notify();
      cx.spawn(async (cx) => {
        try {
          await runAgentView(["--stop-server", "--json-result"], 8000);
          this.serverStatus = { ...(this.serverStatus || {}), running: false };
          notify({ title: "Markdown Preview", body: "Stopped local preview server", level: "info", timeout: 2200 });
        } catch (err) {
          notify({ title: "Stop server failed", body: String(err?.message || err), level: "error" });
        }
        this.busy = false;
        cx.notify();
      });
      return;
    }
    if (item.kind === "file") {
      this.busy = true;
      cx.notify();
      cx.spawn(async (cx) => {
        try {
          const picked = await pickFiles({ prompt: "Preview Markdown", multiple: false });
          if (picked && picked[0]) {
            await this.runAndClose([picked[0], "--json-result"]);
            return;
          }
        } catch (err) {
          notify({ title: "Markdown Preview failed", body: String(err?.message || err), level: "error" });
        }
        this.busy = false;
        cx.notify();
      });
      return;
    }

    const args = ["--json-result"];
    if (fullConv) args.push("--all");

    if (item.kind === "latest") {
      args.push("--latest");
    } else if (item.kind === "agent") {
      if (item.agentKey) args.push("--agent", item.agentKey);
      if (item.cwd) args.push("--cwd", item.cwd);
      if (item.address) args.push("--terminal", item.address);
    } else if (item.kind === "session") {
      args.push(item.session.path, "--agent", item.session.agent);
    } else if (item.kind === "screen") {
      args.push("--screen-only", "--terminal", item.terminal);
      if (item.cwd) args.push("--cwd", item.cwd);
    }

    this.busy = true;
    cx.notify();
    cx.spawn(async (cx) => {
      try {
        await this.runAndClose(args);
      } catch (err) {
        this.busy = false;
        notify({ title: "Markdown Preview failed", body: String(err?.message || err), level: "error" });
        cx.notify();
      }
    });
  }

  async runAndClose(args) {
    const res = await runAgentView(args, 20000);
    let info = null;
    try {
      info = JSON.parse(res.stdout.trim());
    } catch {}
    const detail = info
      ? `${(info.agent || "agent").toUpperCase()}${info.machine ? `@${info.machine}` : ""} · ${info.title}${info.hasMermaid ? " · Mermaid" : ""}${info.serverPort ? ` · :${info.serverPort}` : ""}`
      : "Opened live preview in browser";
    notify({ title: "Markdown Preview", body: detail, level: "success", timeout: 2500 });
    this.close();
  }

  badgeColor(t, key) {
    const name = AGENT_COLORS[key] || "accent";
    return t[name] || t.accent;
  }

  render() {
    const t = theme();
    const rows = this.rows();
    const pickable = rows.filter((r) => r.kind !== "head");
    if (this.at >= pickable.length) this.at = Math.max(0, pickable.length - 1);
    const sel = pickable[this.at] || null;

    const H = { head: 28, agent: 44, session: 52, latest: 44, screen: 44, file: 44, "stop-server": 44 };
    const tops = [];
    let y = 0;
    rows.forEach((r) => {
      tops.push(y);
      y += H[r.kind] ?? 44;
    });
    const total = y;
    const height = Math.min(380, this.listHeight || 380);
    const fixed = total > height;
    const maxScroll = Math.max(0, total - height);
    this.scroll = Math.max(0, Math.min(this.scroll, maxScroll));
    const si = sel ? rows.indexOf(sel) : -1;
    if (si >= 0) {
      if (tops[si] < this.scroll) this.scroll = tops[si];
      if (tops[si] + (H[sel.kind] ?? 44) > this.scroll + height) {
        this.scroll = tops[si] + (H[sel.kind] ?? 44) - height;
      }
    }

    const place = (el, i) =>
      fixed
        ? el
            .absolute()
            .left(0)
            .right(0)
            .top(tops[i] - this.scroll)
            .bottom(height - (tops[i] + (H[rows[i].kind] ?? 44) - this.scroll))
        : el;
    const visible = (i) =>
      !fixed || (tops[i] + (H[rows[i].kind] ?? 44) > this.scroll && tops[i] < this.scroll + height);

    const renderRow = (r) => {
      if (r.kind === "head") {
        return h_flex()
          .h(28)
          .px(10)
          .pt(8)
          .pb(2)
          .items_center()
          .text_size(11)
          .font_semibold()
          .text_color(t.dim)
          .child(r.title);
      }

      const on = r === sel;

      if (r.kind === "agent") {
        const c = this.badgeColor(t, r.agentKey);
        return h_flex()
          .id(r.id)
          .mx(4)
          .px(10)
          .h(44)
          .rounded(8)
          .gap(10)
          .items_center()
          .cursor_pointer()
          .when(on, (el) => el.bg(t.hover))
          .hover((s) => s.bg(t.hover))
          .on_click((_e, cx) => this.openItem(r, this.mode === "all", cx))
          .child(
            div()
              .flex_none()
              .px(6)
              .py(2)
              .rounded(5)
              .bg(c + "24")
              .text_size(10.5)
              .font_semibold()
              .text_color(c)
              .child(r.agentKey === "auto" ? "agent" : r.agentKey),
          )
          .child(
            v_flex()
              .flex_1()
              .min_w(0)
              .gap(1)
              .child(
                h_flex()
                  .gap(6)
                  .items_center()
                  .child(div().truncate().text_color(t.foreground).font_medium().child(r.title))
                  .when(r.focused, (el) =>
                    el.child(
                      div()
                        .flex_none()
                        .px(5)
                        .py(1)
                        .rounded(4)
                        .bg(t.accent + "24")
                        .text_size(10)
                        .text_color(t.accent)
                        .child("focused"),
                    ),
                  ),
              )
              .child(
                div()
                  .truncate()
                  .text_size(11)
                  .text_color(t.dim)
                  .child(`${r.where}${r.cwd ? " · " + shortPath(r.cwd) : ""}`),
              ),
          )
          .child(
            div()
              .id(`${r.id}-all`)
              .flex_none()
              .px(7)
              .py(3)
              .rounded(5)
              .border_1()
              .border_color(t.border)
              .text_size(11)
              .text_color(t.muted)
              .hover((s) => s.bg(t.raised).text_color(t.foreground))
              .on_click((_e, cx) => {
                cx.stop_propagation();
                this.openItem(r, true, cx);
              })
              .child("All"),
          );
      }

      if (r.kind === "session") {
        const s = r.session;
        const c = this.badgeColor(t, s.agent);
        return h_flex()
          .id(r.id)
          .mx(4)
          .px(10)
          .h(52)
          .rounded(8)
          .gap(10)
          .items_center()
          .cursor_pointer()
          .when(on, (el) => el.bg(t.hover))
          .hover((s) => s.bg(t.hover))
          .on_click((_e, cx) => this.openItem(r, this.mode === "all", cx))
          .child(
            div()
              .flex_none()
              .px(6)
              .py(2)
              .rounded(5)
              .bg(c + "24")
              .text_size(10.5)
              .font_semibold()
              .text_color(c)
              .child(s.agent),
          )
          .child(
            v_flex()
              .flex_1()
              .min_w(0)
              .gap(2)
              .child(
                h_flex()
                  .gap(6)
                  .items_center()
                  .child(div().flex_1().truncate().text_color(t.foreground).child(s.title))
                  .when(Boolean(s.machine), (el) =>
                    el.child(
                      div()
                        .flex_none()
                        .px(5)
                        .py(1)
                        .rounded(4)
                        .bg(t.ansi4 + "24")
                        .text_size(10)
                        .font_semibold()
                        .text_color(t.ansi4)
                        .child(s.machine),
                    ),
                  )
                  .when(s.hasMermaid, (el) =>
                    el.child(
                      div()
                        .flex_none()
                        .px(5)
                        .py(1)
                        .rounded(4)
                        .bg(t.ansi6 + "26")
                        .text_size(10)
                        .font_semibold()
                        .text_color(t.ansi6)
                        .child("Mermaid"),
                    ),
                  )
                  .when(s.cwdMatch, (el) =>
                    el.child(
                      div()
                        .flex_none()
                        .px(5)
                        .py(1)
                        .rounded(4)
                        .bg(t.accent + "20")
                        .text_size(10)
                        .text_color(t.accent)
                        .child("cwd"),
                    ),
                  ),
              )
              .child(
                div()
                  .truncate()
                  .text_size(11)
                  .text_color(t.dim)
                  .child(
                    `${s.modified} · ${s.assistantCount} res${s.cwd ? " · " + shortPath(s.cwd) : ""}`,
                  ),
              ),
          )
          .child(
            div()
              .id(`${r.id}-all`)
              .flex_none()
              .px(7)
              .py(3)
              .rounded(5)
              .border_1()
              .border_color(t.border)
              .text_size(11)
              .text_color(t.muted)
              .hover((s) => s.bg(t.raised).text_color(t.foreground))
              .on_click((_e, cx) => {
                cx.stop_propagation();
                this.openItem(r, true, cx);
              })
              .child("All"),
          );
      }

      // latest, screen, file, or stop-server action
      const tag =
        r.kind === "latest"
          ? "live"
          : r.kind === "screen"
            ? "screen"
            : r.kind === "stop-server"
              ? "stop"
              : "file";
      const c = this.badgeColor(
        t,
        r.kind === "latest" || r.kind === "stop-server"
          ? "server"
          : r.kind === "screen"
            ? "terminal"
            : "markdown",
      );
      return h_flex()
        .id(r.id)
        .mx(4)
        .px(10)
        .h(44)
        .rounded(8)
        .gap(10)
        .items_center()
        .cursor_pointer()
        .when(on, (el) => el.bg(t.hover))
        .hover((s) => s.bg(t.hover))
        .on_click((_e, cx) => this.openItem(r, r.kind === "latest" ? this.mode === "all" : false, cx))
        .child(
          div()
            .flex_none()
            .px(6)
            .py(2)
            .rounded(5)
            .bg(c + "24")
            .text_size(10.5)
            .font_semibold()
            .text_color(c)
            .child(tag),
        )
        .child(
          v_flex()
            .flex_1()
            .min_w(0)
            .gap(1)
            .child(div().truncate().text_color(t.foreground).child(r.title))
            .child(div().truncate().text_size(11).text_color(t.dim).child(r.sub)),
        );
    };

    const modeBtn = (id, value, label) => {
      const active = this.mode === value;
      return div()
        .id(id)
        .px(9)
        .py(3)
        .rounded(6)
        .text_size(11.5)
        .cursor_pointer()
        .when(active, (el) => el.bg(t.accent + "28").text_color(t.accent).font_semibold())
        .when(!active, (el) => el.text_color(t.muted).hover((s) => s.bg(t.hover).text_color(t.foreground)))
        .on_click((_e, cx) => {
          this.mode = value;
          cx.notify();
        })
        .child(label);
    };

    return v_flex()
      .id("md-preview-picker")
      .track_focus(this.handle)
      .w_full()
      .min_h(0)
      .p(18)
      .gap(10)
      .bg(t.popover)
      .text_size(13)
      .on_key_down((e, cx) => {
        const k = e.key;
        if (k === "escape") return this.close();
        if (k === "down" || (k === "n" && e.modifiers.control)) {
          if (pickable.length) this.at = (this.at + 1) % pickable.length;
        } else if (k === "up" || (k === "p" && e.modifiers.control)) {
          if (pickable.length) this.at = (this.at + pickable.length - 1) % pickable.length;
        } else if (k === "tab") {
          this.mode = this.mode === "single" ? "all" : "single";
        } else {
          return;
        }
        cx.stop_propagation();
        cx.notify();
      })
      .child(
        h_flex()
          .items_center()
          .gap(8)
          .child(
            div()
              .flex_1()
              .text_size(15)
              .font_semibold()
              .text_color(t.foreground)
              .child("Markdown & Mermaid Preview"),
          )
          .child(
            h_flex()
              .p(2)
              .rounded(8)
              .bg(t.background)
              .border_1()
              .border_color(t.border)
              .gap(2)
              .child(modeBtn("mp-mode-single", "single", "Latest"))
              .child(modeBtn("mp-mode-all", "all", "Full")),
          )
          .child(
            div()
              .id("mp-esc")
              .px(6)
              .py(2)
              .rounded(5)
              .text_size(11)
              .text_color(t.dim)
              .cursor_pointer()
              .hover((s) => s.bg(t.hover).text_color(t.foreground))
              .on_click(() => this.close())
              .child("Esc"),
          ),
      )
      .child(
        h_flex()
          .h(36)
          .flex_none()
          .px(10)
          .gap(8)
          .items_center()
          .rounded(9)
          .border_1()
          .border_color(t.accent)
          .bg(t.background)
          .child(svg("mods/workspace-chrome/search.svg").size(15).text_color(t.dim))
          .child(Input.new(this.input).flex_1().h_full().text_size(12.8).text_color(t.foreground)),
      )
      .when(Boolean(this.error), (el) =>
        el.child(
          div()
            .px(10)
            .py(6)
            .rounded(6)
            .bg(t.blocked + "22")
            .text_size(11.5)
            .text_color(t.blocked)
            .child(this.error),
        ),
      )
      .when(this.busy, (el) =>
        el.child(
          h_flex()
            .px(10)
            .py(6)
            .gap(8)
            .items_center()
            .text_size(12)
            .text_color(t.accent)
            .child(svg("mods/workspace-chrome/spinner.svg").size(13).text_color(t.accent).spin(900))
            .child("Generating HTML preview…"),
        ),
      )
      .when(this.loading && !rows.length, (el) =>
        el.child(
          h_flex()
            .px(10)
            .py(18)
            .gap(8)
            .items_center()
            .justify_center()
            .text_size(12.5)
            .text_color(t.dim)
            .child(svg("mods/workspace-chrome/spinner.svg").size(13).text_color(t.dim).spin(900))
            .child("Scanning sessions…"),
        ),
      )
      .when(rows.length > 0, (el) =>
        el.child(
          v_flex()
            .id("mp-list")
            .on_size_change((size, cx) => {
              this.listHeight = size.height / settings().zoom;
              cx.notify();
            })
            .h(Math.min(380, total))
            .min_h(0)
            .when(fixed, (l) =>
              l.overflow_hidden().on_scroll_wheel((e, cx) => {
                this.scroll = Math.max(0, Math.min(this.scroll - e.delta.y, maxScroll));
                while (this.at < pickable.length - 1 && tops[rows.indexOf(pickable[this.at])] < this.scroll) {
                  this.at++;
                }
                while (
                  this.at > 0 &&
                  tops[rows.indexOf(pickable[this.at])] + (H[pickable[this.at].kind] ?? 44) > this.scroll + height
                ) {
                  this.at--;
                }
                cx.notify();
              }),
            )
            .children(rows.map((r, i) => (visible(i) ? place(renderRow(r), i) : null)).filter(Boolean)),
        ),
      )
      .child(
        h_flex()
          .pt(6)
          .border_t(1)
          .border_color(t.border)
          .justify_between()
          .text_size(11)
          .text_color(t.dim)
          .child("Enter: Open in browser · Tab: Latest / Full · ↑↓: Select")
          .child(
            this.loading
              ? "Refreshing…"
              : `${this.sessions.length} sessions${this.serverStatus?.running ? ` · server :${this.serverStatus.health?.port || 47821}` : ""}`,
          ),
      );
  }
}
