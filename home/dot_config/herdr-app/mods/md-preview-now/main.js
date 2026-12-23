// One-shot quick preview: opens the focused agent's latest Markdown / Mermaid
// response on the live local preview server (reloadable + hc send reply), posts a toast, and closes.

import { View, div, svg } from "gpui-kit";
import { h_flex } from "gpui-base";
import {
  exec,
  home,
  window,
  focused,
  panes,
  agents,
  theme,
  props,
  closeOverlay,
  notify,
  checking,
} from "herdr";

const KNOWN_AGENT_KEYS = new Map([
  ["pi", "pi"],
  ["pi-coding-agent", "pi"],
  ["antigravity", "agy"],
  ["agy", "agy"],
  ["claude", "claude"],
  ["claude-code", "claude"],
  ["codex", "codex"],
]);

function mapAgentKey(key, app) {
  for (const raw of [app, key]) {
    if (!raw) continue;
    const mapped = KNOWN_AGENT_KEYS.get(String(raw).toLowerCase());
    if (mapped) return mapped;
  }
  return "auto";
}

function isWindows() {
  const platform = window()?.platform;
  if (platform) return platform === "windows";
  return home().includes("\\");
}

async function runAgentView(args) {
  const h = home();
  const attempts = isWindows()
    ? [
        ["python", [`${h}\\bin\\agent-view`, ...args]],
        ["cmd.exe", ["/c", `${h}\\bin-win\\agent-view.cmd`, ...args]],
      ]
    : [
        ["python3", [`${h}/bin/agent-view`, ...args]],
        [`${h}/bin/agent-view`, args],
      ];

  let lastErr = null;
  for (const [cmd, cmdArgs] of attempts) {
    try {
      const res = await exec(cmd, cmdArgs, { timeout: 20000 });
      if (res.code === 0) return res;
      lastErr = new Error((res.stderr || res.stdout || `${cmd} exited with ${res.code}`).trim());
      if ((res.stderr || "").includes("agent-view:")) throw lastErr;
    } catch (err) {
      lastErr = err;
      if (String(err?.message || "").includes("agent-view:")) throw err;
    }
  }
  throw lastErr || new Error("Failed to execute agent-view");
}

function resolveTargetArgs() {
  const f = focused();
  const allPanes = panes();
  const allAgents = agents();
  const pane = f?.pane ? allPanes.find((p) => p.pane === f.pane) : allPanes.find((p) => p.focused);

  let agentKey = mapAgentKey(pane?.program?.key, pane?.app);
  let terminal = f?.terminal || pane?.terminal || f?.agent || null;
  let cwd = f?.cwd || pane?.cwd || null;
  let label = pane?.name || pane?.program?.name || "agent";

  if (agentKey === "auto" && terminal) {
    const focusedAgent = allAgents.find((a) => a.address === terminal);
    if (focusedAgent) {
      agentKey = mapAgentKey(focusedAgent.program?.key, focusedAgent.app);
      const agentPane = allPanes.find((p) => p.pane === focusedAgent.pane);
      if (!cwd && agentPane?.cwd) cwd = agentPane.cwd;
      label = focusedAgent.pane_name || focusedAgent.program?.name || focusedAgent.address;
    }
  }

  if (agentKey === "auto" && f?.tab) {
    const tabAgent = allAgents.find((a) => a.tab === f.tab);
    if (tabAgent) {
      agentKey = mapAgentKey(tabAgent.program?.key, tabAgent.app);
      terminal = tabAgent.address;
      const agentPane = allPanes.find((p) => p.pane === tabAgent.pane);
      if (agentPane?.cwd) cwd = agentPane.cwd;
      label = tabAgent.pane_name || tabAgent.program?.name || tabAgent.address;
    }
  }

  const args = ["--json-result"];
  if (agentKey !== "auto" || cwd || terminal) {
    args.push("--agent", agentKey);
    if (cwd) args.push("--cwd", cwd);
    if (terminal) args.push("--terminal", terminal);
  } else {
    args.push("--latest");
  }
  return { args, label };
}

export default class MdPreviewNow extends View {
  init(_props, cx) {
    const target = resolveTargetArgs();
    this.label = target.label;

    if (checking()) return;

    const overlayId = props()?.overlay;
    cx.spawn(async () => {
      try {
        const res = await runAgentView(target.args);
        let info = null;
        try {
          info = JSON.parse(res.stdout.trim());
        } catch {}
        const detail = info
          ? `${(info.agent || "agent").toUpperCase()}${info.machine ? `@${info.machine}` : ""} · ${info.title}${info.hasMermaid ? " · Mermaid" : ""}${info.serverPort ? ` · :${info.serverPort}` : ""}`
          : "Opened live preview in browser";
        notify({ title: "Markdown Preview", body: detail, level: "success", timeout: 2500 });
      } catch (err) {
        notify({
          title: "Markdown Preview failed",
          body: String(err?.message || err),
          level: "error",
          timeout: 4500,
        });
      } finally {
        if (overlayId) closeOverlay(overlayId);
      }
    });
  }

  render() {
    const t = theme();
    return h_flex()
      .id("md-preview-now")
      .size_full()
      .px(16)
      .gap(10)
      .items_center()
      .bg(t.popover)
      .text_size(13)
      .text_color(t.foreground)
      .child(svg("mods/workspace-chrome/spinner.svg").size(14).text_color(t.accent).spin(900))
      .child(div().flex_1().truncate().child(`Opening preview for ${this.label}…`));
  }
}
