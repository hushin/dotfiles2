import { exec, home, window, focused, panes, agents } from "herdr";

const KNOWN_AGENT_KEYS = new Map([
  ["pi", "pi"],
  ["pi-coding-agent", "pi"],
  ["antigravity", "agy"],
  ["agy", "agy"],
  ["claude", "claude"],
  ["claude-code", "claude"],
  ["codex", "codex"],
]);

export function mapAgentKey(key, app) {
  for (const raw of [app, key]) {
    if (!raw) continue;
    const mapped = KNOWN_AGENT_KEYS.get(String(raw).toLowerCase());
    if (mapped) return mapped;
  }
  return "auto";
}

export function isWindows() {
  const platform = window()?.platform;
  if (platform) return platform === "windows";
  return home().includes("\\");
}

export async function runAgentView(args, timeout = 20000) {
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
      const res = await exec(cmd, cmdArgs, { timeout });
      if (res.code === 0) return res;
      lastErr = new Error((res.stderr || res.stdout || `${cmd} exited with ${res.code}`).trim());
      // If script ran and reported a logical error (not missing binary), stop trying fallbacks
      if ((res.stderr || "").includes("agent-view:")) throw lastErr;
    } catch (err) {
      lastErr = err;
      if (String(err?.message || "").includes("agent-view:")) throw err;
    }
  }
  throw lastErr || new Error("Failed to execute agent-view");
}

export function resolveFocusedContext() {
  const f = focused();
  const allPanes = panes();
  const allAgents = agents();

  const pane = f?.pane ? allPanes.find((p) => p.pane === f.pane) : allPanes.find((p) => p.focused);
  const terminal = f?.terminal || pane?.terminal || f?.agent || null;
  const cwd = f?.cwd || pane?.cwd || null;

  let agentKey = mapAgentKey(pane?.program?.key, pane?.app);

  let targetTerminal = terminal;
  let targetCwd = cwd;
  let label = pane?.name || pane?.program?.name || "Focused Pane";

  // If focused terminal is an agent (e.g. layout terminal block without pane)
  if (agentKey === "auto" && terminal) {
    const focusedAgent = allAgents.find((a) => a.address === terminal);
    if (focusedAgent) {
      agentKey = mapAgentKey(focusedAgent.program?.key, focusedAgent.app);
      targetTerminal = focusedAgent.address;
      const agentPane = allPanes.find((p) => p.pane === focusedAgent.pane);
      if (!targetCwd && agentPane?.cwd) targetCwd = agentPane.cwd;
      label = focusedAgent.pane_name || focusedAgent.program?.name || focusedAgent.address;
    }
  }

  // If the focused pane is a shell, check if an agent lives in the same tab
  if (agentKey === "auto" && f?.tab) {
    const tabAgent = allAgents.find((a) => a.tab === f.tab);
    if (tabAgent) {
      agentKey = mapAgentKey(tabAgent.program?.key, tabAgent.app);
      targetTerminal = tabAgent.address;
      const agentPane = allPanes.find((p) => p.pane === tabAgent.pane);
      if (agentPane?.cwd) targetCwd = agentPane.cwd;
      label = tabAgent.pane_name || tabAgent.program?.name || tabAgent.address;
    }
  }

  return {
    agentKey,
    terminal: targetTerminal,
    cwd: targetCwd,
    label,
    focusedTerminal: terminal,
    focusedCwd: cwd,
  };
}

export function shortPath(p) {
  if (!p) return "";
  const h = home();
  const normP = p.replace(/\\/g, "/");
  const normH = h.replace(/\\/g, "/");
  if (normP.toLowerCase() === normH.toLowerCase()) return "~";
  if (normP.toLowerCase().startsWith(normH.toLowerCase() + "/")) {
    return "~" + normP.slice(normH.length);
  }
  return normP;
}
