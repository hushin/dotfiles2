#!/usr/bin/env node
// Antigravity CLI custom statusLine (cross-platform: Linux / macOS / Windows)
// Based on official Antigravity statusline.sh with mode, cache hit rate, and quota gauges.

import { execFileSync } from "node:child_process";
import fs from "node:fs";

// ─── ANSI Helpers (Standard 16-color palette) ────────────────────────────────
const R = "\x1b[0m";
const B = "\x1b[1m";
const D = "\x1b[2m";
const I = "\x1b[3m";

const FG_RED = "\x1b[31m";
const FG_GREEN = "\x1b[32m";
const FG_YELLOW = "\x1b[33m";
const FG_BLUE = "\x1b[34m";
const FG_MAGENTA = "\x1b[35m";
const FG_CYAN = "\x1b[36m";
const FG_WHITE = "\x1b[37m";

const FG_GRAY = "\x1b[90m";
const FG_BRIGHT_RED = "\x1b[91m";
const FG_BRIGHT_GREEN = "\x1b[92m";
const FG_BRIGHT_YELLOW = "\x1b[93m";
const FG_BRIGHT_BLUE = "\x1b[94m";
const FG_BRIGHT_MAGENTA = "\x1b[95m";
const FG_BRIGHT_CYAN = "\x1b[96m";
const FG_BRIGHT_WHITE = "\x1b[97m";

const NUM_COLOR = `${FG_BRIGHT_WHITE}${B}`;

// ─── Helpers ─────────────────────────────────────────────────────────────────
function clean(val) {
  if (val == null) return "";
  return String(val).replace(/[\r\n]+/g, " ");
}

function makeBar(pct, len, color) {
  const clamped = Math.max(0, Math.min(100, pct));
  const filled = Math.floor((clamped * len) / 100);
  const rem = (clamped * len) % 100;
  let bar = "";
  for (let i = 0; i < len; i++) {
    if (i < filled) {
      bar += "█";
    } else if (i === filled) {
      if (rem >= 75) bar += "▓";
      else if (rem >= 50) bar += "▒";
      else if (rem >= 25) bar += "░";
      else bar += "·";
    } else {
      bar += "·";
    }
  }
  return `${color}${bar}${R}`;
}

function fmtDuration(sec) {
  if (sec <= 0) return "";
  const d = Math.floor(sec / 86400);
  const h = Math.floor((sec % 86400) / 3600);
  const m = Math.floor((sec % 3600) / 60);
  if (d > 0) return `${d}d${h}h`;
  if (h > 0) return `${h}h${String(m).padStart(2, "0")}m`;
  return `${m}m`;
}

function visLen(str) {
  const plain = str.replace(/\x1b\[[0-9;]*m/g, "");
  return [...plain].length;
}

// ─── Parse JSON from stdin ───────────────────────────────────────────────────
let data = {};
try {
  const raw = fs.readFileSync(0, "utf8").trim();
  if (raw) {
    const parsed = JSON.parse(raw);
    if (parsed && typeof parsed === "object") data = parsed;
  }
} catch {
  // Ignore empty or malformed stdin
}

const state = clean(data.agent_state || "idle");
const cycleMode = clean(data.cycle_mode || "");
const vimMode = clean(data.vim?.mode || "");
const model = clean(data.model?.display_name || data.model?.id || "");
const modelLc = model.toLowerCase();
const effort = clean(data.model?.effort || "");
const cwd = clean(data.workspace?.current_dir || data.cwd || "");
let vcsBranch = clean(data.vcs?.branch || "");
let vcsDirty =
  data.vcs?.dirty === true ? "true" : data.vcs?.dirty === false ? "false" : "";
const sandbox = data.sandbox?.enabled === true;

const usedPctNum = Number(data.context_window?.used_percentage ?? 0);
const usedPct = Number.isFinite(usedPctNum) ? usedPctNum : 0;
const pctFmt = usedPct.toFixed(1);
const pctInt = Math.trunc(usedPct);

let cachePct = -1;
const cu = data.context_window?.current_usage ?? null;
if (cu && typeof cu === "object") {
  const tot =
    (cu.input_tokens ?? 0) +
    (cu.cache_read_input_tokens ?? 0) +
    (cu.cache_creation_input_tokens ?? 0);
  if (tot > 0) {
    cachePct = Math.round(((cu.cache_read_input_tokens ?? 0) * 100) / tot);
  }
}

const artifacts = data.artifact_count ?? 0;
const subagentsArr = Array.isArray(data.subagents) ? data.subagents : [];
const subagents = subagentsArr.length;
const subagentsRunning = subagentsArr.filter(
  (s) => s?.status === "running",
).length;
const bgTasks = data.task_count ?? 0;

const colsNum = Math.floor(Number(data.terminal_width ?? 80));
const cols = Number.isFinite(colsNum) && colsNum > 0 ? colsNum : 80;

// ─── State Indicator ─────────────────────────────────────────────────────────
let S;
switch (state) {
  case "idle":
    S = `${FG_BRIGHT_GREEN}${B}● READY${R}`;
    break;
  case "thinking":
    S = `${FG_BRIGHT_YELLOW}${B}◆ THINKING${R}`;
    break;
  case "working":
    S = `${FG_BRIGHT_CYAN}${B}⚙ WORKING${R}`;
    break;
  case "tool_use":
    S = `${FG_BRIGHT_MAGENTA}${B}🔧 TOOL${R}`;
    break;
  case "reviewing":
    S = `${FG_BRIGHT_YELLOW}${B}👀 REVIEW${R}`;
    break;
  case "authenticating":
    S = `${FG_BRIGHT_YELLOW}${B}🔑 AUTH${R}`;
    break;
  case "initializing":
    S = `${FG_BRIGHT_WHITE}${B}⏳ INIT${R}`;
    break;
  case "error":
    S = `${FG_BRIGHT_RED}${B}✖ ERROR${R}`;
    break;
  default:
    S = `${FG_WHITE}${B}⏳ ${state.toUpperCase()}${R}`;
    break;
}

// ─── Mode Badges (cycle_mode & vim) ──────────────────────────────────────────
let MODE = "";
if (cycleMode) {
  switch (cycleMode) {
    case "auto":
      MODE = ` ${FG_BRIGHT_CYAN}[auto]${R}`;
      break;
    case "plan":
      MODE = ` ${FG_BRIGHT_BLUE}[plan]${R}`;
      break;
    case "accept-edits":
      MODE = ` ${FG_BRIGHT_MAGENTA}[accept-edits]${R}`;
      break;
    default:
      MODE = ` ${FG_YELLOW}[${cycleMode}]${R}`;
      break;
  }
}
if (vimMode) {
  MODE += ` ${FG_BRIGHT_YELLOW}[${vimMode}]${R}`;
}

// ─── Model (+ effort if not already in display name) ─────────────────────────
let M = "";
if (model) {
  let modelDisp = model;
  if (effort && !modelLc.includes(`(${effort.toLowerCase()})`)) {
    modelDisp = `${model} (${effort})`;
  }
  M = `${FG_GRAY} ╱ ${FG_BRIGHT_MAGENTA}${I}${modelDisp}${R}`;
}

// ─── VCS Branch (with git fallback if vcs.branch is omitted) ─────────────────
if (!vcsBranch && cwd) {
  try {
    if (fs.statSync(cwd).isDirectory()) {
      const gitOpts = {
        encoding: "utf8",
        stdio: ["ignore", "pipe", "ignore"],
        timeout: 1000,
        windowsHide: true,
      };
      try {
        vcsBranch = execFileSync(
          "git",
          ["-C", cwd, "symbolic-ref", "--short", "-q", "HEAD"],
          gitOpts,
        ).trim();
      } catch {
        try {
          vcsBranch = execFileSync(
            "git",
            ["-C", cwd, "rev-parse", "--short", "HEAD"],
            gitOpts,
          ).trim();
        } catch {
          vcsBranch = "";
        }
      }
      if (vcsBranch && !vcsDirty) {
        try {
          execFileSync("git", ["-C", cwd, "diff-index", "--quiet", "HEAD", "--"], {
            stdio: "ignore",
            timeout: 1000,
            windowsHide: true,
          });
          vcsDirty = "false";
        } catch {
          vcsDirty = "true";
        }
      }
    }
  } catch {
    // Ignore invalid cwd or missing git
  }
}

let V = "";
if (vcsBranch) {
  if (vcsDirty === "true") {
    V = `${FG_GRAY} ╱ ${FG_BRIGHT_RED}${vcsBranch}${FG_BRIGHT_YELLOW}*${R}`;
  } else {
    V = `${FG_GRAY} ╱ ${FG_BRIGHT_BLUE}${vcsBranch}${R}`;
  }
}

// ─── Context Bar ─────────────────────────────────────────────────────────────
const ctxBarColor =
  pctInt >= 90
    ? FG_BRIGHT_RED
    : pctInt >= 60
      ? FG_BRIGHT_YELLOW
      : FG_BRIGHT_WHITE;

const CTX = `${FG_GRAY}ctx ${makeBar(pctInt, 10, ctxBarColor)} ${NUM_COLOR}${pctFmt}%${R}`;
const CTX_NARROW = `${FG_GRAY}ctx ${makeBar(pctInt, 8, ctxBarColor)} ${NUM_COLOR}${pctInt}%${R}`;

// ─── Cache Hit Rate ──────────────────────────────────────────────────────────
let CACHE_FMT;
if (cachePct >= 0) {
  const cacheColor =
    cachePct >= 75
      ? FG_BRIGHT_GREEN
      : cachePct >= 40
        ? FG_BRIGHT_YELLOW
        : FG_BRIGHT_RED;
  CACHE_FMT = `${FG_GRAY}cache ${cacheColor}${B}${cachePct}%${R}`;
} else {
  CACHE_FMT = `${FG_GRAY}cache ${D}--${R}`;
}

// ─── Quota Gauges ────────────────────────────────────────────────────────────
const DOT = `${FG_GRAY} · ${R}`;
let QUOTA_FULL = "";
let QUOTA_NARROW = "";

if (data.quota && typeof data.quota === "object") {
  const allQ = Object.entries(data.quota).filter(
    ([, v]) => v && v.disabled !== true && v.remaining_fraction != null,
  );

  let selectedQ = allQ;
  if (modelLc.includes("gemini")) {
    const sub = allQ.filter(([k]) => k.toLowerCase().startsWith("gemini"));
    if (sub.length > 0) selectedQ = sub;
  } else if (modelLc !== "") {
    const sub = allQ.filter(([k]) => k.toLowerCase().startsWith("3p"));
    if (sub.length > 0) selectedQ = sub;
  }

  const nowMs = Date.now();
  const normalizedQ = selectedQ
    .map(([key, val]) => {
      let sec = 0;
      if (val.reset_in_seconds != null) {
        sec = Math.floor(Number(val.reset_in_seconds));
      } else if (val.reset_time != null) {
        const parsed = Date.parse(val.reset_time);
        if (Number.isFinite(parsed)) {
          sec = Math.floor((parsed - nowMs) / 1000);
        }
      }
      if (!Number.isFinite(sec) || sec < 0) sec = 0;

      let lbl;
      if (key === "gemini-5h" || key === "3p-5h") {
        lbl = "5h";
      } else if (key === "gemini-weekly" || key === "3p-weekly") {
        lbl = "7d";
      } else {
        lbl = key.replace(/^(gemini|3p)-/, "").replace(/-weekly$/, "-7d");
      }
      lbl = clean(lbl);

      const used = Math.max(
        0,
        Math.min(100, Math.round((1 - Number(val.remaining_fraction)) * 100)),
      );
      return { key, lbl, used, sec };
    })
    .sort((a, b) => {
      const sa = a.sec > 0 ? a.sec : 999999999;
      const sb = b.sec > 0 ? b.sec : 999999999;
      if (sa !== sb) return sa - sb;
      return a.key < b.key ? -1 : a.key > b.key ? 1 : 0;
    });

  for (const { lbl, used, sec } of normalizedQ) {
    const qColor =
      used >= 90
        ? FG_BRIGHT_RED
        : used >= 75
          ? FG_BRIGHT_YELLOW
          : FG_BRIGHT_GREEN;

    const qBar = makeBar(used, 6, qColor);
    const qReset = fmtDuration(sec);

    let qPart = `${FG_GRAY}${lbl} ${qBar} ${qColor}${B}${used}%${R}`;
    const qPartNarrow = `${FG_GRAY}${lbl} ${qColor}${used}%${R}`;
    if (qReset) {
      qPart += ` ${FG_GRAY}↻${qReset}${R}`;
    }

    QUOTA_FULL += `${DOT}${qPart}`;
    QUOTA_NARROW += `${DOT}${qPartNarrow}`;
  }
}

// ─── Counts & Sandbox Badge ──────────────────────────────────────────────────
const ART_FMT = `${FG_GRAY}artifacts ${NUM_COLOR}${artifacts}${R}`;
const SUB_FMT =
  subagentsRunning > 0
    ? `${FG_GRAY}subagents ${FG_BRIGHT_CYAN}${B}${subagents}${R}`
    : `${FG_GRAY}subagents ${NUM_COLOR}${subagents}${R}`;
const BG_FMT = `${FG_GRAY}tasks ${NUM_COLOR}${bgTasks}${R}`;
const SB = sandbox
  ? `${FG_GRAY}sandbox ${FG_BRIGHT_GREEN}${B}ON${R}`
  : `${FG_GRAY}sandbox off${R}`;

// ─── Assemble Segments ───────────────────────────────────────────────────────
const HEAD = `${S}${MODE}${M}${V}`;
const METRICS = `${CTX}${DOT}${CACHE_FMT}${QUOTA_FULL}`;
const META = `${ART_FMT}${DOT}${SUB_FMT}${DOT}${BG_FMT}${DOT}${SB}`;
const FULL_LINE2 = `${METRICS}${DOT}${META}`;

// ─── Adaptive Layout by Terminal Width ───────────────────────────────────────
const lenHead = visLen(HEAD);
const lenMetrics = visLen(METRICS);
const lenMeta = visLen(META);
const lenFullLine2 = visLen(FULL_LINE2);

let output = "";
if (cols >= 80 && 3 + lenFullLine2 + 2 <= cols) {
  // Wide / Medium-wide: classic 2-line box
  output = `${FG_GRAY}╭─${R} ${HEAD}\n${FG_GRAY}╰─${R} ${FULL_LINE2}\n`;
} else if (
  cols >= 80 &&
  3 + lenHead + 3 + lenMeta + 2 <= cols &&
  3 + lenMetrics + 2 <= cols
) {
  // Medium (balanced 2-line box): meta on line 1, ctx/cache/quota on line 2
  output = `${FG_GRAY}╭─${R} ${HEAD}${DOT}${META}\n${FG_GRAY}╰─${R} ${METRICS}\n`;
} else if (cols >= 80) {
  // Medium (3-line box fallback when metrics + meta are wide)
  output =
    `${FG_GRAY}╭─${R} ${HEAD}\n` +
    `${FG_GRAY}│ ${R} ${METRICS}\n` +
    `${FG_GRAY}╰─${R} ${META}\n`;
} else {
  // Narrow (< 80 cols): compact 2-line, minimal chrome
  output = `${S}${MODE}${M}\n${CTX_NARROW}${DOT}${CACHE_FMT}${QUOTA_NARROW}${DOT}${BG_FMT}\n`;
}

process.stdout.write(output);
