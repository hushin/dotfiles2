---
name: view
description: >-
  Open the latest agy Markdown response (or full conversation / a Markdown file) as readable HTML in the browser via `agy-view`. Use when the user runs `/view` or asks to open/view a long response or Markdown in HTML/browser.
---

# View Response in Browser

Render the current conversation's response as HTML and open it with `agy-view`.

## Procedure

1. Run `agy-view` immediately without emitting explanatory prose beforehand:
   - Default (latest response of the current conversation): `agy-view`
   - Full conversation requested: `agy-view --all`
   - Earlier response requested: `agy-view -n <N>` (2 = previous, etc.)
   - Specific Markdown file requested: `agy-view <path>`
   `agy-view` automatically targets the current session via `ANTIGRAVITY_CONVERSATION_ID`.
2. If `agy-view` fails in the sandbox (e.g., command not found, `~/bin` / Python access denied, or browser launch blocked on WSL/Windows/macOS), retry the same `agy-view` command with `BypassSandbox: true`.
3. Reply in one line with the generated HTML file path.
