# Debugging compiled Delphi executables — rdbg

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

For debugging **compiled Delphi executables** (crashes, exceptions, wrong runtime state) the agent uses the **`rdbg-debugger`** plugin (MCP server + `rdbg` daemon). It drives a real debugger over MCP tools: launch/attach, breakpoints, exception filters, frame walking, and RTTI inspection of live object state — returning a `Unit.pas:line` diagnosis. Use it whenever a bug is only observable at runtime and source-reading alone won't localize it.

`rdbg` by Damian Nikodem (sundaymorning.app) is a standalone debugger on the Windows Debug API — **not** IDE remote-control, and a PAServer replacement aimed at agents/CLI/CI. The **Production stream is MIT-licensed binaries, free (incl. commercial) — but closed-source** (no public repo, not self-buildable). Verified against Delphi 13 targets. License caveat: the download bundles no LICENSE text — secure one before *redistributing* the binaries.

### 12.0 Where to find it — skill & binaries

**Skill / plugin:** installed as the Claude Code plugin **`rdbg-debugger`** (marketplace: `rdbg`). Skills surface as `rdbg-debugger:*` (`delphi-debugging-workflow`, `exception-triage`, `delphi-rtti-inspection`, `gui-bug-reproduction`, `vcl-self-discovery`, `install-help`, `start-daemon`, `status`) and the `delphi-bug-hunter` subagent. Run `/rdbg-debugger:status` to check daemon connectivity, `/rdbg-debugger:install-help` for the full install path. Update via `/plugin marketplace update rdbg`.

**Binaries — free, no login** (shortcut, if `C:\rdbg\bin\` is empty). The `plugin_zip` ships the daemons + bridge + CLI (`rdbgd64.exe`, `rdbgd32.exe`, `rdbg-mcp.exe`, `rdbgc.exe`, `rdbgui.exe`); unzip to `C:\rdbg\`:

```bash
curl -L "https://sundaymorning.app/rdbg/api/download.php?asset=plugin_zip" -o plugin.zip
unzip -o plugin.zip -d C:/rdbg
```

The plugin's own `.mcp.json` expects the binaries under `${CLAUDE_PLUGIN_ROOT}/bin/` (the download delivers them there); `C:\rdbg\bin\` is the fallback for the manual daemon variant. The free URL is "latest", not versioned — **pin/archive the binary version** for reproducible/redistributed setups.

### 12.1 Requirements

| # | Requirement |
|---|---|
| 1 | **Windows 10/11 x64**, `rdbg` binaries under `C:\rdbg\bin\` (`rdbgd64.exe`, `rdbgd32.exe`, `rdbg-mcp.exe`, `rdbgc.exe`) |
| 2 | **Target EXE built with `.map` (detailed) + debug info in EXE (`-V`)** — otherwise no named locals / no source-line breakpoints. A dedicated `RemoteDebug`/`Debug` build config that sets `DCC_MapFile=3` + `DCC_DebugInfoInExe=true` is ideal |
| 3 | **Daemon bitness must match the target:** Win32 EXE → `rdbgd32`; Win64 EXE → `rdbgd64`. A mismatch yields `wrong_arch` |
| 4 | For **GUI capture** (`capture_window`/`screenshot_desktop`): Claude Code started from the **interactive desktop**, not Session 0 (else blank pixels). Not needed for pure backend debugging (breakpoints/exceptions/RTTI) |

If the binaries are missing, fetch them free (see §12.0 for the download shortcut, or the `rdbg-debugger:install-help` skill); the MCP server auto-starts the daemon (`auto_start_daemon=true`, detached).

### 12.2 How to use — prefer the subagent

For any multi-step investigation (>~20 tool calls), **dispatch the `delphi-bug-hunter` subagent** instead of driving the debugger from the main thread. Give it a high-level task ("find why `X.exe` crashes on route/action Y") plus the suspected unit/exception class if known; it encapsulates the debugger rhythm and returns a tight `Class @ Unit.pas:line` diagnosis. The `rdbg-debugger:*` skills (`delphi-debugging-workflow`, `exception-triage`, `delphi-rtti-inspection`, `gui-bug-reproduction`, `vcl-self-discovery`) document the individual workflows.

**Attach vs. launch:**
- **`attach`** to an already-running process (servers/services): don't click — attach, set a source breakpoint at the suspect line, then trigger the code path externally (e.g. an HTTP request). Use **`detach`** when done — the process keeps running.
- **`launch`** to start the EXE fresh under the debugger — use when the bug happens at startup/initialization.

**Catch exceptions systematically** — before `continue`, set a catch-all (`set_breakpoint(kind="symbol", symbol="kernelbase!RaiseException")`) and filter: `set_exception_filter(first_chance=false)` for real (uncaught) crashes only, or omit the filter to see where a first-chance exception gets swallowed; narrow by class via `set_exception_filter(classes=[...])`.

### 12.3 Core rhythm & gotchas (binding for the agent)

- **Drain events after every control command.** After each state-changing call (`launch`/`attach`/`continue`/`step_*`/`run_to`/`interrupt`), immediately call **`events(timeout_ms=…)`**. The synchronous reply is only an ACK — the real result (`paused`, `breakpoint_hit`, `exception`, `exit_process`) arrives asynchronously. Skipping this blocks/fails the next call.
- **Inspect only while paused.** RTTI walks (`inspect_object`, `get_self`, `inspect_locals`) are valid only in the paused state — otherwise heap addresses drift.
- **`detach`, never `kill`.** On a running production/test process use `detach`; never `kill_session`/`shutdown_daemon` without explicit approval.
- **Single-client daemon.** A parallel `rdbgui.exe` or `rdbgc repl` occupies the daemon slot → `attach` hangs. Close it first.
- **Large `.map` files** make the first breakpoint-set briefly slow (map parsing).
- **DelphiLSP navigation** (`lsp_*` tools) needs a licensed Delphi (Embarcadero), not rdbg — not required for pure debugging.
