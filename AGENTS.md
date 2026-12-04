# AGENTS.md

## Repository Overview

Dotfiles/configuration repository — a deeply customized Linux environment built
over 10+ years. Everything is symlinked into `$HOME` via `restore.sh`. Edits
here are immediately live. This repo is the single source of truth.

Dotfiles repository, not a single buildable project. There is no repository-wide CI;
focused offline regression tests for scripts and configurations live under `scripts/`,
`tests/`, and `network/`.

## Key Commands

| Action | Command |
|---|---|
| Run all offline regression tests | `bash tests/run-offline.sh` (`--quick` skips `test-dhcp-refresh.sh`) |
| Deploy/install dotfiles | `bash restore.sh` (symlinks everything to `$HOME`) |
| Deploy with GUI extras | `GUI=1 bash restore.sh` (also installs udev, systemd, desktop entries) |
| Update system (Arch) | `scripts/update` (paru + VCS package rebuilds) |

### Qtile development

- Entry: `.config/qtile/config.py`; import-safe builders and lifecycle helpers:
  `.config/qtile/amos_qtile/`; scratchpad declarations: `scratchpads.toml`.
- `Super+0` refreshes supported future scratchpad commands/matchers without rebuilding
  the desktop. `Super+Shift+0` explicitly requests full reload. Changes outside that
  refresh scope, and changed dropdowns with pending launches, must be reported rather
  than silently falling back to full reload.
- Validate offline, never by contacting/reloading live Qtile or manipulating existing
  windows. The fixtures block X11 and socket IPC connections. Use an outer deadline:

```bash
PYTHONPATH=scripts timeout -s TERM -k 5s 45s python3 -B -m unittest \
  test_qtile_config test_qtile_scratchpads test_qtile_floating_colors test_qtile_volume \
  test_bookmark_manager test_abush_browser_qtile test_qtile_reload test_qtile_refresh
```

- The reload compatibility adapter targets Qtile 0.37/X11. Recheck installed native
  lifecycle code and the intermediate-state tests before upgrading it. Preserve
  pending launches and exact window identities; recovery must not spawn, kill, show,
  or hide windows merely to rebuild bindings. Topology changes need explicit
  visibility/geometry reconciliation, not unconditional restoration of old coordinates.

## Repository Structure

```
.                           # Dotfiles (symlinked to $HOME)
├── .bashrc, .bash_profile  # Bash config (minimal — fish is the real shell)
├── .gitconfig              # Git: rebase-on-pull, GPG signing, SSH URL rewrites
├── .editorconfig           # 4-space indent, LF line endings, 100 char max
├── .clang-format           # C++ style: 4-space, 100 cols, left pointer alignment
├── .gdbinit, .lldbinit     # Debugger configs
├── .abemacs/               # Doom Emacs config (init.el, lisp/, snippets)
├── .tmux/                  # tmux configs (8 variants: amos, crush, opencode, emacs, ...)
├── .config/
│   ├── abush/              # Abush AI agent config (`scripts/startabush`)
│   ├── crush/              # Crush AI agent config, skills, global AGENTS.md
│   ├── opencode/           # OpenCode AI agent config
│   ├── kitty/              # Terminal config (two modes: standalone + mux)
│   ├── fish/               # Fish shell config (primary shell)
│   ├── qtile/              # Window manager (`config.py`, `amos_qtile/`, `scratchpads.toml`)
│   ├── nvim/               # Neovim config
│   ├── helix/              # Helix editor config
│   ├── fcitx5/             # Chinese input method (rime)
│   ├── rofi/               # Launcher/menu
│   ├── skills/             # Shared AI skills (gh)
│   └── ...                 # Many more app configs
├── chromium/               # External-links extension, native host, browser engine bridge
├── network/                # iwd/networkd/SmartDNS/iOA netns policy, scripts, and tests
├── rofi-chrome/            # Rofi Chrome native messaging host (LuaJIT + Python fallback)
├── scripts/                # 400+ utility scripts (all in $PATH) and offline unit tests
├── systemd/                # User/system service units and drop-ins
├── tests/                  # Unified offline test runner (`run-offline.sh`) and repo checks
├── skills/
│   └── aidoc/              # AI doc-saving skill
├── ab-ebuild-repo/         # Custom Gentoo package repository
├── gdbprinters/            # GDB pretty printers (libcxx, ClickHouse)
├── modprobe.d/             # Kernel module options (NVIDIA RTD3, psmouse)
├── tlp/                    # TLP power management config
├── udev/                   # Custom udev rules and hwdb
├── xorg/                   # Xorg config (unified Intel primary + NVIDIA Reverse PRIME, touchpad)
├── xkb/                    # Custom keyboard layouts
└── restore.sh              # Deployment script (symlinks everything)
```

## Scripting Patterns & Conventions

### Shell scripts
- **Shebang**: Always `#!/usr/bin/env bash` (or `#!/usr/bin/env python3` for Python)
- **Wrapper pattern**: Scripts shadow system binaries (e.g., `scripts/ssh`,
  `scripts/docker`) by sitting earlier in `$PATH`, doing setup, then `exec`ing
  the real binary
- **Secret management**: All secrets loaded from `pass` (password-store) as env
  vars — never hardcoded
- **Environment detection**: Scripts branch on `$GUI` (desktop vs headless),
  `$session` (tmux session name), `$TERM`, etc.
- **No `set -e` by default** in most scripts; `update` uses `set -euo pipefail`

### Naming & style
- Script names are lowercase, short, no extensions (unless `.sh`/`.py`/`.pl`)
- Config files follow upstream conventions (no custom naming)
- **Indent**: 4 spaces everywhere (editorconfig), 2 for Emacs Lisp, tabs for Makefiles
- **Line endings**: Unix LF always
- **Max line length**: 100 characters

### Key tools in scripts
- **fzf**: Used extensively for interactive selection (sessions, windows, files)
- **SQLite + FTS5**: Full-text search for AI session history (with pinyin support)
- **OSC52**: Clipboard forwarding for remote sessions (kitty, tmux)
- **tmux**: Popup windows for interactive UIs (`tmux display-popup`)
- **pass**: GPG-encrypted password store for all secrets

## AI Agent Architecture

Two AI agent setups coexist in this repo:

### Crush
- Config: `.config/crush/crush.json`
- Global instructions: `.config/crush/AGENTS.md`
- Default permissions: **read-only** (`view`, `ls`, `grep` only)
- Models proxied through local `copilot-proxy` at `127.0.0.1:8787`
- Skills: `gh` (GitHub CLI)
- Session search: `scripts/crush-search` (fzf + FTS5 + pinyin)
- Tmux integration: dedicated tmux server at `/tmp/tmux-crush`

### OpenCode
- Config: `.config/opencode/opencode.json`

## Keybinding Philosophy

A consistent Emacs + Vim hybrid runs through the entire setup:
- **tmux prefix**: `C-x` (Emacs-style)
- **Kitty mux prefix**: `Ctrl+x>` (Emacs-style)
- **Modal editing**: Enabled in Emacs, Neovim, Helix, IdeaVim, FakeVim
- **Navigation**: `Alt+h/j/k/l` for pane/window movement (everywhere)
- **Window switching**: `Alt+1..8` across tmux, kitty, and Crush tmux
- **Zoom**: `Super+F1/F2/F3` = reset/out/in everywhere (kitty and Emacs bind it
  natively, `xkeysnail.py` translates it to `Ctrl+0/-/=` for every other app)
- **Prompt anchor**: `❯` symbol used for scrollback search/jump

## Environment Details

- **OS**: Arch Linux (host) + Gentoo Prefix at `/tmp/gentoo` (portable dev env)
- **Primary editor**: Emacs (Doom), with Neovim and Helix as alternates
- **Primary shell**: Fish (bash is `$SHELL` for compatibility, but fish is interactive)
- **Terminal**: Kitty (two modes: standalone and multiplexer)
- **Window manager**: Qtile (tiling, Python-configured)
- **Input method**: fcitx5 + rime (Chinese) — per-pane state tracked in tmux/kitty
- **Dev work**: Primarily ClickHouse on remote machines via SSH
- **Git**: Rebase-on-pull, GPG-signed commits, key `80D430DCBECFEDB4`

## Important Gotchas

1. **Symlink-based deployment**: All files here are symlinked to `$HOME`. Edits
   are live immediately — there is no "deploy" step for changes.
2. **Scripts shadow system binaries**: `scripts/ssh`, `scripts/docker`,
   `scripts/nnn` etc. are wrappers that `exec` the real binary. Don't confuse
   them with the actual tools.
3. **Two tmux servers**: The main tmux session and Crush's tmux are on separate
   sockets (`/tmp/tmux-*`). They don't share windows or state.
4. **Gentoo Prefix**: The `.bash_profile` auto-enters Gentoo Prefix on remote
   SSH connections (detected by `TERM=vt100`). This is intentional.
5. **Pass for secrets**: Never hardcode secrets. Use `pass show <key>` and
   inject via env vars, following the pattern in `scripts/crush` and
   `scripts/opencode`.
6. **fcitx5 state**: Input method state is tracked per-pane in tmux via hooks.
   If editing tmux config, preserve the `fcitx5-tmux-hook` integration.
7. **Offline checks**: Run `bash tests/run-offline.sh` after cross-cutting config
   or script edits so refactors do not silently rot unrelated tests. Never validate
   window-manager changes by reloading the live desktop without explicit permission.
8. **Browser executor admission**: Only the canonical primary profile selected by
   `ABUSH_CHROME_PROFILE` (default `~/.config/google-chrome-main`) may connect Abush
   browser peers. Secondary profiles keep ordinary link and scroll routing but
   cannot replace that executor. Before any peer hello, the current native port
   must complete the automatic v10 `browser_executor_prepare` / `browser_executor_ready`
   handshake with exact browser boot, native connection, protocol, and capabilities.
   Legacy identity-only bootstrap does not grant admission. Reconnect requires a
   fresh native connection; readiness never changes the saved Start/Stop preference.
   Keep the shared native messaging and forwarded Unix socket paths; do not bypass
   admission in fixtures. Regression checks include `test_browser_native_ready.js`,
   `test_browser_popup_readiness.js`, and the broker Python tests. Set
   `ABUSH_ENGINE_REAL_EXTENSION=1` and `ABUSH_ENGINE_EXTENSION_CHROME` to an
   extension-capable executable when running the isolated full engine chain.
   The exact authorized work tab requires page-level focus emulation before Engine
   attachment is published; `noDefaults` deliberately does not prepare personal pages.
   Fixture observers must also use `noDefaults` and must not attach work-page targets.
   `test_browser_extension_engine.js` asserts trusted Enter events, exactly-once form
   submission, and unchanged active/personal tabs in an unmanaged pipe-only Chrome.
   Screenshots retain official Playwright PNG capture while the bridge temporarily runs a
   private 16x16 JPEG frame producer on the exact authorized root page; its frames never
   enter the Engine transport or result. Start, native capture, ACK drain, and stop are
   bounded and generation-fenced. Do not expose screencast commands in the page allowlist,
   activate a tab, resize a window, or replace full-page output with viewport bytes.
   `test_browser_extension_engine.js` always checks repeated full-page/viewport decoded
   pixels, fluid-layout restoration, and unchanged personal/window presentation. The
   private fixture also supports `ABUSH_ENGINE_TEST_DPR=1.25` or `2`. It covers per-tab
   page zoom 90%, 110%, 125%, and 150%, including scrolled captures and bottom/right pixels.
   The bridge converts Playwright CSS clip coordinates to Chromium DIPs using the exact
   page's `cssVisualViewport.zoom`, never changing page zoom or rewriting PNG bytes.
   Zoom changes during capture reject output after compositor cleanup. The durable Rust chain
   checks native PNG bytes, full-page bottom markers, exact replay, reconnect, worker restart,
   and Stop. Screenshot failures retire their exact attachment before receipt delivery.
   Chrome 158's automatic scrollbar layout needs the Engine's official screenshot-style
   preservation; full-page requests that would apply it across child frames fail explicitly
   rather than reflowing embedded content. Viewport capture remains available.
