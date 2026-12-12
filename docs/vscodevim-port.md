# nvim → VSCodeVim port list

Status: **applied** (VSCodeVim 1.33.1). Files touched outside this repo:
`~/.config/Code/User/settings.json` (backup: `settings.json.bak`) and
`~/.config/Code/User/keybindings.json`.

Source: `.config/nvim/lua/config/keymaps.lua`, `init.lua`, `lua/config/options.lua`,
plugin files skimmed for extra maps.

Known tradeoffs after applying:
- `H`/`L` no longer jump to viewport top/bottom (normal, visual, operator-pending).
- `ctrl+shift+k` (delete line) overridden by "move editor group up" in normal mode only.
- `<C-j>`/`<C-k>`/`<C-h>`/`<C-l>` no longer do their vim defaults in normal mode.
- `<C-Backspace>` will be a no-op if vscodevim never receives the key event.
- `ctrl+shift+*` moved to `keybindings.json`: `vim.remap` can't express editor-group moves.

## Base settings

| nvim (`options.lua`) | VSCodeVim setting |
| --- | --- |
| `vim.g.mapleader = " "` | `"vim.leader": "<space>"` |
| `opt.clipboard = "unnamedplus"` | `"vim.useSystemClipboard": true` |
| (nvim hlsearch + `<leader>H` reset) | `"vim.hlsearch": true` |

## Direct ports (`settings.json`, per-mode key bindings)

| nvim | mode | VSCodeVim |
| --- | --- | --- |
| `]<Space>` add line below | n | `before ["]","<Space>"]`, `after ["o","<Esc>","k"]` |
| `[<Space>` add line above | n | `before ["[","<Space>"]`, `after ["O","<Esc>","j"]` |
| `kj` → Esc | i | `before ["k","j"]`, `after ["<Esc>"]` (**already in your settings**) |
| `<C-Backspace>` → `<C-w>` | i | `before ["<C-Backspace>"]`, `after ["<C-w>"]` (may need `keybindings.json` + `vim.remap` if VS Code swallows it) |
| `H` → `^`, `L` → `$` | n,v | `after ["^"]` / `["$"]`; also `operatorPendingModeKeyBindings` for `dH`/`yL`. Costs native `H`/`L` viewport jumps. |
| `<leader>H` nohlsearch | n | `commands [":nohl"]` (vscodevim accepts `:nohl`) |
| `<leader>sv` vsplit | n | `commands ["workbench.action.splitEditorRight"]` |
| `<leader>sh` split | n | `commands ["workbench.action.splitEditorDown"]` |
| `<leader>sx` close | n | `commands ["workbench.action.closeActiveEditor"]` |
| `<leader>B` bdelete | n | `commands ["workbench.action.closeActiveEditor"]` |
| `<leader>q` quit | n | `commands ["workbench.action.closeActiveEditor"]` |
| `<leader><leader>` alt buffer | n | `commands ["workbench.action.openPreviousRecentlyUsedEditor"]` |
| `<C-h/j/k/l>` window focus | n | `commands ["workbench.action.focus{Left,Down,Up,Right}Group"]` |
| `grf` LSP format | n | `commands ["editor.action.formatDocument"]` (or native `=`) |

## Needs `keybindings.json` (`vim.remap`) — Ctrl+Shift combos not accepted in `vim.*KeyBindings`

| nvim | command |
| --- | --- |
| `<C-S-h>` | `workbench.action.moveActiveEditorGroupLeft` |
| `<C-S-j>` | `workbench.action.moveActiveEditorGroupDown` |
| `<C-S-k>` | `workbench.action.moveActiveEditorGroupUp` |
| `<C-S-l>` | `workbench.action.moveActiveEditorGroupRight` |

## Not portable / skip

- `<leader>d` → `<C-w>`: vscodevim already has native `<C-w>` group commands.
- flash `s/S/r/R/<C-s>`: no equivalent; VS Code lacks label jumps.
- `<leader>t` trim: use `"files.trimTrailingWhitespace": true` instead.
- `<leader>u` undotree: Timeline view, not mappable usefully.
- `<leader>ff/fg/fd/fj/fb/fh/fr`, `<leader>F`, `<leader>jf`: Ctrl+P / search are already native and better.
- `<leader>hs/hr/hp/hb` gitsigns: no gutter-hunk API to map.
- `<leader>P/p/C/c` compile-mode, `<leader>a*` attempt.nvim, `<leader>fi` Todos: workflow-specific, no vscodevim equivalent.

## Verified

Command ids checked against installed VS Code bundle
(`/usr/share/code/resources/app/out/vs/workbench/workbench.desktop.main.js`).
`:nohl` and `<leader>`-prefixed `before` sequences confirmed in
[VSCodeVim remapping docs](https://github.com/VSCodeVim/Vim/wiki/Remapping-keys).
Caveat: `<C-Backspace>` binding depends on whether vscodevim subscribes to the key
event (check `Vim` output panel, `handling key=` line).
