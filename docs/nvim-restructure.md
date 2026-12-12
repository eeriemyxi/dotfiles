# Splitting the Neovim config

Baseline: `init.lua`, 678 lines, 30 plugins through `vim.pack.add`, ~20 of them configured.
Measured on this machine: 73.8 ms startup, 58 ms of it inside `init.lua`;
`nvim --headless -c 'qall!'` exits 0 with no errors.

## Constraints that shape every option

- Plugin modules (`require("blink.cmp")`, ...) only resolve after `vim.pack.add` put the
  plugin on `'runtimepath'`. Anything that calls a plugin must load after the pack call.
- Config modules go in `lua/`; the config dir is first in `'runtimepath'`, so
  `require("config.options")` needs no setup. Naming matters: a file `lua/attempt.lua`
  would shadow the plugin module `require("attempt")`. Namespace as `lua/config/`,
  `lua/plugins/`.
- `~/.config/nvim/after` is last in `'runtimepath'` and sourced after packages
  (`:help startup`, step 12). That is the one ordering hook Neovim gives for free.
- `nvim-pack-lock.json` is untracked. `:help vim.pack-lockfile` says to version it.
- A plain `require` chain keeps today's order exactly. Moving work into `after/` or a
  loader does not.

## Inventory (what a split has to place somewhere)

| Lines | Concern |
|---|---|
| 1-2 | bootstrap (`vim.loader`, `ui2`) |
| 4-42 | plugin list + `vim.pack.add` |
| 44-61 | eager plugin requires |
| 63-102 | options |
| 104-129 | core keymaps |
| 131-263 | notify wrapper, safe restart, last-position, Neovide |
| 184-252 | colorscheme, lualine, cmdline, highlights |
| 264-401 | completion, files, project, flash, mason, git |
| 403-438 | dead multicursor block (fully commented) |
| 440-504 | compile-mode + project-root helpers |
| 506-572 | fzf-lua, oldfiles blacklist, trim |
| 574-678 | lsp, treesitter folds, autosave, Todos, arrow, presence, attempt |

## Option A: domain modules (recommended)

`init.lua` keeps bootstrap, the pack list and an ordered require block (~35 lines).

```
init.lua                      bootstrap, pack list, ordered requires
lua/config/options.lua        options, leader
lua/config/keymaps.lua        editor-level keys only
lua/config/util.lua           notify wrapper, safe restart, last cursor position
lua/config/ui.lua             neovide, colorscheme, lualine, cmdline, highlights
lua/plugins/completion.lua    blink
lua/plugins/editing.lua       flash, trim, mini.align, attempt, undotree
lua/plugins/git.lua           gitsigns, neogit
lua/plugins/navigation.lua    fzf-lua, mini.files, project, arrow
lua/plugins/lsp.lua           mason, diagnostics, tsgo, treesitter folds
lua/plugins/tools.lua         compile-mode, Todos, autosave, which-key, presence, neoscroll, baleia
```

Require order is the load order and one pair of it is load-bearing: flash only takes `;`
in `x`/`o` while it is still unmapped (`flash/plugins/char.lua` checks `maparg`), so
`plugins.editing` must load before `plugins.navigation`, where arrow claims `;` in normal
mode. Same end state as before the split: `;` = arrow menu in normal, flash char in
visual/operator.

11 files, no loader code, order is the require list. Fits this config because several
features span plugins (project-root keys, compile-mode, mini.files all call the same
helper), so workflow grouping reads better than one file per plugin.

## Option B: spec table + tiny loader

Each `lua/plugins/<name>.lua` returns `{ src = ..., setup = function() end }`; a ~35 line
`lua/pack.lua` collects them, calls `vim.pack.add` once, then runs the `setup`s in table
order. Adding a plugin is one new file, no `init.lua` edit. This is the shape
kickstart-modular.nvim uses with `vim.pack`.

Cost: homegrown loader to debug, startup order hidden inside a table, and one more failure
mode (bad spec breaks the whole load). Worth it only if plugin count keeps growing fast.

## Option C: native `after/plugin/`

`init.lua` keeps bootstrap, options, pack list and plugin setups; keys, highlights and
user commands move to `after/plugin/*.lua`. Zero loader code, ordering is guaranteed by
Neovim. Cost: two-phase startup that is harder to read, alphabetical order between your
own files instead of intentional order, and `nvim --noplugin` silently drops all of it.
Also makes `safe_restart`'s `loadfile` check useless for everything moved out.

## Option D: one file per plugin, explicit requires

Same `lua/config/*` as A, but `lua/plugins/blink.lua`, `fzf_lua.lua`, `mini_files.lua`,
`gitsigns.lua`, ... (~20 files) each required explicitly in `init.lua`. Maximum
grep-ability, no loader, ~20 lines of requires. Cost: cross-plugin glue (project-root
keys, compile-mode) needs a home, and the require list becomes the new thing to maintain.
A splits into D mechanically later, so starting with A is not a dead end.

## Verification for whichever option

- `nvim --headless -c 'qall!'` exits 0, no stderr.
- `--startuptime` within a few ms of 73.8 ms.
- Every file is a pure move: `git diff` shows no edited logic.
- `:scriptnames` order equivalent to today's.

## Result after the split (Option A, dead code dropped)

- 678 lines -> 54 in `init.lua` plus 10 modules, 653 lines total. Net -25 lines.
- Runtime state diff against a pre-split dump (options, globals, ~400 mappings, all
  autocommands, all highlight groups, plugin list): one difference, the removed
  `<leader>mc` mapping. Nothing else.
- Startup: 70.0-70.8 ms over three runs, against 59-70.7 ms for the old file (noise).
- The split also surfaced one real ordering dependency (flash vs arrow on `;`), fixed by
  the require order above rather than by copying files in the old sequence blindly.
- Removed: 36-line commented multicursor block, two commented plugin entries, two
  commented `require`s, the no-op `<leader>mc` mapping.
- Pre-existing BufEnter error fixed: the project-history autocmd read
  `history.session_projects`, a field that never existed (project.nvim keeps it as a
  file-local), so it always threw `tbl_contains: expected table, got nil`. It now goes
  through `get_session_projects()`. Verified: project recorded at the top of the session
  list, `project_history.json` still valid JSON, no duplicate on a second session.

## Verbose code worth fixing (nothing changed yet)

1. Neovide block (145-182): 20 `vim.g` assignments and 3 near-identical scale closures; a
   key/value table plus one scale helper cuts ~15 lines with identical behavior.
2. `macro_recording` (192-199): `if` / `else` where an early return says it in one line.
3. `run_in_project_root` (486) and `:Todos` (611) repeat the same save/chdir/restore dance;
   Todos can reuse the helper.
4. `vim.cmd("filetype plugin indent on")` (102) is redundant: Neovim already sets
   `did_load_filetypes`, `did_load_ftplugin` and `did_indent_on` at startup.
5. `safe_restart` (242) only compiles `init.lua`; after a split it no longer proves the
   modules parse. Extending it is a behavior change, so: decision needed.
6. Highlight side effects are half-hooked: keyword bolding re-runs on `ColorScheme`, but
   `CursorLine = NONE`, `TinyCmdlineNormal` and the three `Flash*` groups are applied once,
   so any `:colorscheme` switch loses them.
7. Consistency: ~20 mappings without `desc` (which-key shows blanks), mixed `'` / `"`
   quoting, `set` and `vim.keymap.set` interleaved.
8. `blink.cmp` `build():pwait()` (265) blocks startup on first build; fine, just noting.
9. Repo hygiene: `__pycache__/main.cpython-314.pyc` inside the nvim config, lockfile
   untracked, and a 20 KB file literally named `'` at the repo root that is a copy of
   `init.lua`.
