vim.loader.enable()
require("vim._core.ui2").enable({})

local function gh(repo)
  return { src = "https://github.com/" .. repo }
end

local plugins = {
  gh "sainnhe/gruvbox-material",
  gh "nvim-treesitter/nvim-treesitter",
  gh "neovim/nvim-lspconfig",
  -- gh "jake-stewart/multicursor.nvim",
  gh "echasnovski/mini.files",
  gh "ibhagwan/fzf-lua",
  gh "lewis6991/gitsigns.nvim",
  gh "m-demare/attempt.nvim",
  -- gh "pocco81/auto-save.nvim",
  gh "folke/which-key.nvim",
  gh "folke/flash.nvim",
  gh "ej-shafran/compile-mode.nvim",
  gh "mbbill/undotree",
  gh "karb94/neoscroll.nvim",
  gh "nvim-lua/plenary.nvim",
  gh "DrKJeff16/project.nvim",
  gh "tpope/vim-sleuth",
  gh "sindrets/diffview.nvim",
  gh "NeogitOrg/neogit.git",
  gh "mason-org/mason.nvim",
  gh "mason-org/mason-lspconfig.nvim",
  gh "rafamadriz/friendly-snippets",
  gh "saghen/blink.lib",
  gh "saghen/blink.cmp",
  gh "nvim-lualine/lualine.nvim",
  gh "cappyzawa/trim.nvim",
  gh "rachartier/tiny-cmdline.nvim",
  gh "m00qek/baleia.nvim",
  gh "eeriemyxi-contributions/arrow.nvim",
  gh "nvim-mini/mini.align",
  gh "andweeb/presence.nvim"
}

vim.pack.add(plugins, { shallow = true })

-- local auto_save_lib = require("auto-save")
local blink_cmp_lib = require("blink.cmp")
local flash_lib = require("flash")
local fzf_lua_lib = require("fzf-lua")
local gitsigns_lib = require("gitsigns")
local lualine_lib = require("lualine")
local mason_lib = require("mason")
local mason_lspconfig_lib = require("mason-lspconfig")
local mini_files_lib = require("mini.files")
-- local multicursor_lib = require("multicursor-nvim")
local neogit_lib = require("neogit")
local neoscroll_lib = require("neoscroll")
local project_lib = require("project")
local which_key_lib = require("which-key")
local trim_lib = require("trim")
local tiny_cmdline_lib = require("tiny-cmdline")
local baleia_lib = require("baleia")
local attempt_lib = require('attempt')

vim.g.mapleader = " "

vim.opt.virtualedit = "onemore"
-- opt.completeopt = { "menu", "menuone", "noselect", "popup" }
-- vim.o.autocomplete = true
vim.opt.expandtab = true
vim.opt.shiftwidth = 2
vim.opt.tabstop = 4
vim.opt.softtabstop = 2
vim.opt.number = true
-- opt.relativenumber = true
vim.opt.ignorecase = true
vim.opt.smartcase = true
vim.opt.smartindent = true
vim.opt.splitright = true
vim.opt.splitbelow = true
vim.opt.cursorline = true
vim.opt.wrap = false
vim.opt.scrolloff = 8
vim.opt.sidescrolloff = 8
vim.opt.termguicolors = true
vim.opt.signcolumn = "yes"
vim.opt.updatetime = 250
vim.opt.timeoutlen = 300
vim.opt.clipboard = "unnamedplus"
vim.opt.mouse = "a"
vim.opt.undofile = true
vim.opt.shada = "!,'1000,<50,s10,h"
vim.opt.foldlevel = 99
vim.opt.foldlevelstart = 99
vim.opt.directory = vim.fn.stdpath("cache") .. "/swap//"
vim.opt.shortmess:append("A")
vim.opt.viewoptions:remove("curdir")
-- vim.opt.iskeyword:remove("_")
vim.opt.linebreak = true
-- vim.opt.textwidth = 80
vim.opt.modeline = true
vim.opt.cmdheight = 0

vim.cmd("filetype plugin indent on")

local set = vim.keymap.set

set("n", "]<Space>", "o<Esc>k", { noremap = true, silent = true, desc = "Add line below" })
set("n", "[<Space>", "O<Esc>j", { noremap = true, silent = true, desc = "Add line above" })
set("i", "kj", "<Esc>")
set("i", "<C-Backspace>", "<C-w>", { desc = "Delete word backward" })
set({ "n", "v" }, "H", "^")
set({ "n", "v" }, "L", "$")
set("n", "<leader>H", "<cmd>nohlsearch<CR>")
set("n", "<leader>sv", "<cmd>vsplit<CR>")
set("n", "<leader>sh", "<cmd>split<CR>")
set("n", "<leader>sx", "<cmd>close<CR>")
set("n", "<leader>B", "<cmd>bdelete!<CR>")
set("n", "<leader>d", "<C-w>")
set("n", "<leader>q", "<cmd>q<CR>")
set("n", "grf", vim.lsp.buf.format)
set('n', '<leader><leader>', '<cmd>b #<CR>', { desc = 'Toggle alternate buffer' })
set('n', '<C-h>', '<C-w>h', { desc = 'Go to Left Window' })
set('n', '<C-j>', '<C-w>j', { desc = 'Go to Lower Window' })
set('n', '<C-k>', '<C-w>k', { desc = 'Go to Upper Window' })
set('n', '<C-l>', '<C-w>l', { desc = 'Go to Right Window' })

set('n', '<C-S-h>', '<C-w>H', { desc = 'Move Window Left' })
set('n', '<C-S-j>', '<C-w>J', { desc = 'Move Window Down' })
set('n', '<C-S-k>', '<C-w>K', { desc = 'Move Window Up' })
set('n', '<C-S-l>', '<C-w>L', { desc = 'Move Window Right' })

-- Wrap vim.notify to prevent "E5560: nvim_echo must not be called in a fast event context"
-- errors caused by asynchronous background callbacks (e.g., from project.nvim).
local original_notify = vim.notify
vim.notify = function(msg, level, opts)
  if vim.in_fast_event() then
    vim.schedule(function()
      original_notify(msg, level, opts)
    end)
  else
    original_notify(msg, level, opts)
  end
end

-- Neovide settings
if vim.g.neovide then
  vim.g.neovide_opacity = 0.9
  vim.g.neovide_normal_opacity = 0.9
  vim.o.winblend = 20
  vim.o.pumblend = 20
  vim.g.neovide_cursor_animate_in_insert_mode = true
  vim.g.neovide_floating_blur_amount_x = 2.0
  vim.g.neovide_floating_blur_amount_y = 2.0
  vim.g.neovide_floating_corner_radius = 0.3
  vim.g.neovide_floating_z_height = 10.0
  vim.g.neovide_scale_factor = 1.0
  vim.g.neovide_text_gamma = 1
  vim.g.neovide_text_contrast = 0.1
  vim.g.neovide_refresh_rate = 100
  vim.o.guifont = "Maple Mono NF,JetBrainsMono_Nerd_Font:h9:#e-subpixelantialias:#h-slight"
  vim.g.neovide_padding_left = 12
  vim.g.neovide_padding_right = 12
  vim.g.neovide_padding_top = 12
  vim.g.neovide_padding_bottom = 12
  vim.g.neovide_cursor_vfx_mode = "pixiedust"
  vim.g.neovide_cursor_vfx_opacity = 200
  vim.g.neovide_cursor_vfx_particle_lifetime = 1.5
  vim.g.neovide_cursor_vfx_particle_highlight_lifetime = 0.2
  vim.g.neovide_cursor_vfx_particle_density = 1.5
  vim.g.neovide_cursor_short_animation_length = 0.54

  vim.keymap.set({ "n", "v" }, "<C-=>", function()
    vim.g.neovide_scale_factor = vim.g.neovide_scale_factor + 0.1
  end, { desc = "Increase Neovide Scale" })

  vim.keymap.set({ "n", "v" }, "<C-->", function()
    vim.g.neovide_scale_factor = vim.g.neovide_scale_factor - 0.1
  end, { desc = "Decrease Neovide Scale" })

  vim.keymap.set({ "n", "v" }, "<C-0>", function()
    vim.g.neovide_scale_factor = 1.0
  end, { desc = "Reset Neovide Scale" })
end

vim.g.gruvbox_material_enable_italic = true
vim.g.gruvbox_material_enable_bold = false
vim.g.gruvbox_material_transparent_background = not vim.g.neovide
vim.g.gruvbox_material_foreground = "original"
vim.g.gruvbox_material_background = "medium"

vim.cmd.colorscheme("gruvbox-material")

local function macro_recording()
    local recording_register = vim.fn.reg_recording()
    if recording_register == "" then
        return ""
    else
        return "🔴 Recording @" .. recording_register
    end
end

lualine_lib.setup {
  options = {
    theme = "gruvbox-material",
  },
  sections = {
    lualine_b = { 'branch', 'diff', 'diagnostics' },
    lualine_c = { macro_recording }, -- ◄ Adds the macro warning to the center block
  }
}

vim.api.nvim_create_autocmd("RecordingEnter", { callback = function() require('lualine').refresh() end })
vim.api.nvim_create_autocmd("RecordingLeave", { callback = function() require('lualine').refresh() end })

tiny_cmdline_lib.setup {
  border = "solid",
}

local normal = vim.api.nvim_get_hl(0, { name = "NormalFloat" })
local bg_hex = string.format("#%06x", normal.bg)
vim.api.nvim_set_hl(0, "TinyCmdlineNormal", { bg = bg_hex })

local hl = vim.api.nvim_set_hl

local function make_keywords_bold()
  for name, _ in pairs(vim.api.nvim_get_hl(0, {})) do
    if name:lower():find("keyword") then
      local hl_def = vim.api.nvim_get_hl(0, { name = name, link = false })
      hl_def.bold = true
      vim.api.nvim_set_hl(0, name, hl_def)
    end
  end
end

vim.api.nvim_create_autocmd("ColorScheme", {
  pattern = "*",
  callback = make_keywords_bold,
})
make_keywords_bold()

hl(0, "CursorLine", { bg = "NONE" })

local function safe_restart()
  local init = vim.fn.stdpath("config") .. "/init.lua"
  local chunk, err = loadfile(init)
  if not chunk then
    vim.notify("Restart aborted:\n" .. err, vim.log.levels.ERROR)
    return
  end
  vim.cmd("restart")
end

vim.keymap.set("n", "<leader>rs", safe_restart, { desc = "Safe Restart Neovim" })

-- Load up last exit position for a file when opened
vim.api.nvim_create_autocmd("BufReadPost", {
  callback = function()
    local mark = vim.api.nvim_buf_get_mark(0, '"')
    local lcount = vim.api.nvim_buf_line_count(0)
    if mark[1] > 0 and mark[1] <= lcount then
      pcall(vim.api.nvim_win_set_cursor, 0, mark)
    end
  end,
})

blink_cmp_lib.build():pwait()
blink_cmp_lib.setup {
  completion = { documentation = { auto_show = true } },
  signature = { enabled = true },
  cmdline = {
    enabled = true,
    keymap = { preset = "cmdline" },
    completion = { menu = { auto_show = true } },
  },
}

mini_files_lib.setup {}

set("n", "<leader>F", function()
  if not mini_files_lib.close() then
    mini_files_lib.open(vim.api.nvim_buf_get_name(0))
  end
end)

set("n", "<leader>jf", function()
  local root = project_lib.get_project_root() or vim.fn.getcwd()
  if not mini_files_lib.close() then
    mini_files_lib.open(root)
  end
end, { desc = "Open mini.files at project root" })

which_key_lib.setup { delay = 0 }

project_lib.setup {
  -- manual_mode = true,
  fzf_lua = {
    enabled = true,
  },
}

-- automatically save project if found without editing cwd
vim.api.nvim_create_autocmd({ "BufEnter", "VimEnter" }, {
  pattern = "*",
  callback = function()
    local core = require("project.core")
    local history = require("project.util.history")
    local root = core.get_project_root()

    if root then
      local exists = vim.tbl_contains(history.session_projects, function(val)
        return val.path == root
      end, { predicate = true })

      if not exists then
        table.insert(history.session_projects, 1, {
          path = root,
          name = vim.fs.basename(root),
        })
        history.write_history()
      end
    end
  end,
})

flash_lib.setup {}

set({ "n", "x", "o" }, "s", function() flash_lib.jump() end, { desc = "Flash" })
set({ "n", "x", "o" }, "S", function() flash_lib.treesitter() end, { desc = "Flash Treesitter" })
set("o", "r", function() flash_lib.remote() end, { desc = "Remote Flash" })
set({ "o", "x" }, "R", function() flash_lib.treesitter_search() end, { desc = "Treesitter Search" })
set("c", "<c-s>", function() flash_lib.toggle() end, { desc = "Toggle Flash Search" })

hl(0, "FlashLabel", { fg = "#fe8019", bg = "#3c3836", bold = true })
hl(0, "FlashMatch", { fg = "#8ec07c", bg = "NONE" })
hl(0, "FlashCurrent", { fg = "#fabd2f", bg = "#504945" })

mason_lib.setup {
  firewall = {
    enabled = true,
  },
}

mason_lspconfig_lib.setup {}

vim.diagnostic.config {
  virtual_text = { current_line = true },
  signs = true,
  underline = true,
  update_in_insert = false,
}

neogit_lib.setup {
  remember_settings = true,
  use_per_project_settings = true,
  sections = {
    untracked = { folded = true },
    unstaged = { folded = false },
    staged = { folded = false },
    recent = { folded = true },
  },
  treesitter_diff_highlight = false,
  word_diff_highlight = true,
  integrations = { diffview = true },
}

set("n", "<leader>g", function()
  local root = project_lib.get_project_root() or vim.fn.getcwd()
  neogit_lib.open { cwd = root }
end, { desc = "Open Neogit at Project Root" })

if not vim.g.neovide then
  neoscroll_lib.setup {
    duration_multiplier = 1.0,
  }
end

gitsigns_lib.setup {
  on_attach = function(bufnr)
    local function map(mode, l, r, opts)
      opts = opts or {}
      opts.buffer = bufnr
      vim.keymap.set(mode, l, r, opts)
    end

    map("n", "]c", function()
      if vim.wo.diff then return "]c" end
      vim.schedule(function() gitsigns_lib.next_hunk() end)
      return "<Ignore>"
    end, { expr = true })

    map("n", "[c", function()
      if vim.wo.diff then return "[c" end
      vim.schedule(function() gitsigns_lib.prev_hunk() end)
      return "<Ignore>"
    end, { expr = true })

    map("n", "<leader>hs", gitsigns_lib.stage_hunk)
    map("n", "<leader>hr", gitsigns_lib.reset_hunk)
    map("n", "<leader>hp", gitsigns_lib.preview_hunk)
    map("n", "<leader>hb", function() gitsigns_lib.blame_line { full = true } end)
  end,
}

-- multicursor_lib.setup {}
--
-- set({ "n", "x" }, "<up>", function() multicursor_lib.lineAddCursor(-1) end)
-- set({ "n", "x" }, "<down>", function() multicursor_lib.lineAddCursor(1) end)
-- set({ "n", "x" }, "<leader><up>", function() multicursor_lib.lineSkipCursor(-1) end)
-- set({ "n", "x" }, "<leader><down>", function() multicursor_lib.lineSkipCursor(1) end)
-- set({ "n", "x" }, "<leader>n", function() multicursor_lib.matchAddCursor(1) end)
-- set({ "n", "x" }, "<leader>s", function() multicursor_lib.matchSkipCursor(1) end)
-- set({ "n", "x" }, "<leader>N", function() multicursor_lib.matchAddCursor(-1) end)
-- set({ "n", "x" }, "<leader>S", function() multicursor_lib.matchSkipCursor(-1) end)
-- set("n", "<c-leftmouse>", multicursor_lib.handleMouse)
-- set("n", "<c-leftdrag>", multicursor_lib.handleMouseDrag)
-- set("n", "<c-leftrelease>", multicursor_lib.handleMouseRelease)
-- set({ "n", "x" }, "<c-q>", multicursor_lib.toggleCursor)
--
-- multicursor_lib.addKeymapLayer(function(layerSet)
--   layerSet({ "n", "x" }, "<left>", multicursor_lib.prevCursor)
--   layerSet({ "n", "x" }, "<right>", multicursor_lib.nextCursor)
--   layerSet({ "n", "x" }, "<leader>x", multicursor_lib.deleteCursor)
--
--   layerSet("n", "<esc>", function()
--     if not multicursor_lib.cursorsEnabled() then
--       multicursor_lib.enableCursors()
--     else
--       multicursor_lib.clearCursors()
--     end
--   end)
-- end)
--
-- hl(0, "MultiCursorCursor", { reverse = true })
-- hl(0, "MultiCursorVisual", { link = "Visual" })
-- hl(0, "MultiCursorSign", { link = "SignColumn" })
-- hl(0, "MultiCursorMatchPreview", { link = "Search" })
-- hl(0, "MultiCursorDisabledCursor", { reverse = true })
-- hl(0, "MultiCursorDisabledVisual", { link = "Visual" })
-- hl(0, "MultiCursorDisabledSign", { link = "SignColumn" })

vim.g.compile_mode = {
  use_pseudo_terminal = false,
  input_word_completion = true,
  recompile_no_fail = true,
  bang_expansion = true,
  environment = {
    PYTHONUNBUFFERED = "1"
  },
  baleia_setup = true,
  auto_jump_to_first_error = false,
  use_circular_error_navigation = true,
  default_command = {
    python = "python %",
    lua = "lua %",
    javascript = "deno %",
    typescript = "deno %",
    c = "cc -o %:r % && ./%:r",
    cpp = "cc -std=c++23 -o %:r % && ./%:r",
    java = "javac % && java %:r",
    go = "go run %",
    odin = "odin run . -debug -sanitize=address -- -l=Debug",
    rust = "cargo check"
  },
  error_regexp_table = {
    odin = {
      regex = [[\v^(\S+)\((\d+):(\d+)\)]],
      filename = 1,
      row = 2,
      col = 3,
    },
    odin_debug = {
      regex = [[\v^- \d+ bytes \@ (\S+)\((\d+):(\d+)\)]],
      filename = 1,
      row = 2,
      col = 3,
    }
  },
}

vim.api.nvim_create_autocmd("FileType", {
  pattern = "compilation",
  callback = function()
    vim.opt_local.wrap = true
  end,
})

local function run_in_project_root(command)
  return function()
    local root = project_lib.get_project_root() or vim.fn.getcwd()
    local prev_cwd = vim.fn.getcwd()

    vim.api.nvim_set_current_dir(root)
    vim.cmd(command)
    vim.api.nvim_set_current_dir(prev_cwd)
  end
end

set("n", "<leader>C", run_in_project_root("vert Compile"), { desc = "Projectile-like Compile" })
set("n", "<leader>c", run_in_project_root("vert Recompile"), { desc = "Projectile-like Recompile" })
set("n", "<leader>P", "<cmd>Compile<CR>", { desc = "Compile" })
set("n", "<leader>p", "<cmd>Recompile<CR>", { desc = "Recompile" })
set("n", "<M-]>", "<cmd>NextError<CR>")
set("n", "<M-[>", "<cmd>PrevError<CR>")

set("n", "<leader>u", vim.cmd.UndotreeToggle)

fzf_lua_lib.setup {
  hls = {
    cursorline = "Visual",
  },
  winopts = {
    border = "solid",
    preview = {
      border = "solid",
    },
  },
}

set("n", "<leader>ff", function()
  local root = project_lib.get_project_root() or vim.fn.getcwd()
  fzf_lua_lib.files { cwd = root }
end, { desc = "Find Files in Project" })

set("n", "<leader>fg", function()
  local root = project_lib.get_project_root() or vim.fn.getcwd()
  fzf_lua_lib.live_grep { cwd = root }
end, { desc = "Live Grep in Project" })

set("n", "<leader>fd", fzf_lua_lib.treesitter)
set("n", "<leader>fj", fzf_lua_lib.blines)
set("n", "<leader>fb", fzf_lua_lib.buffers)
set("n", "<leader>fh", fzf_lua_lib.help_tags)
set("n", "<leader>fp", "<cmd>Project fzf-lua<CR>")

local bp = vim.fn.stdpath("data") .. "/oldfiles_blacklist.txt"
local function fr()
  local bl, f = {}, io.open(bp, "r")
  if f then
    for l in f:lines() do bl[l] = true end
    f:close()
  end

  vim.v.oldfiles = vim.tbl_filter(function(v) return not bl[v] end, vim.v.oldfiles)

  fzf_lua_lib.oldfiles {
    desc = "Find Recent Files",
    actions = {
      ["alt-d"] = function(sel, opts)
        if not sel[1] then return end
        local p = fzf_lua_lib.path.entry_to_file(sel[1], opts).path

        local af = io.open(bp, "a")
        if af then
          af:write(p .. "\n")
          af:close()
        end

        vim.v.oldfiles = vim.tbl_filter(function(v) return v ~= p end, vim.v.oldfiles)
        vim.schedule(fr)
      end,
    },
  }
end

set("n", "<leader>fr", fr, { desc = "Find Recent Files" })

trim_lib.setup {
  ft_blocklist = { "gitcommit" },
  trim_on_write = false,
  trim_highlight = true
}

set("n", "<leader>t", "<cmd>Trim<CR>")

vim.lsp.config('tsgo', {
  cmd = { "tsc", "--lsp", "--stdio" },
  root_markers = { "tsconfig.json", "package.json", ".git" }
})
vim.lsp.enable('tsgo')

vim.api.nvim_create_autocmd("FileType", {
  group = vim.api.nvim_create_augroup("ts-auto-start", { clear = true }),
  pattern = "*",
  callback = function()
    if pcall(vim.treesitter.start) then
      vim.wo.foldmethod = "expr"
      vim.wo.foldexpr = "v:lua.vim.treesitter.foldexpr()"
    end
  end,
})

baleia_lib.setup {}

vim.api.nvim_create_autocmd({ "TextChanged", "InsertLeave" }, {
  group = vim.api.nvim_create_augroup("AutoSave", { clear = true }),
  nested = true,
  callback = function(args)
    local buf = args.buf

    if not vim.bo[buf].modified or not vim.bo[buf].modifiable or vim.bo[buf].filetype == "gitcommit" then
      return
    end

    if vim.api.nvim_buf_get_name(buf) == "" then
      return
    end

    vim.cmd("silent! write")
  end,
})

vim.api.nvim_create_user_command("Todos", function()
  local prev_cwd = vim.fn.getcwd()
  local prev_cmd = vim.g.compile_command
  local root = project_lib.get_project_root() or prev_cwd

  vim.api.nvim_set_current_dir(root)
  vim.g.compile_command = [[rg --vimgrep "@(TODO|FIXME|BUG|HACK)" .]]
  vim.cmd("vert Compile")
  vim.api.nvim_set_current_dir(prev_cwd)
  vim.g.compile_command = prev_cmd
end, {})

set("n", "<leader>fi", "<cmd>Todos<CR><CR>")

local compile_mode_hl = {
  CompileModeError            = "DiagnosticError",
  CompileModeInfo             = "DiagnosticInfo",
  CompileModeWarning          = "DiagnosticWarn",
  CompileModeMessage          = "DiagnosticInfo",
  CompileModeMessageRow       = "DiagnosticHint",
  CompileModeMessageCol       = "Operator",
  CompileModeCommandOutput    = "Directory",
  CompileModeOutputFile       = "Constant",
  CompileModeCheckTarget      = "Constant",
  CompileModeCheckResult      = "Directory",
  CompileModeDirectoryMessage = "DiagnosticHint",
  CompileModeErrorLocus       = "Search",
}

for group, link in pairs(compile_mode_hl) do
  vim.api.nvim_set_hl(0, group, { link = link })
end

require('arrow').setup({
  leader_key = ';',
  mappings = {
    edit = "1",
    delete_mode = "2",
    clear_all_items = "3",
    toggle = "4", -- used as save if separate_save_and_remove is true
    open_vertical = "7",
    open_horizontal = "8",
    quit = "9",
    remove = "0", -- only used if separate_save_and_remove is true
    next_item = "]",
    prev_item = "["
  },
  index_keys = "asdfghjklqwertyuiopzxcvbnmASDFGHJKLQWERTYUIOPZXCVBNM",
  save_key = "cwd",
})

require('mini.align').setup()

require("presence").setup()

attempt_lib.setup()

set('n', '<leader>an', attempt_lib.new_select)        -- new attempt, selecting extension
set('n', '<leader>ai', attempt_lib.new_input_ext)     -- new attempt, inputing extension
set('n', '<leader>ar', attempt_lib.run)               -- run attempt
set('n', '<leader>ad', attempt_lib.delete_buf)        -- delete attempt from current buffer
set('n', '<leader>ac', attempt_lib.rename_buf)        -- rename attempt from current buffer
set('n', '<leader>al', attempt_lib.open_select) -- use ui.select instead of telescope/snacks.nvim

vim.keymap.set("n", "<leader>mc", function()
  local ns = vim.api.nvim_create_namespace("nvim.multicursor")
  vim.api.nvim_buf_clear_namespace(0, ns, 0, -1)
end, { desc = "Clear multicursors" })
