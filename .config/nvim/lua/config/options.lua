local M = {}

M.plugins = {}

M.setup = function()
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
end

return M
