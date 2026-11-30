vim.loader.enable()
require("vim._core.ui2").enable({})

local function gh(repo)
  return { src = "https://github.com/" .. repo }
end

local plugins = {
  gh "sainnhe/gruvbox-material",
  gh "nvim-treesitter/nvim-treesitter",
  gh "neovim/nvim-lspconfig",
  gh "echasnovski/mini.files",
  gh "ibhagwan/fzf-lua",
  gh "lewis6991/gitsigns.nvim",
  gh "m-demare/attempt.nvim",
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

-- Everything below needs the plugins above on 'runtimepath'.
require("config.options")
require("config.keymaps")
require("config.util")
require("config.ui")

require("plugins.completion")
-- flash takes ';' only while it is still unmapped, so it loads before arrow.
require("plugins.editing")
require("plugins.git")
require("plugins.navigation")
require("plugins.lsp")
require("plugins.tools")
