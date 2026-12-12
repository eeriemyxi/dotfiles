vim.loader.enable()
require("vim._core.ui2").enable({})

local function gh(repo)
  return { src = "https://github.com/" .. repo }
end

local plugins = {}

-- Plugins not owned by any single config/plugin file.
vim.list_extend(plugins, {
  gh "nvim-lua/plenary.nvim",
  gh "tpope/vim-sleuth",
})

-- Phase 1: collect plugin specs from each module.
local modules = {
  require("config.options"),
  require("config.keymaps"),
  require("config.util"),
  require("config.ui"),
  require("plugins.completion"),
  require("plugins.editing"),
  require("plugins.git"),
  require("plugins.navigation"),
  require("plugins.lsp"),
  require("plugins.tools"),
}

for _, mod in ipairs(modules) do
  vim.list_extend(plugins, mod.plugins)
end

vim.pack.add(plugins, { shallow = true })

-- Phase 2: run each module's setup (plugins are now on runtimepath).
for _, mod in ipairs(modules) do
  if mod.setup then
    mod.setup()
  end
end
