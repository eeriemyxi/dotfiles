local M = {}

M.plugins = {
  { src = "https://github.com/nvim-treesitter/nvim-treesitter" },
  { src = "https://github.com/neovim/nvim-lspconfig" },
  { src = "https://github.com/mason-org/mason.nvim" },
  { src = "https://github.com/mason-org/mason-lspconfig.nvim" },
}

M.setup = function()
  local mason_lib = require("mason")
  local mason_lspconfig_lib = require("mason-lspconfig")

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
end

return M
