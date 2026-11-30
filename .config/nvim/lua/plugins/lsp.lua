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
