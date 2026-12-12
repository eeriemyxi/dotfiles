local M = {}

M.plugins = {}

M.setup = function()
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
end

return M
