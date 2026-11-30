local attempt_lib = require("attempt")
local flash_lib = require("flash")
local trim_lib = require("trim")

local set = vim.keymap.set
local hl = vim.api.nvim_set_hl

flash_lib.setup {}

set({ "n", "x", "o" }, "s", function() flash_lib.jump() end, { desc = "Flash" })
set({ "n", "x", "o" }, "S", function() flash_lib.treesitter() end, { desc = "Flash Treesitter" })
set("o", "r", function() flash_lib.remote() end, { desc = "Remote Flash" })
set({ "o", "x" }, "R", function() flash_lib.treesitter_search() end, { desc = "Treesitter Search" })
set("c", "<c-s>", function() flash_lib.toggle() end, { desc = "Toggle Flash Search" })

hl(0, "FlashLabel", { fg = "#fe8019", bg = "#3c3836", bold = true })
hl(0, "FlashMatch", { fg = "#8ec07c", bg = "NONE" })
hl(0, "FlashCurrent", { fg = "#fabd2f", bg = "#504945" })

trim_lib.setup {
  ft_blocklist = { "gitcommit" },
  trim_on_write = false,
  trim_highlight = true
}

set("n", "<leader>t", "<cmd>Trim<CR>")

require('mini.align').setup()

attempt_lib.setup()

set('n', '<leader>an', attempt_lib.new_select)        -- new attempt, selecting extension
set('n', '<leader>ai', attempt_lib.new_input_ext)     -- new attempt, inputing extension
set('n', '<leader>ar', attempt_lib.run)               -- run attempt
set('n', '<leader>ad', attempt_lib.delete_buf)        -- delete attempt from current buffer
set('n', '<leader>ac', attempt_lib.rename_buf)        -- rename attempt from current buffer
set('n', '<leader>al', attempt_lib.open_select) -- use ui.select instead of telescope/snacks.nvim

set("n", "<leader>u", vim.cmd.UndotreeToggle)
