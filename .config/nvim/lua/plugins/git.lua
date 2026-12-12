local M = {}

M.plugins = {
  { src = "https://github.com/lewis6991/gitsigns.nvim" },
  { src = "https://github.com/NeogitOrg/neogit.git" },
  { src = "https://github.com/sindrets/diffview.nvim" },
}

M.setup = function()
  local gitsigns_lib = require("gitsigns")
  local neogit_lib = require("neogit")
  local project_lib = require("project")

  local set = vim.keymap.set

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
end

return M
