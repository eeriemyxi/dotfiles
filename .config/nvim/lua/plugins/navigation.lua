local M = {}

M.plugins = {
  { src = "https://github.com/ibhagwan/fzf-lua" },
  { src = "https://github.com/echasnovski/mini.files" },
  { src = "https://github.com/DrKJeff16/project.nvim" },
  { src = "https://github.com/eeriemyxi-contributions/arrow.nvim" },
}

M.setup = function()
  local fzf_lua_lib = require("fzf-lua")
  local mini_files_lib = require("mini.files")
  local project_lib = require("project")

  local set = vim.keymap.set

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

  project_lib.setup {
    fzf_lua = {
      enabled = true,
    },
  }

  vim.api.nvim_create_autocmd({ "BufEnter", "VimEnter" }, {
    pattern = "*",
    callback = function()
      local core = require("project.core")
      local history = require("project.util.history")
      local root = core.get_project_root()
      local projects = history.get_session_projects()

      if root and projects then
        local exists = vim.tbl_contains(projects, function(val)
          return val.path == root
        end, { predicate = true })

        if not exists then
          table.insert(projects, 1, {
            path = root,
            name = vim.fs.basename(root),
          })
          history.write_history()
        end
      end
    end,
  })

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

  require('arrow').setup({
    leader_key = ';',
    mappings = {
      edit = "1",
      delete_mode = "2",
      clear_all_items = "3",
      toggle = "4",
      open_vertical = "7",
      open_horizontal = "8",
      quit = "9",
      remove = "0",
      next_item = "]",
      prev_item = "["
    },
    index_keys = "asdfghjklqwertyuiopzxcvbnmASDFGHJKLQWERTYUIOPZXCVBNM",
    save_key = "cwd",
  })
end

return M
