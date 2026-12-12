local M = {}

M.plugins = {}

M.setup = function()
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
end

return M
