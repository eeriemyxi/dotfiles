local M = {}

M.plugins = {
  { src = "https://github.com/folke/which-key.nvim" },
  { src = "https://github.com/karb94/neoscroll.nvim" },
  { src = "https://github.com/ej-shafran/compile-mode.nvim" },
  { src = "https://github.com/m00qek/baleia.nvim" },
  { src = "https://github.com/andweeb/presence.nvim" },
}

M.setup = function()
  local baleia_lib = require("baleia")
  local neoscroll_lib = require("neoscroll")
  local project_lib = require("project")
  local which_key_lib = require("which-key")

  local set = vim.keymap.set

  which_key_lib.setup { delay = 0 }

  if not vim.g.neovide then
    neoscroll_lib.setup {
      easing = "quadratic",
      duration_multiplier = 0.5,
    }
  end

  vim.g.compile_mode = {
    use_pseudo_terminal = false,
    input_word_completion = true,
    recompile_no_fail = true,
    bang_expansion = true,
    environment = {
      PYTHONUNBUFFERED = "1"
    },
    baleia_setup = true,
    auto_jump_to_first_error = false,
    use_circular_error_navigation = true,
    default_command = {
      python = "python %",
      lua = "lua %",
      javascript = "deno %",
      typescript = "deno %",
      c = "cc -o %:r % && ./%:r",
      cpp = "cc -std=c++23 -o %:r % && ./%:r",
      java = "javac % && java %:r",
      go = "go run %",
      odin = "odin run . -debug -sanitize=address -- -l=Debug",
      rust = "cargo check"
    },
    error_regexp_table = {
      odin = {
        regex = [[\v^(\S+)\((\d+):(\d+)\)]],
        filename = 1,
        row = 2,
        col = 3,
      },
      odin_debug = {
        regex = [[\v^- \d+ bytes \@ (\S+)\((\d+):(\d+)\)]],
        filename = 1,
        row = 2,
        col = 3,
      }
    },
  }

  vim.api.nvim_create_autocmd("FileType", {
    pattern = "compilation",
    callback = function()
      vim.opt_local.wrap = true
    end,
  })

  local function run_in_project_root(command)
    return function()
      local root = project_lib.get_project_root() or vim.fn.getcwd()
      local prev_cwd = vim.fn.getcwd()

      vim.api.nvim_set_current_dir(root)
      vim.cmd(command)
      vim.api.nvim_set_current_dir(prev_cwd)
    end
  end

  set("n", "<leader>C", run_in_project_root("vert Compile"), { desc = "Projectile-like Compile" })
  set("n", "<leader>c", run_in_project_root("vert Recompile"), { desc = "Projectile-like Recompile" })
  set("n", "<leader>P", "<cmd>Compile<CR>", { desc = "Compile" })
  set("n", "<leader>p", "<cmd>Recompile<CR>", { desc = "Recompile" })
  set("n", "<M-]>", "<cmd>NextError<CR>")
  set("n", "<M-[>", "<cmd>PrevError<CR>")

  baleia_lib.setup {}

  vim.api.nvim_create_autocmd({ "TextChanged", "InsertLeave" }, {
    group = vim.api.nvim_create_augroup("AutoSave", { clear = true }),
    nested = true,
    callback = function(args)
      local buf = args.buf

      if not vim.bo[buf].modified or not vim.bo[buf].modifiable or vim.bo[buf].filetype == "gitcommit" then
        return
      end

      if vim.api.nvim_buf_get_name(buf) == "" then
        return
      end

      vim.cmd("silent! write")
    end,
  })

  vim.api.nvim_create_user_command("Todos", function()
    local prev_cwd = vim.fn.getcwd()
    local prev_cmd = vim.g.compile_command
    local root = project_lib.get_project_root() or prev_cwd

    vim.api.nvim_set_current_dir(root)
    vim.g.compile_command = [[rg --vimgrep "@(TODO|FIXME|BUG|HACK)" .]]
    vim.cmd("vert Compile")
    vim.api.nvim_set_current_dir(prev_cwd)
    vim.g.compile_command = prev_cmd
  end, {})

  set("n", "<leader>fi", "<cmd>Todos<CR><CR>")

  local compile_mode_hl = {
    CompileModeError            = "DiagnosticError",
    CompileModeInfo             = "DiagnosticInfo",
    CompileModeWarning          = "DiagnosticWarn",
    CompileModeMessage          = "DiagnosticInfo",
    CompileModeMessageRow       = "DiagnosticHint",
    CompileModeMessageCol       = "Operator",
    CompileModeCommandOutput    = "Directory",
    CompileModeOutputFile       = "Constant",
    CompileModeCheckTarget      = "Constant",
    CompileModeCheckResult      = "Directory",
    CompileModeDirectoryMessage = "DiagnosticHint",
    CompileModeErrorLocus       = "Search",
  }

  for group, link in pairs(compile_mode_hl) do
    vim.api.nvim_set_hl(0, group, { link = link })
  end

  require("presence").setup()
end

return M
