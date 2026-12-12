local M = {}

M.plugins = {
  { src = "https://github.com/sainnhe/gruvbox-material" },
  { src = "https://github.com/nvim-lualine/lualine.nvim" },
  { src = "https://github.com/rachartier/tiny-cmdline.nvim" },
}

M.setup = function()
  local lualine_lib = require("lualine")
  local tiny_cmdline_lib = require("tiny-cmdline")

  -- Neovide settings
  if vim.g.neovide then
    vim.g.neovide_opacity = 0.9
    vim.g.neovide_normal_opacity = 0.9
    vim.o.winblend = 20
    vim.o.pumblend = 20
    vim.g.neovide_cursor_animate_in_insert_mode = true
    vim.g.neovide_floating_blur_amount_x = 2.0
    vim.g.neovide_floating_blur_amount_y = 2.0
    vim.g.neovide_floating_corner_radius = 0.3
    vim.g.neovide_floating_z_height = 10.0
    vim.g.neovide_scale_factor = 1.0
    vim.g.neovide_text_gamma = 1
    vim.g.neovide_text_contrast = 0.1
    vim.g.neovide_refresh_rate = 100
    vim.o.guifont = "Maple Mono NF,JetBrainsMono_Nerd_Font:h9:#e-subpixelantialias:#h-slight"
    vim.g.neovide_padding_left = 12
    vim.g.neovide_padding_right = 12
    vim.g.neovide_padding_top = 12
    vim.g.neovide_padding_bottom = 12
    vim.g.neovide_cursor_vfx_mode = "pixiedust"
    vim.g.neovide_cursor_vfx_opacity = 200
    vim.g.neovide_cursor_vfx_particle_lifetime = 1.5
    vim.g.neovide_cursor_vfx_particle_highlight_lifetime = 0.2
    vim.g.neovide_cursor_vfx_particle_density = 1.5
    vim.g.neovide_cursor_short_animation_length = 0.54

    vim.keymap.set({ "n", "v" }, "<C-=>", function()
      vim.g.neovide_scale_factor = vim.g.neovide_scale_factor + 0.1
    end, { desc = "Increase Neovide Scale" })

    vim.keymap.set({ "n", "v" }, "<C-->", function()
      vim.g.neovide_scale_factor = vim.g.neovide_scale_factor - 0.1
    end, { desc = "Decrease Neovide Scale" })

    vim.keymap.set({ "n", "v" }, "<C-0>", function()
      vim.g.neovide_scale_factor = 1.0
    end, { desc = "Reset Neovide Scale" })
  end

  vim.g.gruvbox_material_enable_italic = true
  vim.g.gruvbox_material_enable_bold = false
  vim.g.gruvbox_material_transparent_background = not vim.g.neovide
  vim.g.gruvbox_material_foreground = "original"
  vim.g.gruvbox_material_background = "medium"

  vim.cmd.colorscheme("gruvbox-material")

  local function macro_recording()
      local recording_register = vim.fn.reg_recording()
      if recording_register == "" then
          return ""
      else
          return "🔴 Recording @" .. recording_register
      end
  end

  lualine_lib.setup {
    options = {
      theme = "gruvbox-material",
    },
    sections = {
      lualine_b = { 'branch', 'diff', 'diagnostics' },
      lualine_c = { macro_recording },
    }
  }

  vim.api.nvim_create_autocmd("RecordingEnter", { callback = function() require('lualine').refresh() end })
  vim.api.nvim_create_autocmd("RecordingLeave", { callback = function() require('lualine').refresh() end })

  tiny_cmdline_lib.setup {
    border = "solid",
  }

  local normal = vim.api.nvim_get_hl(0, { name = "NormalFloat" })
  local bg_hex = string.format("#%06x", normal.bg)
  vim.api.nvim_set_hl(0, "TinyCmdlineNormal", { bg = bg_hex })

  local hl = vim.api.nvim_set_hl

  local function make_keywords_bold()
    for name, _ in pairs(vim.api.nvim_get_hl(0, {})) do
      if name:lower():find("keyword") then
        local hl_def = vim.api.nvim_get_hl(0, { name = name, link = false })
        hl_def.bold = true
        vim.api.nvim_set_hl(0, name, hl_def)
      end
    end
  end

  vim.api.nvim_create_autocmd("ColorScheme", {
    pattern = "*",
    callback = make_keywords_bold,
  })
  make_keywords_bold()

  hl(0, "CursorLine", { bg = "NONE" })
end

return M
