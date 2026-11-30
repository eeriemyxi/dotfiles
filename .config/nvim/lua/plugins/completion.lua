local blink_cmp_lib = require("blink.cmp")

blink_cmp_lib.build():pwait()
blink_cmp_lib.setup {
  completion = { documentation = { auto_show = true } },
  signature = { enabled = true },
  cmdline = {
    enabled = true,
    keymap = { preset = "cmdline" },
    completion = { menu = { auto_show = true } },
  },
}
