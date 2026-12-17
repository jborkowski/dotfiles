-- Auto-close brackets, quotes, etc.
return {
  "windwp/nvim-autopairs",
  event = { "BufReadPost", "BufNewFile" },
  opts = {
    check_ts = true,
    disable_filetype = { "TelescopePrompt", "spectre_panel", "lisp" },
    fast_wrap = { map = "<M-e>" },
    ts_config = {
      lua = { "string", "source" },
      javascript = { "string", "template_string" },
      java = false,
      rust = true,
    },
  },
}
