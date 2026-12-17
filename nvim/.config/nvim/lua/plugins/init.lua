-- Misc small plugins that need no configuration beyond a one-liner.
return {
  { "dstein64/vim-startuptime", cmd = "StartupTime", init = function() vim.g.startuptime_tries = 10 end },
  { "nvim-tree/nvim-web-devicons", lazy = true },
}
