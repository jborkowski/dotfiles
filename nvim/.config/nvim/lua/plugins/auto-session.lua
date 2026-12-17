return {
  'rmagatti/auto-session',
  lazy = false,
  init = function()
    vim.opt.sessionoptions:append({ "localoptions", "globals" })
    if vim.g.FormatOnSave == nil then
      vim.g.FormatOnSave = 1
    end
  end,

  keys = function()
    return {
      { "<leader>ss", ":SessionSave<CR>",    desc = "Save Session" },
      { "<leader>sr", ":SessionRestore<CR>", desc = "Restore Session" },
      { "<leader>sl", ":AutoSession search<CR>", desc = "Search sessions" },
    }
  end,

  ---enables autocomplete for opts
  ---@module "auto-session"
  ---@type AutoSession.Config
  opts = {
    suppressed_dirs = { '~/', '~/Downloads', '/' },
    root_dir = '~/.local/state/nvim/sessions/',
    auto_restore = false,
    enabled = true,
    purge_after_minutes = 14400,

    session_lens = {
      load_on_setup = false,
      picker_opts = {},
      previewer = false,

      mappings = {
        delete_session = { "i", "<C-D>" },
        alternate_session = { "i", "<C-S>" },
        copy_session = { "i", "<C-Y>" },
      },

      session_control = {
        control_dir = '~/.local/state/nvim/auto_sessions/',
        control_filename = "session_control.json",
      },
    },
  }

}
