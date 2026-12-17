return {
  "nvim-lualine/lualine.nvim",
  event = { "InsertEnter", "CmdLineEnter" },
  dependencies = {
    "nvim-tree/nvim-web-devicons",
  },
  lazy = false,

  opts = function(_, opts)
    local function show_macro_recording()
      local recording_register = vim.fn.reg_recording()
      if recording_register == "" then
        return ""
      else
        return "Recording @" .. recording_register
      end
    end

    local function show_progress()
      return vim.ui.progress_status() or ""
    end

    local function show_format_state()
      return vim.g.FormatOnSave == 0 and "format:off" or ""
    end

    vim.api.nvim_create_autocmd("RecordingEnter", {
      callback = function()
        require("lualine").refresh({
          place = { "statusline" },
        })
      end,
    })

    vim.api.nvim_create_autocmd("RecordingLeave", {
      callback = function()
        local timer = vim.uv.new_timer()
        timer:start(
          50,
          0,
          vim.schedule_wrap(function()
            require("lualine").refresh({
              place = { "statusline" },
            })
          end)
        )
      end,
    })

    opts.options = {
      icons_enabled = true,

      theme = "auto",
      component_separators = { left = "", right = "" },
      section_separators = { left = "", right = "" },
      disabled_filetypes = {
        inactive_winbar = {},
        statusline = { "alpha", "dashboard", "fzf", "lazy", "mason", "TelescopePrompt", },
        tabline = {},
        winbar = {},
      },
      ignore_focus = {},
      always_divide_middle = true,
      globalstatus = true,
      refresh = {
        statusline = 5000,  -- Refresh less often to reduce git command frequency
        tabline = 5000,
        winbar = 5000,
      },
    }

    opts.sections = {
      lualine_a = { "mode" },
      lualine_b = {
        {
          "branch",
          -- Cache git info to reduce slow git command warnings
          on_click = function() end,
        },
        {
          "diff",
          -- Reduce frequency of git status checks
          on_click = function() end,
        },
        "diagnostics"
      },
      lualine_c = { "filename" },
      lualine_x = {
        { show_format_state, color = { fg = "#f38ba8" } },
        { show_progress },
        { show_macro_recording },
        { "progress",           separator = " ",                  padding = { left = 1, right = 0 } },
        { "location",           padding = { left = 0, right = 1 } },
      },
      lualine_y = { "fileformat", "filetype" },
      lualine_z = { "encoding" },
    }

    opts.tabline = {}
    opts.winbar = {}
    opts.inactive_winbar = {}
    opts.extensions = { "lazy" }
  end,
}
