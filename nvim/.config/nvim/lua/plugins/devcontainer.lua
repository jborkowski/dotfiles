-- Dev container support (docker/podman). Only loads when a runtime is available.
return {
  'https://codeberg.org/esensar/nvim-dev-container',
  enabled = function()
    return vim.fn.executable("docker") == 1 or vim.fn.executable("podman") == 1
  end,
  config = function()
    require("devcontainer").setup({
      generate_commands = true,
      autocommands = { init = false, clean = false, update = false },
    })
  end,
}
