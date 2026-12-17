local bufnr = vim.api.nvim_get_current_buf()
local root = vim.fs.root(bufnr, { "go.work", "go.mod", ".git" }) or vim.fn.getcwd()

local ok, wk = pcall(require, "which-key")
if ok then
  wk.add({ { "<localleader>G", group = "Go", buffer = bufnr } })
end

local function terminal(key, command, desc)
  vim.keymap.set("n", "<localleader>G" .. key, function()
    require("snacks.terminal").toggle(command, { cwd = root })
  end, { buffer = bufnr, silent = true, desc = "Go: " .. desc })
end

terminal("b", { "go", "build", "./..." }, "build packages")
terminal("r", { "go", "run", "." }, "run package")
terminal("t", { "go", "test", "./..." }, "test packages")
