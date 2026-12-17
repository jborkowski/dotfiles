local bufnr = vim.api.nvim_get_current_buf()
local root = vim.fs.root(bufnr, function(name)
  return name == "Package.swift"
      or name == ".git"
      or name:match("%.xcodeproj$") ~= nil
      or name:match("%.xcworkspace$") ~= nil
end) or vim.fn.getcwd()

local ok, wk = pcall(require, "which-key")
if ok then
  wk.add({ { "<localleader>S", group = "Swift", buffer = bufnr } })
end

local function terminal(key, command, desc)
  vim.keymap.set("n", "<localleader>S" .. key, function()
    require("snacks.terminal").toggle(command, { cwd = root })
  end, { buffer = bufnr, silent = true, desc = "Swift: " .. desc })
end

vim.keymap.set("n", "<localleader>Sf", function()
  require("conform").format({ bufnr = bufnr, async = true, lsp_format = "fallback" })
end, { buffer = bufnr, silent = true, desc = "Swift: format buffer" })

terminal("l", { "swiftlint", "lint", "--path", vim.api.nvim_buf_get_name(bufnr) }, "lint file")

if vim.fn.filereadable(root .. "/Package.swift") == 1 then
  terminal("b", { "swift", "build" }, "build package")
  terminal("r", { "swift", "run" }, "run package")
  terminal("t", { "swift", "test" }, "test package")
end
