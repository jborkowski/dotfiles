-- Markdown-local actions. These appear under the comma local leader in Which-Key.
vim.wo.foldmethod = "expr"
vim.wo.foldexpr = "v:lua.vim.treesitter.foldexpr()"
vim.wo.foldenable = true
vim.wo.foldlevel = 99

local function map(lhs, rhs, desc)
  vim.keymap.set("n", "<localleader>" .. lhs, rhs, {
    buffer = true,
    silent = true,
    desc = "Markdown: " .. desc,
  })
end

map("f", function()
  local ok = pcall(vim.cmd, "normal! za")
  if not ok then
    vim.notify("No fold under cursor", vim.log.levels.INFO)
  end
end, "toggle fold")

map("F", function()
  if vim.wo.foldlevel == 0 then
    vim.cmd("normal! zR")
  else
    vim.cmd("normal! zM")
  end
end, "toggle all folds")

map("c", function()
  vim.wo.conceallevel = vim.wo.conceallevel == 0 and 2 or 0
  vim.notify("Markdown conceal " .. (vim.wo.conceallevel == 0 and "off" or "on"))
end, "toggle conceal")

map("x", function()
  local line = vim.api.nvim_get_current_line()
  local updated, count = line:gsub("%[ %]", "[x]", 1)
  if count == 0 then
    updated, count = line:gsub("%[[xX]%]", "[ ]", 1)
  end
  if count == 0 then
    vim.notify("No Markdown task checkbox on this line", vim.log.levels.INFO)
    return
  end
  vim.api.nvim_set_current_line(updated)
end, "toggle task checkbox")

map("p", "<cmd>MarkdownPreviewToggle<cr>", "toggle live preview")
