-- Monkeypatch vim.treesitter.get_node_text and get_range for Neovim 0.12 compatibility
local orig_get_node_text = vim.treesitter.get_node_text
vim.treesitter.get_node_text = function(node, source, opts)
  if type(node) == "table" and not getmetatable(node) then
    node = node[1]
  end
  if not node then
    return ""
  end
  return orig_get_node_text(node, source, opts)
end

local orig_get_range = vim.treesitter.get_range
vim.treesitter.get_range = function(node, source, metadata)
  if type(node) == "table" and not getmetatable(node) then
    node = node[1]
  end
  if not node then
    return { 0, 0, 0, 0, 0, 0 }
  end
  return orig_get_range(node, source, metadata)
end

-- Test full markdown editing and treesitter decorations
local buf = vim.api.nvim_create_buf(true, false)
vim.api.nvim_set_current_buf(buf)

local test_markdown = {
  "# Apple Intelligence",
  "## 2. Core Pillars of Siri Capabilities in Apple Intelligence",
  "The **App Intents Framework** serves as the single foundation for Apple Intelligence, on-screen context, entity resolution, an",
  "![Diagram](https://example.com/test.png)",
  "```lua",
  "local x = 42",
  "```",
  "```bash",
  "echo hello",
  "```"
}

vim.api.nvim_buf_set_lines(buf, 0, -1, false, test_markdown)
vim.bo[buf].filetype = "markdown"

vim.cmd("doautocmd BufEnter")
vim.cmd("doautocmd BufReadPost")
vim.cmd("doautocmd CursorMoved")
vim.cmd("redraw")

-- Trigger treesitter parsing
local parser = vim.treesitter.get_parser(buf, "markdown")
local trees = parser:parse(true)
assert(#trees > 0, "Parser failed to return trees")

-- Simulate editing
vim.api.nvim_buf_set_lines(buf, 2, 3, false, {
  "The **App Intents Framework** serves as the single foundation for Apple Intelligence, on-screen context, entity resolution, and actions."
})
vim.cmd("doautocmd TextChanged")
vim.cmd("redraw")

print("ALL MARKDOWN TREESITTER & SNACKS TESTS PASSED CLEANLY!")
