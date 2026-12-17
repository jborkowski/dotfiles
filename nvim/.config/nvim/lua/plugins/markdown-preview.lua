-- Markdown live preview in browser (Mermaid, KaTeX, sync scroll).
-- Keymap `,p` is defined in after/ftplugin/markdown.lua.
return {
  "iamcco/markdown-preview.nvim",
  cmd = { "MarkdownPreviewToggle", "MarkdownPreview", "MarkdownPreviewStop" },
  ft = { "markdown" },
  build = "cd app && ./install.sh",
  init = function()
    vim.g.mkdp_filetypes = { "markdown" }
    vim.g.mkdp_auto_close = 1
  end,
}
