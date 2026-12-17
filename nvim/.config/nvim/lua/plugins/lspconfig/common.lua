local M = {}

vim.api.nvim_create_user_command('LspInlayHints', function()
  local filter = { bufnr = vim.api.nvim_get_current_buf() }
  local current_setting = vim.lsp.inlay_hint.is_enabled(filter)
  vim.lsp.inlay_hint.enable(not current_setting, filter)
end, {})

vim.api.nvim_create_user_command('LspToggleFormatting', function()
  vim.g.FormatOnSave = vim.g.FormatOnSave == 0 and 1 or 0
  local state = vim.g.FormatOnSave == 1 and "enabled" or "disabled"
  vim.notify("Format on save " .. state .. " for this session", vim.log.levels.INFO)
  if package.loaded.lualine then
    require('lualine').refresh({ place = { 'statusline' } })
  end
end, {})

-- Keep only mappings that Neovim 0.12 does not provide by default.
-- Native defaults include K, gra, gri, grn, grr, grt, grx, gO, [d, ]d,
-- <C-w>d, and <C-s> in Insert mode.
local default_lsp_mappings = {
  ['gd'] = { cmd = vim.lsp.buf.definition, desc = 'Go to definition' },
  ['<leader>cf'] = { cmd = vim.lsp.buf.format, desc = 'Format document' },
  ['<leader>tf'] = { cmd = ':LspToggleFormatting<CR>', desc = 'Toggle format on save' },
}

local local_lsp_actions = {
  { key = 'a', method = 'textDocument_codeAction', action = vim.lsp.buf.code_action, desc = 'code action' },
  { key = 'd', method = 'textDocument_definition', action = vim.lsp.buf.definition, desc = 'definition' },
  { key = 'h', method = 'textDocument_hover', action = vim.lsp.buf.hover, desc = 'hover' },
  { key = 'i', method = 'textDocument_implementation', action = vim.lsp.buf.implementation, desc = 'implementation' },
  { key = 'l', method = 'textDocument_codeLens', action = vim.lsp.codelens.run, desc = 'run code lens' },
  { key = 'n', method = 'textDocument_rename', action = vim.lsp.buf.rename, desc = 'rename' },
  { key = 'r', method = 'textDocument_references', action = vim.lsp.buf.references, desc = 'references' },
  { key = 's', method = 'textDocument_documentSymbol', action = vim.lsp.buf.document_symbol, desc = 'document symbols' },
  { key = 't', method = 'textDocument_typeDefinition', action = vim.lsp.buf.type_definition, desc = 'type definition' },
  { key = '=', method = 'textDocument_formatting', action = vim.lsp.buf.format, desc = 'format document' },
}

M.set_mappings = function(client, bufnr, nmap_mappings)
  local mappings = vim.tbl_extend('force', default_lsp_mappings, nmap_mappings or {})
  if client.server_capabilities.inlayHintProvider then
    mappings['gh'] = { cmd = ':LspInlayHints<CR>', desc = '[lsp] toggle inlay hints' }
  end
  for key, item in pairs(mappings) do
    vim.keymap.set('n', key, item.cmd, { buffer = bufnr, desc = item.desc, noremap = true, silent = true })
  end

end

M.set_local_actions = function(client, bufnr)
  -- File-local, discoverable LSP actions under comma. Only advertise methods
  -- supported by this client so Which-Key does not show dead entries.
  for _, item in ipairs(local_lsp_actions) do
    if client:supports_method(vim.lsp.protocol.Methods[item.method], bufnr) then
      vim.keymap.set('n', '<localleader>' .. item.key, item.action, {
        buffer = bufnr,
        desc = 'LSP: ' .. item.desc,
        silent = true,
      })
    end
  end

  -- Copilot only provides inline completion, so a diagnostic action would be dead.
  if client.name ~= 'copilot' then
    vim.keymap.set('n', '<localleader>e', vim.diagnostic.open_float, {
      buffer = bufnr,
      desc = 'LSP: diagnostic at cursor',
      silent = true,
    })
  end
end

return M
