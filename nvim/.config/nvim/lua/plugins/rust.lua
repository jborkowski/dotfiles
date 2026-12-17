vim.g.rustaceanvim = function()
  local capabilities = vim.lsp.protocol.make_client_capabilities()
  local ok, cmp_lsp = pcall(require, 'cmp_nvim_lsp')
  if ok then
    capabilities = vim.tbl_deep_extend('force', capabilities, cmp_lsp.default_capabilities())
  end

  return {
    tools = {
      test_executor_alias = "neotest",

      runnables = {
        use_telescope = true,
      },
    },
    server = {
      capabilities = capabilities,
      cmd = function()
        -- Use system rust-analyzer installed via rustup
        return { 'rust-analyzer' }
      end,
      on_attach = function(client, bufnr)
        local common = require('plugins.lspconfig.common')
        common.set_mappings(client, bufnr, {
          ['K'] = {
            cmd = function()
              vim.cmd.RustLsp({ 'hover', 'actions' })
            end,
            desc = '[Rust] LSP hover',
          },
        })

        local ok, wk = pcall(require, 'which-key')
        if ok then
          wk.add({ { '<localleader>R', group = 'Rust', buffer = bufnr } })
        end

        local function map(key, action, desc)
          vim.keymap.set('n', '<localleader>R' .. key, action, {
            buffer = bufnr,
            silent = true,
            desc = 'Rust: ' .. desc,
          })
        end

        map('r', '<cmd>RustLsp runnables<cr>', 'runnables')
        map('l', '<cmd>RustLsp! runnables<cr>', 'run last runnable')
        map('d', '<cmd>RustLsp! debug<cr>', 'debug target')
        map('m', '<cmd>RustLsp! expandMacro<cr>', 'expand macro')
        map('t', function()
          require('neotest').run.run(vim.fn.expand('%'))
        end, 'test current file')

        local root = vim.fs.root(bufnr, { 'Cargo.toml', '.git' }) or vim.fn.getcwd()
        map('b', function()
          require('snacks.terminal').toggle({ 'cargo', 'build' }, { cwd = root })
        end, 'cargo build')
        map('c', function()
          require('snacks.terminal').toggle({ 'cargo', 'check' }, { cwd = root })
        end, 'cargo check')
      end,

      default_settings = {
        ['rust-analyzer'] = {
          checkOnSave = true,
          procMacro = {
            enable = true,
            ignored = {
              ['async-trait'] = { 'async_trait' },
              ['napi-derive'] = { 'napi' },
              ['async-recursion'] = { 'async_recursion' },
              ['async-std'] = { 'async_std' },
            },
          },
          files = {
            excludeUnlinkdFiles = true,
          },
          diagnostics = {
            enable = true,
            disabled = { "unlinked-file" },
          },
          completion = {
            snippets = {
              custom = {
                ['Collect into Vec'] = {
                  postfix = 'cv',
                  body = '${receiver}.collect::<Vec<_>>()',
                  description = 'Collects iterator into a Vec of an inferred type.',
                  scope = 'expr',
                },
                ['Collect'] = {
                  postfix = 'cl',
                  body = '${receiver}.collect::<$1>()',
                  description = 'Collects iterator into a Vec of an inferred type.',
                  scope = 'expr',
                },
                ['Filter Map Results'] = {
                  postfix = 'oks',
                  body = '${receiver}.filter_map(Result::ok)',
                  description =
                  'Filters an iterator of Results to Ok variants and maps it to its inner type.',
                  scope = 'expr',
                },
                ['Wrap with new'] = {
                  postfix = 'new',
                  body = '$1::new(${receiver})$0',
                  scope = 'expr',
                },
                ['Drop'] = {
                  postfix = 'drop',
                  body = 'drop(${receiver})',
                  scope = 'expr',
                },
                ['Clone Self'] = {
                  postfix = 'clsf',
                  body = 'let ${receiver} = ${receiver}.clone();$1',
                  scope = 'expr',
                },
              }
            }
          }
        }
      }
    }
  }
end


return {
  'mrcjkb/rustaceanvim',
  version = '*',
  ft = { 'rust' },
}
