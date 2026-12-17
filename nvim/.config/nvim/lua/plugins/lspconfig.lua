return {
  'neovim/nvim-lspconfig',
  event = { "BufReadPre", "BufNewFile" },
  dependencies = {
    'williamboman/mason.nvim',
    'hrsh7th/cmp-nvim-lsp',
    'hrsh7th/cmp-buffer',
    'hrsh7th/cmp-path',
    'hrsh7th/cmp-cmdline',
    'hrsh7th/nvim-cmp',
    'srghma/nvimmer-ps',
  },
  config = function()
    local cmp_lsp = require 'cmp_nvim_lsp'
    local common = require('plugins.lspconfig.common')

    local function safe_enable(server, cmd)
      if cmd and vim.fn.executable(cmd) == 0 then
        return
      end
      pcall(vim.lsp.enable, server)
    end

    local function enable_with_mason(server)
      local registry = require("mason-registry")
      local mappings = require("mason-lspconfig.mappings").get_mason_map()
      local package_name = mappings.lspconfig_to_package[server]

      if not package_name then
        vim.notify("No Mason package mapped for LSP config '" .. server .. "'", vim.log.levels.WARN)
        vim.lsp.enable(server)
        return
      end

      local package = registry.get_package(package_name)
      if package:is_installed() then
        vim.lsp.enable(server)
        vim.notify("Enabled LSP " .. server, vim.log.levels.INFO)
        return
      end

      vim.notify(string.format("Installing %s for LSP %s...", package_name, server), vim.log.levels.INFO)
      package:install():once("closed", vim.schedule_wrap(function()
        if not package:is_installed() then
          vim.notify("Failed to install " .. package_name, vim.log.levels.ERROR)
          return
        end

        -- Toggle so a config that previously failed to spawn is retried now.
        vim.lsp.enable(server, false)
        vim.lsp.enable(server)
        vim.notify(string.format("Installed %s and enabled LSP %s", package_name, server), vim.log.levels.INFO)
      end))
    end

    vim.api.nvim_create_user_command("LspEnable", function(opts)
      enable_with_mason(opts.args)
    end, {
      nargs = 1,
      desc = "Install an LSP with Mason when needed, then enable it",
      complete = function()
        return require("mason-lspconfig").get_available_servers()
      end,
    })

    local on_attach = function(client, bufnr)
      common.set_mappings(client, bufnr)
    end

    local capabilities = vim.tbl_deep_extend(
      'force',
      vim.lsp.protocol.make_client_capabilities(),
      cmp_lsp.default_capabilities()
    )
    capabilities.textDocument.completion.completionItem.snippetSupport = true

    local default_flags = { debounce_text_changes = 100 }
    local default_config = {
      capabilities = capabilities,
      on_attach = on_attach,
      flags = default_flags,
    }

    vim.lsp.config('lua_ls', vim.tbl_extend('force', default_config, {
      on_init = function(client)
        local path = client.workspace_folders[1].name
        if not vim.uv.fs_stat(path .. '/.luarc.json') and not vim.uv.fs_stat(path .. '/.luarc.jsonc') then
          client.config.settings = vim.tbl_deep_extend('force', client.config.settings, {
            Lua = {
              diagnostics = {
                telemetry = { enable = false },
                globals = { 'vim', 'hs' },
              },
              runtime = {
                version = 'LuaJIT',
              },
              workspace = {
                checkThirdParty = false,
                library = {
                  vim.env.VIMRUNTIME
                }
              },
            },
          })

          client.notify('workspace/didChangeConfiguration', { settings = client.config.settings })
        end
        return true
      end
    }))
    safe_enable('lua_ls', 'lua-language-server')

    vim.lsp.config('hls', vim.tbl_extend('force', default_config, {
      cmd = { "haskell-language-server-wrapper", "--lsp" },
      root_dir = function(bufnr, on_dir)
        local root = vim.fs.root(bufnr, function(name)
          return name:match("%.cabal$") ~= nil
              or name == "stack.yaml"
              or name == "cabal.project"
              or name == "package.yaml"
              or name == "hie.yaml"
        end)
        if root then on_dir(root) end
      end,
      settings = {
        haskell = {
          formattingProvider = "fourmolu",
          plugin = {
            hlint = {
              globalOn = true
            },
            fourmolu = {
              globalOn = false
            }
          }
        }
      }
    }))
    safe_enable('hls', 'haskell-language-server-wrapper')

    vim.lsp.config('purescriptls', vim.tbl_extend('force', default_config, {
      on_attach = function(client, bufnr)
        require("nvimmer-ps").setup_on_attach(client, bufnr)
      end,
      on_init = function(client)
        require("nvimmer-ps").setup_on_init(client)
      end,
      filetypes = { "purescript" },
      root_dir = function(bufnr, on_dir)
        local path = vim.api.nvim_buf_get_name(bufnr)
        if path:match("/.spago/") then return end
        local root = vim.fs.root(bufnr, { "bower.json", "psc-package.json", "spago.yaml", "spago.dhall" })
        if root then on_dir(root) end
      end,
      settings = {
        purescript = {
          formatter = "purs-tidy",
          addPscPackageSources = true,
          addNpmPath = true
        }
      },
      flags = {
        debounce_text_changes = 150,
      }
    }))
    safe_enable('purescriptls', 'purescript-language-server')

    vim.lsp.config('rnix', default_config)
    safe_enable('rnix', 'rnix-lsp')

    vim.lsp.config('cssls', default_config)
    safe_enable('cssls', 'vscode-css-language-server')

    vim.lsp.config('html', default_config)
    safe_enable('html', 'vscode-html-language-server')

    vim.lsp.config('clangd', default_config)
    safe_enable('clangd', 'clangd')

    vim.lsp.config('marksman', default_config)
    safe_enable('marksman', 'marksman')

    vim.lsp.config('bashls', default_config)
    safe_enable('bashls', 'bash-language-server')

    vim.lsp.config('ts_ls', default_config)
    safe_enable('ts_ls', 'typescript-language-server')

    -- oxfmt is both a formatter and an LSP server for web filetypes.
    safe_enable('oxfmt', 'oxfmt')

    vim.lsp.config('svelte', default_config)
    safe_enable('svelte', 'svelteserver')

    vim.lsp.config('terraform_lsp', vim.tbl_extend('force', default_config, {
      filetypes = { "terraform", "terraform-vars", "hcl" },
      root_dir = function(bufnr, on_dir)
        local root = vim.fs.root(bufnr, { ".terraform", ".git" })
        on_dir(root or vim.fs.dirname(vim.api.nvim_buf_get_name(bufnr)))
      end,
    }))
    safe_enable('terraform_lsp', 'terraform-lsp')

    vim.lsp.config('gopls', vim.tbl_extend('force', default_config, {
      cmd = { "gopls" },
      filetypes = { "go", "gomod", "gowork", "gotmpl" },
      root_dir = function(bufnr, on_dir)
        local root = vim.fs.root(bufnr, { "go.work", "go.mod", ".git" })
        on_dir(root or vim.fs.dirname(vim.api.nvim_buf_get_name(bufnr)))
      end,
      settings = {
        gopls = {
          analyses = {
            unusedparams = true,
          },
          staticcheck = true,
        },
      },
    }))
    safe_enable('gopls', 'gopls')

    vim.lsp.config('postgres_lsp', default_config)
    safe_enable('postgres_lsp', 'postgres_lsp')

    vim.lsp.config('pylsp', default_config)
    safe_enable('pylsp', 'pylsp')

    vim.lsp.config('ty', default_config)
    safe_enable('ty', 'ty')

    vim.lsp.config('yamlls', default_config)
    safe_enable('yamlls', 'yaml-language-server')

    vim.lsp.config('zls', vim.tbl_extend('force', default_config, {
      settings = {
        zls = {
        }
      }
    }))
    safe_enable('zls', 'zls')

    vim.lsp.config('redsl', vim.tbl_extend('force', default_config, {
      cmd = { "dsl", "lsp" },
      filetypes = { "redsl", "haskell", "purescript", "typescript" },
      root_dir = function(bufnr, on_dir)
        local root = vim.fs.root(bufnr, { ".git" })
        if root then on_dir(root) end
      end,
    }))
    safe_enable('redsl', 'dsl')

    vim.lsp.config('circleci', vim.tbl_extend('force', default_config, {
      cmd = { "circleci-yaml-language-server", "--stdio" },
      filetypes = { "yaml", "yml" },
      root_dir = function(bufnr, on_dir)
        local root = vim.fs.root(bufnr, { ".git" })
        on_dir(root or vim.fs.dirname(vim.api.nvim_buf_get_name(bufnr)))
      end,
      single_file_support = true,
    }))
    safe_enable('circleci', 'circleci-yaml-language-server')

    vim.lsp.config('harper_ls', default_config)
    safe_enable('harper_ls', 'harper-ls')

    vim.lsp.config('solargraph', default_config)
    safe_enable('solargraph', 'solargraph')

    -- Neovim 0.12 provides native LSP inline completion for Copilot.
    -- Keep nvim-lspconfig's Copilot on_attach so its sign-in commands remain available.
    safe_enable('copilot', 'copilot-language-server')

    vim.lsp.config('sourcekit', vim.tbl_extend('force', default_config, {
      cmd = { "sourcekit-lsp" },
      filetypes = { "swift", "objc", "objcpp" },
      root_dir = function(bufnr, on_dir)
        local root = vim.fs.root(bufnr, function(name)
          return name == "Package.swift"
              or name == ".git"
              or name:match("%.xcodeproj$") ~= nil
              or name:match("%.xcworkspace$") ~= nil
        end)
        on_dir(root or vim.fs.dirname(vim.api.nvim_buf_get_name(bufnr)))
      end,
    }))
    safe_enable('sourcekit', 'sourcekit-lsp')

    vim.api.nvim_create_autocmd('LspAttach', {
      group = vim.api.nvim_create_augroup('UserLspConfig', { clear = true }),
      callback = function(ev)
        local client = vim.lsp.get_client_by_id(ev.data.client_id)
        if not client then return end

        common.set_local_actions(client, ev.buf)

        if client:supports_method(vim.lsp.protocol.Methods.textDocument_inlineCompletion, ev.buf) then
          vim.lsp.inline_completion.enable(true, { bufnr = ev.buf })
          vim.keymap.set('i', '<M-]>', function()
            vim.lsp.inline_completion.select({ bufnr = ev.buf, count = 1 })
          end, { buffer = ev.buf, desc = 'Next inline completion' })
          vim.keymap.set('i', '<M-[>', function()
            vim.lsp.inline_completion.select({ bufnr = ev.buf, count = -1 })
          end, { buffer = ev.buf, desc = 'Previous inline completion' })
        end
      end,
    })

    require('mason-lspconfig').setup({
      automatic_enable = false,
    })
  end,
}
