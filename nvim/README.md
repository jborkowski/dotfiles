# Neovim Configuration

Lazy.nvim-based Neovim configuration with LSP support.

See [NEOVIM-0.12.md](NEOVIM-0.12.md) for the migration notes, native replacements,
key changes, retained-plugin rationale, and validation instructions.

## Requirements

- Neovim 0.12 or newer
- Git, curl, tar, and a C compiler
- `tree-sitter-cli` 0.26.1 or newer (required to build parsers)

On macOS with Homebrew:

```bash
brew install tree-sitter-cli
```

On other systems, install `tree-sitter-cli` with your OS package manager and verify it is available on `PATH`:

```bash
tree-sitter --version
```

Native Copilot completion also requires:

```bash
npm install --global @github/copilot-language-server
```

Then open Neovim and run `:Lazy sync` to install plugins and rebuild parsers.

## LSP Servers

### TypeScript / JavaScript

Uses `typescript-language-server` through nvim-lspconfig's `ts_ls` configuration.
`oxfmt` is also enabled as a formatting LSP when installed.

Install through the config's install-aware command:

```vim
:LspEnable ts_ls
:LspEnable oxfmt
```

Or install directly with Mason (`:LspInstall ts_ls`, `:LspInstall oxfmt`).

### Primary languages: Swift, Rust, and Go

On macOS, install the native tools with:

```bash
brew install rust rust-analyzer goimports swiftformat swiftlint
```

Go itself and Apple's Swift toolchain must also be on `PATH`. SourceKit LSP ships
with Xcode Command Line Tools. Install Gopls through Neovim:

```vim
:LspEnable gopls
```

Support includes:

- Swift: SourceKit LSP, Swift Treesitter, SwiftFormat, SwiftLint, Swift Package actions.
- Rust: Rustaceanvim/rust-analyzer, Rust Treesitter, rustfmt, Neotest, Cargo actions.
- Go: Gopls, Go Treesitter, goimports/gofmt, build/run/test actions.

Other configured servers are enabled when their executable exists. Install a
Mason-backed server explicitly with `:LspEnable <name>`; Neovim's lowercase
`:lsp enable` does not install missing programs.

## Completion architecture

Regular LSP completion uses `nvim-cmp`:

1. `cmp-nvim-lsp` advertises completion/snippet capabilities to Gopls,
   SourceKit, rust-analyzer, and the other configured clients.
2. The `nvim_lsp` CMP source receives their completion items.
3. Buffer, path, command-line, spell, calculator, and Nvlime sources remain
   available through CMP.

Neovim 0.12 native inline completion is used separately for Copilot. `<Tab>`
accepts a visible inline suggestion first, then falls through to CMP. Native
popup completion (`vim.lsp.completion.enable`) is intentionally not enabled at
the same time as CMP, avoiding two competing completion menus.

## Key Bindings

`<leader>` is Space and `<localleader>` is comma. Which-Key intentionally
shows only these two namespaces to avoid listing noisy builtin prefixes.

### Native LSP and diagnostics

| Key | Action |
|-----|--------|
| `gd` | Go to definition |
| `K` | Hover documentation |
| `gra` | Code action |
| `gri` | Implementation |
| `grn` | Rename symbol |
| `grr` | References |
| `grt` | Type definition |
| `grx` | Run code lens |
| `gO` | Document symbols |
| `<C-s>` in Insert mode | Signature help |
| `[d` / `]d` | Previous/next diagnostic |
| `[D` / `]D` | First/last diagnostic |
| `<C-w>d` | Diagnostic float |
| `<leader>cf` | Format document |
| `<leader>tf` | Toggle format on save for the current session |

### Local actions (`,...`)

Which-Key builds this menu per buffer. LSP entries appear only when the attached
server supports them; filetypes can add their own actions.

| Key | Action |
|-----|--------|
| `,a` | LSP code action |
| `,d` | Definition |
| `,e` | Diagnostic at cursor |
| `,h` | Hover |
| `,i` | Implementation |
| `,l` | Run code lens |
| `,n` | Rename |
| `,r` | References |
| `,s` | Document symbols |
| `,t` | Type definition |
| `,=` | Format document |

Language action groups:

| Prefix | Actions |
|--------|---------|
| `,G` in Go | `b` build, `r` run, `t` test |
| `,R` in Rust | `b` build, `c` check, `d` debug, `l` last runnable, `m` macro, `r` runnables, `t` test file |
| `,S` in Swift | `f` format, `l` lint; Swift packages also add `b` build, `r` run, `t` test |

For Markdown:

| Key | Action |
|-----|--------|
| `,f` | Toggle fold under cursor |
| `,F` | Toggle all folds |
| `,c` | Toggle conceal |
| `,x` | Toggle task checkbox |
| `,p` | Toggle live Markdown preview with Mermaid/KaTeX |




### Leader groups

| Prefix | Group |
|--------|-------|
| `<leader>b` | Buffers |
| `<leader>c` | Code / LSP |
| `<leader>f` | Files |
| `<leader>g` | Git |
| `<leader>h` | Harpoon |
| `<leader>o` | Open |
| `<leader>p` | Project |
| `<leader>s` | Sessions |
| `<leader>t` | Toggle |
| `<leader>x` | Diagnostics |
| `<localleader>` (`,`) | Filetype-local commands |

## Commands

- `:LspEnable <server>` - Install through Mason when needed, then enable the LSP
- `:LspInstall <server>` - Install an LSP through Mason without enabling it
- `:LspInlayHints` - Toggle inlay hints
- `:LspToggleFormatting` - Toggle format on save; state is saved/restored by AutoSession
- `:MarkdownPreviewToggle` - Toggle synchronized live preview in default browser




When format on save is disabled, Lualine displays `format:off`. Manual `,=` and
`<leader>cf` formatting remain available.
