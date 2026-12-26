# slim-vim

A lean Neovim config built around a small set of stable plugins and system-installed tools.

## Layout

- `lua/core/options.lua` — editor options
- `lua/core/keymaps.lua` — global keymaps
- `lua/core/autocmds.lua` — autosave and yank highlight
- `lua/plugins/init.lua` — lazy.nvim plugin list
- `lua/plugins/*.lua` — plugin setup
- `sitiom/nvim-numbertoggle` — automatic relative/absolute line numbers
- `lua/custom/terminal.lua` — terminal toggle

## Package strategy

- **Plugins:** `lazy.nvim`
- **LSP/runtime tools:** system package manager

No Mason-style tool manager; install servers and CLIs where the OS expects them.

## What it does

- Telescope for file, buffer, grep, and keymap search
- Treesitter for syntax highlighting
- Native LSP via `nvim-lspconfig`
- Gitsigns for git hunks and inline diffing
- Mini for buffer tabline, statusline, and textobjects
- Simple terminal toggle
- Autosave on edits and insert leave

## Notes

- LSP servers are expected to be available on `PATH`
- Keymap may timeout if typing to slow, set `vim.opt.timeoutlen = 1500`
- Adding plugins: [ADDING_PLUGINS.md](ADDING_PLUGINS.md)
- Past incidents: [LESSONS_LEARNED.md](LESSONS_LEARNED.md)
- Keymaps and commands: [Neovim reference](../../docs/nvim.md)

## Health checks

If the config behaves strangely, use:

```bash
nvim --headless -c "checkhealth" -c "qa"
```

## LSP troubleshooting

This config bypasses Mason entirely  
LSP servers are installed via the system package manager or cabal

### Install LSP servers

| Server | Artix    | OpenBSD | FreeBSD |
|--------|----------|---------|---------|
| clangd | `clang`  | `llvm`  | `llvm`  |
| lua_ls | `lua-language-server` | `lua-language-server` |`lua-language-server` |
| hls    | `extra/haskell-language-server` | `cabal install haskell-language-server` | `hs-haskell-language-server` |
| bashls | `extra/bash-language-server` |  |  |

OpenBSD use ShellCheck and shfmt; no Bash language server is configured.

### Check status

```vim
:LspLog
:checkhealth vim.lsp
```

### Common issues

**"No LSP implementation found"**
- Server not installed
- Server not in `PATH`
- Not a project: HLS needs `*.cabal`, clangd needs `compile_commands.json`

**Generate `compile_commands.json`**

```bash
bear -- make
```

**"No information available" on hover**
- LSP still indexing
- Standalone file without project structure

### Restart LSP

```vim
:LspRestart
:LspStop
:LspStart
```
