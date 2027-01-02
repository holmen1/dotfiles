local ts = require('nvim-treesitter')

ts.install({ 'c', 'lua', 'haskell', 'markdown' })

local no_indent = { c = true, cpp = true }

vim.api.nvim_create_autocmd('FileType', {
  group = vim.api.nvim_create_augroup('CustomTreesitter', { clear = true }),
  callback = function(args)
    local ok = pcall(vim.treesitter.start, args.buf)
    if ok and not no_indent[args.match] then
      vim.bo[args.buf].indentexpr = "v:lua.require'nvim-treesitter'.indentexpr()"
    end
  end,
})

-- vim: ts=2 sts=2 sw=2 et
