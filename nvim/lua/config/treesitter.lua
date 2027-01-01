-- [[ Configure Treesitter ]]
-- See `:help nvim-treesitter`
require('nvim-treesitter.configs').setup {
  -- Add languages to be installed here that you want installed for treesitter
  ensure_installed = { 'c', 'cpp', 'c_sharp', 'go', 'hack', 'lua', 'ocaml', 'python', 'rust', 'typescript', 'zig' },

  highlight = { enable = true },
}
