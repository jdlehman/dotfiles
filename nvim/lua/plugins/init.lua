
return {
  -- ui
  {
    'folke/tokyonight.nvim',
    lazy = false,
    priority = 1000,
    config = function()
      vim.cmd [[colorscheme tokyonight-storm]]
    end
  },
  {
    'nvim-lualine/lualine.nvim',
    dependencies  = { 'nvim-tree/nvim-web-devicons' },
    config = function()
      require('lualine').setup {
	options = {
	  theme = 'tokyonight'
	}
      }
    end
  },
  {
    'akinsho/bufferline.nvim',
    version = "*",
    dependencies = 'nvim-tree/nvim-web-devicons',
    config = function()
      vim.opt.termguicolors = true
      require("bufferline").setup{}
    end
  },

  -- editing
  'tpope/vim-surround',
  {
    'terrortylor/nvim-comment',
    keys = {
      { "gcc" },
    },
    main = 'nvim_comment',
    config = true,
  },
  'tpope/vim-repeat',
  {
    'mbbill/undotree',
    keys = { "<leader>u", "<leader>uf" },
    config = function()
      require('config.undotree')
    end
  },

  -- search
  -- Fuzzy Finder (files, buffers, and text)
  {
    'nvim-telescope/telescope.nvim',
    branch = '0.1.x',
    lazy = false,
    dependencies = {
      'nvim-lua/plenary.nvim',
      {
        'nvim-telescope/telescope-fzf-native.nvim',
        build = 'make',
        cond = vim.fn.executable 'make' == 1,
      },
    },
    config = function()
      require('config.telescope')
    end,
  },

  -- formatting
  'editorconfig/editorconfig-vim',
  'tpope/vim-sleuth', -- auto detect tab spacing
  -- Add indentation guides even on blank lines
  { "lukas-reineke/indent-blankline.nvim", main = "ibl", opts = {} },

  -- syntax highlighting
  {
    'nvim-treesitter/nvim-treesitter',
    lazy = false,
    build = function()
      pcall(require('nvim-treesitter.install').update { with_sync = true })
    end,
    config = function(plugin)
      local runtime_path = vim.opt.runtimepath:get()
      local plugin_index = vim.fn.index(runtime_path, plugin.dir)
      local runtime_index = vim.fn.index(runtime_path, vim.env.VIMRUNTIME)

      -- Prefer Neovim's bundled queries over the plugin's older copies.
      if plugin_index >= 0 and runtime_index >= 0 and plugin_index < runtime_index then
        table.remove(runtime_path, plugin_index + 1)
        table.insert(runtime_path, runtime_index + 1, plugin.dir)
        vim.opt.runtimepath = runtime_path
      end

      require('config.treesitter')
    end,
  },

  -- source control
  'tpope/vim-fugitive',
  'tpope/vim-rhubarb',
  {
    'lewis6991/gitsigns.nvim',
    event = "BufReadPre",
    config = true,
  },
  {
    "sindrets/diffview.nvim",
    cmd = { "DiffviewOpen", "DiffviewClose", "DiffviewToggleFiles", "DiffviewFocusFiles" },
  },

  -- Language specific
  { 'pangloss/vim-javascript', ft = 'javascript' },
  { 'keith/swift.vim', ft = 'swift' },
  { 'StanAngeloff/php.vim', ft = 'php' },
  'jparise/vim-graphql',
  { 'udalov/kotlin-vim', ft = 'kotlin' }
}

