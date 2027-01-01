" FUNCTIONS {{{
" }}}

" SETTINGS {{{
  " set up vim-plug if not installed
  if empty(glob('~/.vim/autoload/plug.vim'))
    silent !mkdir -p ~/.vim/autoload
    silent !curl -fLo ~/.vim/autoload/plug.vim
      \ https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim
    autocmd VimEnter * PlugInstall
  endif

  call plug#begin('~/.vim/plugged')
  " PLUGINS {{{
    " Style
    Plug 'junegunn/seoul256.vim'
    Plug 'itchyny/lightline.vim'

    " git related
    Plug 'tpope/vim-fugitive'
    Plug 'airblade/vim-gitgutter'
    Plug 'junegunn/gv.vim'
    Plug 'sodapopcan/vim-twiggy'

    " Language specific
    Plug 'pangloss/vim-javascript', { 'for': 'javascript' }
    Plug 'cakebaker/scss-syntax.vim', { 'for': 'scss' }
    Plug 'tristen/vim-sparkup', { 'for': ['html', 'eruby'] }
    Plug 'keith/swift.vim', { 'for': 'swift' }
    Plug 'ElmCast/elm-vim', { 'for': 'elm' }
    Plug 'slim-template/vim-slim', { 'for': 'slim' }
    Plug 'elixir-lang/vim-elixir', { 'for': 'elixir' }
    Plug 'vim-erlang/vim-erlang-runtime', { 'for': 'erlang' }
    Plug 'reasonml-editor/vim-reason-plus', { 'for': 'reason' }
    " native reason
    Plug 'jordwalke/vim-reasonml', { 'for': ['reason', 'dune'] }
    Plug 'fatih/vim-go', { 'for': 'go' }
    Plug 'StanAngeloff/php.vim', { 'for': 'php' }
    Plug 'iamcco/markdown-preview.nvim', { 'for': 'markdown', 'do': 'cd app & yarn install'  }
    Plug 'jparise/vim-graphql'
    Plug 'udalov/kotlin-vim'

    " formatting
    Plug 'editorconfig/editorconfig-vim'
    Plug 'tommcdo/vim-lion'

    " Searching
    Plug 'mileszs/ack.vim'
    Plug 'junegunn/fzf', { 'dir': '~/.fzf', 'do': './install --all' }
    Plug 'junegunn/fzf.vim'

    " Helpful tools
    Plug 'ferranpm/vim-isolate'
    Plug 'tpope/vim-surround'
    Plug 'tpope/vim-commentary'
    Plug 'mbbill/undotree', { 'commit': '36ff7abb6b60980338344982ad4cdf03f7961ecd', 'on': 'UndotreeToggle' }
    Plug 'benmills/vimux'
    Plug 'tpope/vim-repeat'
  " }}}
  call plug#end()
" }}}

" MAPPINGS {{{
  " Reinstall/update bundles using vim-plug
  nnoremap <leader>bv :PlugUpgrade<cr>:PlugInstall<cr>:PlugUpdate<cr>:PlugClean<cr>:q<cr>
" }}}
