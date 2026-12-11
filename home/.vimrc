imap <c-j> <Esc>
noremap <C-j> <esc>
noremap! <C-j> <esc>
syntax on
" set number
set tabstop=4
set expandtab
set list
set smartindent
set background=dark
set showmatch
set ruler
set showcmd
set mouse=
set ttymouse=
set wildmenu
set foldmethod=marker
" Keep the default Enter action in quickfix, location lists and other special buffers.
nnoremap <expr> <CR> &buftype ==# '' && &modifiable ? "o\<Esc>" : "\<CR>"

" you can change file encoding
" :e ++enc=iso-2022-jp :set fenc=utf-8
:set fileencodings=utf-8,iso-2022-jp,cp932,sjis,euc-jp
:set fileformats=unix,dos,mac

set list
set listchars=tab:^\ ,trail:-,extends:>,precedes:<,nbsp:%

set noswapfile
