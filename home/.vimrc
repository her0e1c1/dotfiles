noremap <C-j> <esc>
noremap! <C-j> <esc>
" vim-tiny on Debian lacks syntax and stops with E319.
if has("syntax")
  syntax on
endif
set tabstop=4
set expandtab
set smartindent
set background=dark
set showmatch
set ruler
set showcmd
set mouse=
set ttymouse=
set wildmenu
set foldmethod=marker
noremap <CR> o<ESC>

" you can change file encoding
" :e ++enc=iso-2022-jp :set fenc=utf-8
" ucs-bom comes first so BOM UTF-16 and UTF-32 files open and keep their BOM on save
:set fileencodings=ucs-bom,utf-8,iso-2022-jp,cp932,sjis,euc-jp
:set fileformats=unix,dos,mac

set list
set listchars=tab:^\ ,trail:-,extends:>,precedes:<,nbsp:%

set noswapfile
