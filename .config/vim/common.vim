" settings shared by Vim and Neovim, sourced by vimrc and by init.lua

set hidden			" allow buffer switching with unsaved changes

" defaults of Neovim, set for Vim as well
set incsearch			" show the match while typing a search
set hlsearch			" highlight all matches of the last search
set smarttab			" indent with 'shiftwidth' at line start
set nrformats-=octal		" treat 007 as decimal for Ctrl-A and Ctrl-X
set display=lastline		" show as much of a long last line as fits
set belloff=all			" never ring the bell
set autoread			" reload files changed outside the editor
set formatoptions+=j		" remove comment leaders when joining lines
set wildoptions=pum,tagfile	" complete command lines in a popup menu

set number			" show current line number
set relativenumber		" show relative line numbers

syntax on			" enable syntax highlighting

set updatetime=100		" set updatetime to 100 milliseconds (0.1 s)

set autoindent			" keep the indentation of the previous line

" set default indentation to 8 characters tabs
set tabstop=8
set shiftwidth=8

filetype plugin indent on	" enable filetype detection and plugins

" define indentation settings for specific file types
augroup custom_indent
  au!

  " C: set indent to 8 spaces
  au FileType c setlocal tabstop=8 shiftwidth=8

  " Java, Python, R, Markdown and R Markdown: set indent to 4 spaces, convert tabs to spaces
  au FileType java,python,r,markdown,rmd setlocal tabstop=4 shiftwidth=4 expandtab

  " Lisp, HTML, CSS, JavaScript and Lua: set indent to 2 spaces, convert tabs to spaces
  au FileType lisp,html,css,javascript,lua setlocal tabstop=2 shiftwidth=2 expandtab
augroup END

" autowrap line at 80 columns
set textwidth=80
set formatoptions+=t

set colorcolumn=80		" mark 80th column

set laststatus=2		" display status bar
set statusline=%<%f\ \|\ %{&fenc!=''?&fenc:&enc}\[\%{&ff}\]\ %h%m%r%=%-8.(%l,%c%V%)\ %P

" highlight cursor line
set cursorline
hi CursorLineNr cterm=NONE ctermfg=white gui=NONE guifg=white
hi clear CursorLine
hi CursorLine ctermbg=236 guibg=#303030

" enable thin cursor in insert mode
let &t_SI = "\<Esc>[6 q"		" steady bar in insert mode
let &t_SR = "\<Esc>[4 q"		" steady underline in replace mode
let &t_EI = "\<Esc>[2 q"		" steady block otherwise
set ttimeout
set ttimeoutlen=1

" mark trailing spaces
highlight ExtraWhitespace ctermbg=red guibg=red
match ExtraWhitespace /\s\+$/
augroup extra_whitespace
  au!
  au BufWinEnter * match ExtraWhitespace /\s\+$/
  au InsertEnter * match ExtraWhitespace /\s\+\%#\@<!$/
  au InsertLeave * match ExtraWhitespace /\s\+$/
  au BufWinLeave * call clearmatches()
augroup END

" add an optional package where the runtime has it, since an older or a
" minimal runtime lacks some, such as the vim of openSUSE without vim-data
function! s:packadd(name) abort
  if !empty(globpath(&packpath, 'pack/*/opt/' .. a:name))
    execute 'packadd!' a:name
  endif
endfunction

" packages that Neovim has built in
if !has('nvim')
  call s:packadd('editorconfig')	" apply .editorconfig files
  call s:packadd('comment')	" toggle comments with gc and gcc
  call s:packadd('matchit')	" jump between keywords and tags with %
endif

" enhancement for netrw, a package in Vim 9.2 and Neovim 0.11 and a plugin
" before, with the files of .gitignore hidden where netrw has that helper
call s:packadd('netrw')
let g:netrw_banner=0		" disable banner
let g:netrw_liststyle=3		" enable tree view
let g:netrw_list_hide='\(^\|\s\s\)\zs\.\S\+'	" hide dotfiles
if !empty(globpath(&runtimepath, 'autoload/netrw_gitignore.vim'))
  let g:netrw_list_hide=netrw_gitignore#Hide() .. ',' .. g:netrw_list_hide
endif

" enhancement for termdebug
call s:packadd('termdebug')	" enable termdebug
let g:termdebug_wide=1		" split vertically

" disable arrow keys insert mode
inoremap <Down> <Nop>
inoremap <Left> <Nop>
inoremap <Right> <Nop>
inoremap <Up> <Nop>

" disable arrow keys in normal mode
nnoremap <Down> <Nop>
nnoremap <Left> <Nop>
nnoremap <Right> <Nop>
nnoremap <Up> <Nop>

" disable arrow keys in visual mode
vnoremap <Down> <Nop>
vnoremap <Left> <Nop>
vnoremap <Right> <Nop>
vnoremap <Up> <Nop>

" map global leader key to space
nnoremap <SPACE> <Nop>
let mapleader=" "

" terminal emulator
if has('nvim')
  nnoremap <Leader>sh :terminal<CR>
  nnoremap <Leader>shs :split<CR>:wincmd j<CR>:term<CR>
  nnoremap <Leader>sht :tabnew<CR>:term<CR>
else
  nnoremap <Leader>sh :terminal ++curwin<CR>
  nnoremap <Leader>shs :below terminal<CR>
  nnoremap <Leader>sht :tab terminal<CR>
endif

" GNU Debugger
nnoremap <Leader>gdb :Termdebug<CR>shell ls<CR>
nnoremap <Leader>asm :Termdebug<CR>shell ls<CR><C-w>l:Asm<CR><C-w>h

" format buffer using preset indentation
nnoremap <Leader>bf magg=G`a

" wrap using preset textwidth
nnoremap <Leader>wrap maggvGgq`a

" reset highlight
nnoremap <Leader>nh :nohlsearch<CR>

" file explore
nnoremap <Leader>fe :Explore<CR>
nnoremap <Leader>vfe :Vexplore<CR>

" buffer switching
nnoremap <Leader>bs :Buffers<CR>
nnoremap <Leader>bk :buffers<CR>:bd<Space>
nnoremap <Leader>bn :bnext<CR>
nnoremap <Leader>bp :bprevious<CR>
