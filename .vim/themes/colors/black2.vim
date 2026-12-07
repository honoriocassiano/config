" Vim color file
" white
" Created by  with ThemeCreator (https://github.com/mswift42/themecreator)

hi clear

if exists("syntax on")
syntax reset
endif

set background=dark

set t_Co=256
let g:colors_name="black2"

let s:black="#000000"
let s:blue="#23dbe2"
let s:white="#ffffff"
let s:gray="#c3c3c3"

exe 'hi Normal guifg='s:blue' guibg='s:black
exe 'hi Visual guifg='s:gray' guibg='s:black
exe 'hi Cursor guifg='s:black' guibg='s:blue
exe 'hi CursorLine  guibg='s:black' gui=underline'
exe 'hi CursorColumn  guibg='s:black
exe 'hi ColorColumn  guibg='s:black
exe 'hi FoldColumn guifg='s:blue' guibg='s:black
exe 'hi SignColumn guifg='s:blue' guibg='s:black
" exe 'hi LineNr guifg='s:blue' guibg='s:fg2
exe 'hi CursorLineNr guifg='s:blue' guibg='s:black' gui=underline,bold'
exe 'hi VertSplit guifg='s:blue' guibg='s:black
exe 'hi MatchParen guifg='s:blue'  gui=underline'
exe 'hi StatusLine guifg='s:black' guibg='s:blue' gui=bold'
" exe 'hi StatusLine guifg='s:black' guibg='s:blue' gui=bold'
exe 'hi Pmenu guifg='s:blue' guibg='s:black
exe 'hi PmenuSel  guibg='s:black
exe 'hi IncSearch guifg='s:black' guibg='s:blue
exe 'hi Search   gui=underline'
exe 'hi Directory guifg='s:blue
exe 'hi Folded guifg='s:blue' guibg='s:black
exe 'hi WildMenu guifg='s:blue' guibg='s:black

exe 'hi Boolean guifg='s:blue
exe 'hi Character guifg='s:blue
exe 'hi Comment guifg='s:blue' gui=italic'
exe 'hi Conditional guifg='s:blue' gui=bold'
exe 'hi Constant guifg='s:blue
exe 'hi Todo guibg='s:black
exe 'hi Define guifg='s:blue
exe 'hi DiffAdd guifg=#000000 guibg=#bef6dc gui=bold'
exe 'hi DiffDelete guifg='s:black
exe 'hi DiffChange  guibg=#5b76ef guifg=#ffffff'
exe 'hi DiffText guifg=#ffffff guibg=#ff0000 gui=bold'
exe 'hi TabChar guifg='s:blue' guibg='s:black' gui=bold'
exe 'hi ErrorMsg guifg='s:blue' guibg='s:black' gui=bold'
exe 'hi WarningMsg guifg='s:black' guibg='s:blue
exe 'hi Float guifg='s:blue
exe 'hi Function guifg='s:blue
exe 'hi Identifier guifg='s:blue
exe 'hi Keyword guifg='s:blue'  gui=bold'
exe 'hi Label guifg='s:blue' gui=bold'
exe 'hi NonText guifg='s:black' guibg='s:black
exe 'hi Number guifg='s:blue
exe 'hi Operator guifg='s:blue
exe 'hi PreProc guifg='s:blue
exe 'hi Special guifg='s:blue
exe 'hi SpecialKey guifg='s:black' guibg='s:blue
exe 'hi Statement guifg='s:blue
exe 'hi StorageClass guifg='s:blue'  gui=italic'
exe 'hi String guifg='s:blue
exe 'hi Tag guifg='s:blue
exe 'hi Title guifg='s:blue'  gui=bold'
exe 'hi Todo guifg='s:black' guibg='s:blue'  gui=bold'
exe 'hi Type guifg='s:blue
exe 'hi Underlined   gui=underline'

exe 'hi TabChar guifg='s:blue' guibg='s:blue
exe 'hi TrailingSpaceChar guifg='s:blue' guibg='s:blue

" C/C++ Highlight
exe 'hi cStorageClass guifg='s:blue
exe 'hi cInclude guifg='s:blue' gui=NONE'
exe 'hi cIncluded guifg='s:blue' gui=NONE'
exe 'hi cType guifg='s:blue 'gui=bold'
" exe 'hi cppType guifg='s:blue
exe 'hi cCppOutWrapper guifg='s:blue' gui=NONE'
exe 'hi cStorageClass guifg='s:blue' gui=bold'
exe 'hi cppStorageClass guifg='s:blue' gui=bold'

exe 'hi link cppType cType'
exe 'hi link cppStructure cType'

" Python Highlighting
exe 'hi pythonBuiltinFunc guifg='s:blue

" Javascript Highlighting
exe 'hi jsBuiltins guifg='s:blue
exe 'hi jsFunction guifg='s:blue' gui=bold'
exe 'hi jsGlobalObjects guifg='s:blue
exe 'hi jsAssignmentExps guifg='s:blue

" Html Highlighting
exe 'hi htmlLink guifg='s:blue' gui=underline'
exe 'hi htmlStatement guifg='s:blue
exe 'hi htmlSpecialTagName guifg='s:blue

" Markdown Highlighting
exe 'hi mkdCode guifg='s:blue

exe 'hi TagBarSignature guifg='s:blue' guibg='s:black


exe 'hi PmenuSel guifg='s:black' guibg='s:blue

exe 'hi @variable guifg='s:blue' guibg='s:black ' gui=NONE'
" exe 'hi link @variable Normal'
