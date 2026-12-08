" Vim color file
" white
" Created by  with ThemeCreator (https://github.com/mswift42/themecreator)

hi clear

if exists("syntax on")
syntax reset
endif

set background=light

set t_Co=256
let g:colors_name="white"

let s:white="#ffffff"
" let s:darkgrey="#63788b"
" let s:darkgrey="#424949"
let s:darkgrey="#306185"
let s:lightgrey="#c3c3c3"
let s:red="#e74c3c"


exe 'hi Normal guifg='s:darkgrey' guibg='s:white
exe 'hi Visual guifg='s:white' guibg='s:darkgrey
exe 'hi Cursor guifg='s:white' guibg='s:darkgrey
exe 'hi CursorLine  guibg='s:white' gui=underline'
exe 'hi CursorColumn  guibg='s:white
exe 'hi ColorColumn  guibg='s:white
exe 'hi FoldColumn guifg='s:darkgrey' guibg='s:white
exe 'hi SignColumn guifg='s:darkgrey' guibg='s:white
" exe 'hi LineNr guifg='s:darkgrey' guibg='s:fg2
exe 'hi CursorLineNr guifg='s:darkgrey' guibg='s:white' gui=underline,bold'
exe 'hi VertSplit guifg='s:darkgrey' guibg='s:white
exe 'hi MatchParen guifg='s:white'  gui=underline'
exe 'hi StatusLine guifg='s:white' guibg='s:red' gui=bold'
exe 'hi Pmenu guifg='s:darkgrey' guibg='s:white
exe 'hi PmenuSel  guibg='s:white
exe 'hi IncSearch guifg='s:white' guibg='s:darkgrey
exe 'hi Search   gui=underline'
exe 'hi Directory guifg='s:darkgrey
exe 'hi Folded guifg='s:darkgrey' guibg='s:white
exe 'hi WildMenu guifg='s:darkgrey' guibg='s:white

exe 'hi Boolean guifg='s:darkgrey
exe 'hi Character guifg='s:darkgrey
exe 'hi Comment guifg='s:darkgrey' gui=italic'
exe 'hi Conditional guifg='s:darkgrey' gui=bold'
exe 'hi Constant guifg='s:darkgrey
exe 'hi Todo guibg='s:white
exe 'hi Define guifg='s:darkgrey
exe 'hi DiffAdd guifg=#000000 guibg=#bef6dc gui=bold'
exe 'hi DiffDelete guifg='s:white
exe 'hi DiffChange  guibg=#5b76ef guifg=#ffffff'
exe 'hi DiffText guifg=#ffffff guibg=#ff0000 gui=bold'
exe 'hi TabChar guifg='s:red' guibg='s:white' gui=bold'
exe 'hi ErrorMsg guifg='s:red' guibg='s:white' gui=bold'
exe 'hi WarningMsg guifg='s:white' guibg='s:red' gui=bold'
exe 'hi Float guifg='s:darkgrey
exe 'hi Function guifg='s:darkgrey
exe 'hi Identifier guifg='s:darkgrey
exe 'hi Keyword guifg='s:darkgrey'  gui=bold'
exe 'hi Label guifg='s:darkgrey' gui=bold'
exe 'hi NonText guifg='s:white' guibg='s:white
exe 'hi Number guifg='s:darkgrey
exe 'hi Operator guifg='s:darkgrey
exe 'hi PreProc guifg='s:darkgrey
exe 'hi Special guifg='s:darkgrey
exe 'hi SpecialKey guifg='s:white' guibg='s:red
exe 'hi Statement guifg='s:darkgrey
exe 'hi StorageClass guifg='s:darkgrey'  gui=italic'
exe 'hi String guifg='s:darkgrey
exe 'hi Tag guifg='s:darkgrey
exe 'hi Title guifg='s:darkgrey'  gui=bold'
exe 'hi Todo guifg='s:white' guibg='s:darkgrey'  gui=bold'
exe 'hi Type guifg='s:darkgrey
exe 'hi Underlined   gui=underline'

exe 'hi TabChar guifg='s:darkgrey' guibg='s:red
exe 'hi TrailingSpaceChar guifg='s:darkgrey' guibg='s:red

" C/C++ Highlight
exe 'hi cStorageClass guifg='s:darkgrey
exe 'hi cInclude guifg='s:darkgrey' gui=NONE'
exe 'hi cIncluded guifg='s:darkgrey' gui=NONE'
exe 'hi cType guifg='s:darkgrey 'gui=bold'
" exe 'hi cppType guifg='s:darkgrey
exe 'hi cCppOutWrapper guifg='s:darkgrey' gui=NONE'
exe 'hi cStorageClass guifg='s:darkgrey' gui=bold'
exe 'hi cppStorageClass guifg='s:darkgrey' gui=bold'

exe 'hi link cppType cType'
exe 'hi link cppStructure cType'

" Python Highlighting
exe 'hi pythonBuiltinFunc guifg='s:darkgrey

" Javascript Highlighting
exe 'hi jsBuiltins guifg='s:darkgrey
exe 'hi jsFunction guifg='s:darkgrey' gui=bold'
exe 'hi jsGlobalObjects guifg='s:darkgrey
exe 'hi jsAssignmentExps guifg='s:darkgrey

" Html Highlighting
exe 'hi htmlLink guifg='s:darkgrey' gui=underline'
exe 'hi htmlStatement guifg='s:darkgrey
exe 'hi htmlSpecialTagName guifg='s:darkgrey

" Markdown Highlighting
exe 'hi mkdCode guifg='s:darkgrey

exe 'hi TagBarSignature guifg='s:darkgrey' guibg='s:white


exe 'hi PmenuSel guifg='s:white' guibg='s:darkgrey

exe 'hi @variable guifg='s:darkgrey' guibg='s:white ' gui=NONE'
" exe 'hi link @variable Normal'
