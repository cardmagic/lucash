" Vim syntax file
" Language: lucash, a regular old bash shell with modern progressive typing
"
" Plain bash is valid lucash, so this file loads the bash syntax first and
" adds the lucash forms on top of it.

if exists('b:current_syntax')
  finish
endif

let b:is_bash = 1
runtime! syntax/sh.vim
unlet! b:current_syntax

" Directives in comments: `# typed: strict` and `# lsc-expect-error:`.
syn match lucashDirective contained "\v<typed: %(off|basic|strict|strong)>"
syn match lucashDirective contained "\v<lsc-expect-error"
syn cluster shCommentGroup add=lucashDirective

" Expressions after `=` in `var` and `const`, and in loops and defaults.
syn region lucashString contained start=+"+ skip=+\\.+ end=+"+ contains=lucashInterpolation
syn region lucashString contained start=+'+ end=+'+
syn match lucashInterpolation contained "\v\$%(\h\w*|\{\h\w*\})"
syn match lucashNumber contained "\v<\d+%(\.\d+)?>"
syn keyword lucashConstant contained true false null
syn match lucashArrow contained "=>"
syn match lucashMethod contained "\v\.\zs%(\h\w*\ze\s*\(|each>)"
syn cluster lucashExpression contains=lucashString,lucashNumber,lucashConstant,lucashArrow,lucashMethod

" Types: `string`, `block`, `T[]`, `Record<K, V>`, unions, and alias names.
syn keyword lucashBuiltinType contained string number boolean null any unknown block Record
syn match lucashTypeName contained "\v<\u\w*>"
syn cluster lucashType contains=lucashBuiltinType,lucashTypeName,lucashString,lucashNumber

" `const name: type = expression` and `var name: type = expression`.
syn keyword lucashDeclarationKeyword contained const var
syn match lucashDeclaredName contained "\v%(<%(const|var)\s+)@<=\h\w*"
syn match lucashTypeAnnotation contained "\v:\s*\zs[^=]+" contains=@lucashType
syn match lucashValue contained "\v\=\s*\zs.*$" contains=@lucashExpression
syn cluster lucashDeclarationParts contains=lucashDeclarationKeyword,lucashDeclaredName,lucashTypeAnnotation,lucashValue
syn match lucashDeclaration "\v^\s*\zs%(const|var)\s+\h\w*%(\s*:[^=]*)?\s*\=.*$" contains=@lucashDeclarationParts
syn match lucashExportedDeclaration contained "\v%(const|var)\s+\h\w*%(\s*:[^=]*)?%(\s*\=.*)?$" contains=@lucashDeclarationParts

" `type Name = type`. A `type` without `=` stays the bash builtin.
syn keyword lucashTypeKeyword type skipwhite nextgroup=lucashTypeAlias
syn match lucashTypeAlias contained "\v\h\w*\s*\=.*$" contains=@lucashType

" Typed signatures: `function name(param: type = default, ...rest: string[]): type {`.
" A signature needs a typed parameter or a return type. Else it is bash.
syn keyword lucashFunctionKeyword function skipwhite nextgroup=lucashSignature,shFunctionTwo
syn match lucashSignature contained "\v\h[[:alnum:]_-]*\(%([^)]*:[^)]*\)%(\s*:\s*[^{]*)?|\s*\)\s*:\s*[^{]+)\ze\s*%(\{|$)" contains=lucashFunctionName,lucashParameters,lucashReturnType
syn match lucashFunctionName contained "\v\h[[:alnum:]_-]*\ze\("
syn region lucashParameters contained matchgroup=lucashParenthesis start="(" end=")" contains=lucashRestOperator,lucashParameterName,lucashParameterType,lucashDefault
syn match lucashRestOperator contained "\.\.\."
syn match lucashParameterName contained "\v\h\w*\ze\s*:"
syn match lucashParameterType contained "\v:\s*\zs[^,=)]+" contains=@lucashType
syn match lucashDefault contained "\v\=\s*\zs[^,)]+" contains=lucashString,lucashNumber
syn match lucashReturnType contained "\v:\s*\zs[^{]+" contains=@lucashType

" `export` before a declaration, a signature, or a type alias.
syn keyword lucashExportKeyword export skipwhite nextgroup=lucashExportedDeclaration,lucashFunctionKeyword,lucashTypeKeyword

" `import { a, b as c } from "path"`, `import * as name from "path"`, and
" `import "./path.lsh"`. A bare `import shot.png` stays a command.
syn match lucashImportKeyword contained "\v<%(import|from|as)>|\*"
syn match lucashImport "\v^\s*\zsimport\s+%(\{[^}]*\}|\*\s+as\s+\h\w*)\s+from\s+%(\"[^"]*\"|'[^']*')" contains=lucashImportKeyword,lucashString
syn match lucashImport "\v^\s*\zsimport\s+\"\.\.?/[^"]*\.lsh\"" contains=lucashImportKeyword,lucashString

" Loops: `for (const name of expression) {`, `name.each { |x|`, and `name.each do |x|`.
syn keyword lucashLoopKeyword contained for of
syn match lucashForOf "\v^\s*\zsfor\s*\(\s*const\s+\h\w*\s+of\s+[^)]*\)\ze\s*\{" contains=lucashLoopKeyword,lucashDeclarationKeyword,lucashDeclaredName,@lucashExpression
syn match lucashEach "\v^\s*\zs\h\w*\.each\ze\s*%(\{|<do>)" contains=lucashMethod skipwhite nextgroup=lucashEachBlock
" The `}` of a block ends it after a space, also without the `;` that bash needs.
syn region lucashEachBlock contained matchgroup=Delimiter start="{" end="\v%(^|\s)\zs\}\ze\s*%(;|$)" keepend contains=lucashBlockParameters,@shFunctionList
syn match lucashBlockParameters contained "\v%(%(\{|<do>)\s*)@<=\|\s*\h\w*%(\s*,\s*\h\w*)*\s*\|" containedin=shDo

" `${name@J}` expands a value as JSON.
syn match lucashJsonExpansion "\v\$\{\h\w*\@J\}" containedin=shDoubleQuote,shExDoubleQuote

" The lucash statements can also start inside bash bodies.
for s:cluster in ['shCaseList', 'shFunctionList', 'shSubShList']
  execute 'syn cluster ' . s:cluster . ' add=lucashDeclaration,lucashForOf,lucashEach,lucashFunctionKeyword,lucashJsonExpansion'
endfor
unlet s:cluster

" The bash sync patterns also find `do` and `in` in comments and strings, so
" a jump can start in the wrong region. Scripts and rc files are small.
syn sync clear
syn sync fromstart

hi def link lucashDirective PreProc
hi def link lucashString String
hi def link lucashInterpolation PreProc
hi def link lucashNumber Number
hi def link lucashConstant Constant
hi def link lucashArrow Operator
hi def link lucashMethod Function
hi def link lucashBuiltinType Type
hi def link lucashTypeName Type
hi def link lucashDeclarationKeyword StorageClass
hi def link lucashDeclaredName Identifier
hi def link lucashTypeKeyword Statement
hi def link lucashFunctionKeyword shFunctionKey
hi def link lucashFunctionName Function
hi def link lucashParenthesis Delimiter
hi def link lucashRestOperator Operator
hi def link lucashParameterName Identifier
hi def link lucashExportKeyword Statement
hi def link lucashImportKeyword Include
hi def link lucashLoopKeyword Repeat
hi def link lucashBlockParameters Identifier
hi def link lucashJsonExpansion PreProc

let b:current_syntax = 'lucash'
