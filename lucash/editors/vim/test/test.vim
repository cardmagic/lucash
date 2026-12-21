" Tests the lucash filetype detection and syntax. run.sh starts vim with it.

let s:failures = []
let s:folder = tempname()
call mkdir(s:folder, 'p')

function! s:Expect(condition, message) abort
  if !a:condition
    call add(s:failures, a:message)
  endif
endfunction

function! s:FileTypeOf(name, lines) abort
  let path = s:folder . '/' . a:name
  call writefile(a:lines, path)
  execute 'silent edit ' . fnameescape(path)
  let filetype = &filetype
  silent bwipeout!
  return filetype
endfunction

function! s:ExpectFileType(name, lines, expected) abort
  let actual = s:FileTypeOf(a:name, a:lines)
  call s:Expect(actual ==# a:expected,
        \ printf('%s: filetype is "%s", not "%s"', a:name, actual, a:expected))
endfunction

call s:ExpectFileType('deploy.lsh', ['echo hello'], 'lucash')
call s:ExpectFileType('hosts.d.lsh', ['export const port: number'], 'lucash')
call s:ExpectFileType('.lucashrc', ['# Environment', 'export EDITOR=vim'], 'lucash')
call s:ExpectFileType('deploy', ['#!/usr/bin/env lucash', 'echo hello'], 'lucash')
call s:ExpectFileType('notes', ['# typed: strict', 'echo hello'], 'lucash')
call s:ExpectFileType('build.sh', ['#!/bin/bash', '# typed: strong', 'echo hello'], 'lucash')
call s:ExpectFileType('plain.sh', ['#!/bin/bash', 'echo hello'], 'sh')
call s:ExpectFileType('model.rb', ['# typed: strict', 'class Model; end'], 'ruby')
call s:ExpectFileType('settings', ['# typed: maybe', 'key = value'], 'conf')

execute 'silent edit ' . fnameescape(expand('<sfile>:p:h') . '/sample.lsh')

function! s:Names(lnum, col) abort
  return map(synstack(a:lnum, a:col), 'synIDattr(v:val, "name")')
endfunction

function! s:NamesAt(lnum, text) abort
  let col = stridx(getline(a:lnum), a:text) + 1
  call s:Expect(col > 0, printf('line %d has no "%s"', a:lnum, a:text))
  return s:Names(a:lnum, col)
endfunction

function! s:ExpectGroup(lnum, text, group) abort
  let names = s:NamesAt(a:lnum, a:text)
  call s:Expect(index(names, a:group) >= 0,
        \ printf('line %d "%s": %s is not in [%s]', a:lnum, a:text, a:group, join(names, ', ')))
endfunction

function! s:ExpectNoLucash(lnum, text) abort
  let names = filter(s:NamesAt(a:lnum, a:text), 'v:val =~# "^lucash"')
  call s:Expect(empty(names),
        \ printf('line %d "%s": bash text has [%s]', a:lnum, a:text, join(names, ', ')))
endfunction

" A region that starts at the text is the last name. Each earlier name, and a
" body region in the first place, began on an earlier line.
function! s:ExpectTopLevel(lnum, text) abort
  let names = s:NamesAt(a:lnum, a:text)
  let leaked = filter(names[:-2], 'v:val =~# "^sh\\(For\\|Expr\\|Do\\|FunctionOne\\|FunctionTwo\\)$"')
  if !empty(names) && names[0] =~# '^sh\(Expr\|Do\|FunctionOne\|FunctionTwo\)$'
    call add(leaked, names[0])
  endif
  call s:Expect(empty(leaked),
        \ printf('line %d "%s": a region leaks into it: [%s]', a:lnum, a:text, join(leaked, ', ')))
endfunction

call s:Expect(&filetype ==# 'lucash', 'sample.lsh: filetype is "' . &filetype . '"')
call s:Expect(&commentstring ==# '# %s', 'sample.lsh: commentstring is "' . &commentstring . '"')
call s:Expect(&indentexpr ==# 'GetShIndent()', 'sample.lsh: indentexpr is "' . &indentexpr . '"')
for s:lnum in range(1, line('$'))
  for s:col in range(1, len(getline(s:lnum)))
    let s:errors = filter(s:Names(s:lnum, s:col), 'v:val =~? "error"')
    call s:Expect(empty(s:errors), printf('line %d column %d: %s', s:lnum, s:col, join(s:errors, ', ')))
  endfor
endfor

call s:ExpectGroup(2, 'typed: strict', 'lucashDirective')
call s:ExpectGroup(3, 'import', 'lucashImportKeyword')
call s:ExpectGroup(3, 'as pause', 'lucashImportKeyword')
call s:ExpectGroup(3, 'from', 'lucashImportKeyword')
call s:ExpectGroup(3, '"./hosts.lsh"', 'lucashString')
call s:ExpectGroup(4, '*', 'lucashImportKeyword')
call s:ExpectGroup(6, 'type', 'lucashTypeKeyword')
call s:ExpectGroup(6, 'Port', 'lucashTypeName')
call s:ExpectGroup(6, 'number', 'lucashBuiltinType')
call s:ExpectGroup(7, 'const', 'lucashDeclarationKeyword')
call s:ExpectGroup(7, 'hosts', 'lucashDeclaredName')
call s:ExpectGroup(7, 'string[]', 'lucashBuiltinType')
call s:ExpectGroup(7, '"web1"', 'lucashString')
call s:ExpectGroup(8, 'Record', 'lucashBuiltinType')
call s:ExpectGroup(8, '8080', 'lucashNumber')
call s:ExpectGroup(9, 'var', 'lucashDeclarationKeyword')
call s:ExpectGroup(10, '$HOME', 'lucashInterpolation')
call s:ExpectGroup(10, '${name}', 'lucashInterpolation')
call s:ExpectGroup(11, '=>', 'lucashArrow')
call s:ExpectGroup(11, 'startsWith', 'lucashMethod')
call s:ExpectGroup(13, 'export', 'lucashExportKeyword')
call s:ExpectGroup(13, 'function', 'lucashFunctionKeyword')
call s:ExpectGroup(13, 'deploy-web', 'lucashFunctionName')
call s:ExpectGroup(13, 'host:', 'lucashParameterName')
call s:ExpectGroup(13, 'number', 'lucashBuiltinType')
call s:ExpectGroup(13, '80', 'lucashNumber')
call s:ExpectGroup(13, '...', 'lucashRestOperator')
call s:ExpectGroup(13, 'boolean', 'lucashBuiltinType')
call s:ExpectGroup(14, 'lsc-expect-error', 'lucashDirective')
call s:ExpectNoLucash(15, 'curl')
call s:ExpectTopLevel(18, 'function')
call s:ExpectGroup(18, 'cleanup', 'lucashFunctionName')
call s:ExpectGroup(18, 'boolean', 'lucashBuiltinType')
call s:ExpectGroup(22, 'greet', 'lucashFunctionName')
call s:ExpectNoLucash(22, 'echo')
call s:ExpectGroup(24, 'for', 'lucashLoopKeyword')
call s:ExpectGroup(24, 'const', 'lucashDeclarationKeyword')
call s:ExpectGroup(24, 'of hosts', 'lucashLoopKeyword')
call s:ExpectTopLevel(28, 'web')
call s:ExpectGroup(28, 'each', 'lucashMethod')
call s:ExpectGroup(28, '|h|', 'lucashBlockParameters')
call s:ExpectGroup(29, '|h|', 'lucashBlockParameters')
call s:ExpectGroup(33, '${hosts@J}', 'lucashJsonExpansion')
call s:ExpectTopLevel(35, 'export')
call s:ExpectGroup(35, 'const', 'lucashDeclarationKeyword')
call s:ExpectGroup(36, 'var', 'lucashDeclarationKeyword')
call s:ExpectGroup(37, 'type', 'lucashTypeKeyword')
call s:ExpectGroup(37, 'Host', 'lucashTypeName')
call s:ExpectNoLucash(39, 'ls')
call s:ExpectNoLucash(40, 'import')
call s:ExpectNoLucash(41, 'check')
call s:ExpectTopLevel(44, 'host')
call s:ExpectNoLucash(44, 'for')
call s:ExpectGroup(47, 'import', 'lucashImportKeyword')
call s:ExpectGroup(47, '"./settings.lsh"', 'lucashString')
call s:ExpectGroup(48, 'body:', 'lucashParameterName')
call s:ExpectGroup(48, 'block', 'lucashBuiltinType')
call s:ExpectGroup(52, 'integer', 'lucashBuiltinType')

" A `do` in a comment must not put a far line inside a loop after a jump.
let s:far = s:folder . '/far.lsh'
call writefile(['# typed: strict', '# do not edit'] + repeat(['echo hello'], 300) + ['export PATH'], s:far)
execute 'silent edit ' . fnameescape(s:far)
let s:last = map(synstack(line('$'), 1), 'synIDattr(v:val, "name")')
call s:Expect(index(s:last, 'shDo') < 0, 'far.lsh: the last line is in [' . join(s:last, ', ') . ']')

if empty(s:failures)
  call writefile(['vim: lucash filetype and syntax tests pass'], '/dev/stdout')
  qall!
endif
call writefile(s:failures, '/dev/stderr')
cquit 1
