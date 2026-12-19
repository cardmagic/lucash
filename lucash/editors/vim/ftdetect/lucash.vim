" Sets the lucash filetype by file name, by shebang, or by the type directive.
" A Sorbet file also starts with `# typed: strict`, so the directive applies
" only to a file that vim gave no filetype, or a conf or shell filetype.

function! s:HasDirective(line) abort
  return a:line =~# '^\s*# typed: \%(off\|basic\|strict\|strong\)\s*$'
endfunction

function! s:Detect() abort
  if &filetype ==# 'lucash'
    return
  endif
  let first = getline(1)
  if first =~# '^#!.*\<lucash\>'
    set filetype=lucash
    return
  endif
  if index(['', 'conf', 'sh', 'bash'], &filetype) < 0
    return
  endif
  let directive = first =~# '^#!' ? getline(2) : first
  if s:HasDirective(directive)
    set filetype=lucash
  endif
endfunction

autocmd BufNewFile,BufRead *.lsh,.lucashrc set filetype=lucash
autocmd BufNewFile,BufRead * call s:Detect()
