Functions are never equal, not even to themselves:

  $ nox eval -expr 'let f = x: x; in [ f ] == [ f ]'
  false
  $ nox eval -expr 'let f = x: x; in builtins.elem f [ f ]'
  false

With -error-on-function-equality, comparing two functions is an error instead:

  $ nox eval -error-on-function-equality -expr 'let f = x: x; in [ f ] == [ f ]'
  error: comparing functions for equality, which can give a different result than nix
      ┌─ «string»:1:18
    1 │  let f = x: x; in [ f ] == [ f ]
      │                   ^^^^^^^^^^^^^^ 
      = value: <lambda>
      = value: <lambda>
  [1]
  $ nox eval -error-on-function-equality -expr 'let f = x: x; in builtins.elem f [ f ]'
  error: comparing functions for equality, which can give a different result than nix
      ┌─ «string»:1:18
    1 │  let f = x: x; in builtins.elem f [ f ]
      │                   ^^^^^^^^^^^^^^^^^^^^^ 
      = value: <lambda>
      = value: <lambda>
      = while calling the 'elem' builtin
  [1]
  $ nox eval -error-on-function-equality -expr 'let f = x: x; in { a = f; } != { a = f; }'
  error: comparing functions for equality, which can give a different result than nix
      ┌─ «string»:1:18
    1 │  let f = x: x; in { a = f; } != { a = f; }
      │                   ^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: <lambda>
      = value: <lambda>
  [1]

Comparisons that don't reach two functions are unaffected:

  $ nox eval -error-on-function-equality -expr '(x: x) == 1'
  false
  $ nox eval -error-on-function-equality -expr '[ 1 (x: x) ] == [ 2 (x: x) ]'
  false
  $ nox eval -error-on-function-equality -expr '{ a = 1; } == { a = 1; }'
  true
