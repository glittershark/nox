An alias in a let is a new thunk, so unlike in Nix, it isn't the same object as what it
refers to, and the two functions are compared:

  $ nox eval -expr 'let f = x: x; g = f; in [ f ] == [ g ]'
  false

With -error-on-function-equality, comparing two different functions is an error instead:

  $ nox eval -error-on-function-equality -expr 'let f = x: x; g = f; in [ f ] == [ g ]'
  error: comparing functions for equality, which can give a different result than nix
      ┌─ «string»:1:25
    1 │  let f = x: x; g = f; in [ f ] == [ g ]
      │                          ^^^^^^^^^^^^^^ 
      = value: <lambda>
      = value: <lambda>
  [1]
  $ nox eval -error-on-function-equality -expr 'let f = x: x; g = f; in builtins.elem f [ g ]'
  error: comparing functions for equality, which can give a different result than nix
      ┌─ «string»:1:25
    1 │  let f = x: x; g = f; in builtins.elem f [ g ]
      │                          ^^^^^^^^^^^^^^^^^^^^^ 
      = value: <lambda>
      = value: <lambda>
      = while calling the 'elem' builtin
  [1]
  $ nox eval -error-on-function-equality -expr 'let f = x: x; g = f; in { a = f; } != { a = g; }'
  error: comparing functions for equality, which can give a different result than nix
      ┌─ «string»:1:25
    1 │  let f = x: x; g = f; in { a = f; } != { a = g; }
      │                          ^^^^^^^^^^^^^^^^^^^^^^^^ 
      = value: <lambda>
      = value: <lambda>
  [1]

Comparisons that don't reach two different functions are unaffected:

  $ nox eval -error-on-function-equality -expr 'let f = x: x; in [ f ] == [ f ]'
  true

  $ nox eval -error-on-function-equality -expr '(x: x) == 1'
  false
  $ nox eval -error-on-function-equality -expr '[ 1 (x: x) ] == [ 2 (x: x) ]'
  false
  $ nox eval -error-on-function-equality -expr '{ a = 1; } == { a = 1; }'
  true
