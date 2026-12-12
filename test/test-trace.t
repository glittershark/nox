builtins.trace prints its first argument to stderr, and returns its second. Strings are
printed as they are:

  $ nox eval -expr 'builtins.trace "hello" 1'
  trace: hello
  1
  $ nox eval -expr 'builtins.trace "two\nlines" 1'
  trace: two
  lines
  1

Anything else is printed as a value:

  $ nox eval -expr 'builtins.trace 1 2'
  trace: 1
  2
  $ nox eval -expr 'builtins.trace null 2'
  trace: null
  2
  $ nox eval -expr 'builtins.trace [ ] 2'
  trace: [ ]
  2
  $ nox eval -expr 'builtins.trace { a = "q\"x"; } 2'
  trace: { a = «thunk»; }
  2

Only the first argument itself is forced, not what's inside it:

  $ nox eval -expr 'builtins.trace [ "x" (throw "no") ] 2'
  trace: [ «thunk» «thunk» ]
  2

The trace goes to stderr, not stdout:

  $ nox eval -expr 'builtins.trace "hello" 1' 2>/dev/null
  1

The trace is printed before the second argument is evaluated:

  $ nox eval -expr 'builtins.trace "hello" (throw "oh no")'
  trace: hello
  error: an error was thrown with the following message
      ┌─ «string»:1:25
    1 │  builtins.trace "hello" (throw "oh no")
      │                          ^^^^^^^^^^^^^ 
      = oh no
  [1]

An error from the first argument is still catchable:

  $ nox eval -expr 'builtins.tryEval (builtins.trace (throw "oh no") 2)'
  { success = false; value = false; }
