builtins.getEnv is the value of an environment variable, or "" if it isn't set:

  $ NOX_TEST_VAR='hello
  > world' nox eval -expr 'builtins.getEnv "NOX_TEST_VAR"'
  "hello\nworld"

  $ NOX_TEST_VAR= nox eval -expr 'builtins.getEnv "NOX_TEST_VAR"'
  ""

  $ env -u NOX_TEST_VAR nox eval -expr 'builtins.getEnv "NOX_TEST_VAR"'
  ""

  $ nox eval -expr 'builtins.getEnv ""'
  ""

The name has to be a string:

  $ nox eval -expr 'builtins.getEnv 1'
  error: expected a string but found an integer
      ┌─ «string»:1:1
    1 │  builtins.getEnv 1
      │  ^^^^^^^^^^^^^^^^^ 
      = value: 1
      = while calling the 'getEnv' builtin
  [1]
