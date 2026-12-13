(lang dune 3.22)

(using menhir 3.0)

(name nox)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name nox)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
  (ocaml
   (= 5.4.0))
  (menhir
   (>= 20260209))
  base_quickcheck
  core
  core_bench
  core_unix
  jsonaf
  memtrace
  ocaml-embed-file
  conf-openssl
  filesystem
  (grace
   (>= 0.4.1))
  parallel
  ppx_jane
  re
  vec
  (expect_test_helpers_core :with-test)
  (ppx_quick_test :with-test)
  ; Pinned so that formatting is the same everywhere.
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.29.0+ox))))
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
