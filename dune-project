(lang dune 3.20)

(name acl)

(using menhir 3.0)

(generate_opam_files true)

(source
 (github dinxthefirst/acl))

(authors "Oliver Toft Kronvold <olivertoftk@live.dk>")

(maintainers "Oliver Toft Kronvold <olivertoftk@live.dk>")

(license LICENSE)

(package
 (name acl)
 (synopsis "A coding language")
 (depends ocaml))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
