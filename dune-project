(lang dune 3.21)

(name monopoly)

(generate_opam_files true)

(source
 (github username/reponame))

(authors "Author Name <author@example.com>")

(maintainers "Maintainer Name <maintainer@example.com>")

(license LICENSE)

(documentation https://url/to/documentation)

(package
 (name monopoly)
 (synopsis "A short synopsis")
 (description "A longer description")
 (depends
  ocaml
  ANSITerminal
  (ounit2 :with-test)
  yojson
  lwt
  conduit-lwt-unix
  ipaddr
  websocket
  websocket-lwt-unix
  mirage-crypto-rng)
 (tags
  ("add topics" "to describe" your project)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
