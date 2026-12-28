An unreadable Merlin database must not prevent unrelated rules from building.

  $ make_dune_project 3.25
  $ mkdir -p _build/.copy-db
  $ echo '(rule (action (write-file out ok)))' > dune
  $ dune build out

A watch build can still complete when the database cannot be written.
The next request retries the pending write without rebuilding foo.ml.

  $ touch input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ start_dune
  $ build .merlin-conf/lib-foo foo.ml
  Success
  $ rmdir _build/.copy-db
  $ build .merlin-conf/lib-foo
  Success
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)
  $ stop_dune_quiet

A repeated watch request restores a missing database.

  $ lookup () { query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'; }
  $ start_dune
  $ build foo.ml
  Success
  $ lookup
   (UNIT_NAME foo)
  $ mv _build/.copy-db _original
  $ build foo.ml
  Success
  $ lookup
   (UNIT_NAME foo)
  $ stop_dune_quiet

With no workspace cache and an unreadable snapshot, building an unrelated
target records an empty index. It overwrites the snapshot when it returns.

  $ echo '(rule (action (write-file marker "")))' >> dune
  $ mv _build/.db _lost
  $ mv _build/.copy-db _saved
  $ mkdir _build/.copy-db
  $ dune build marker
  $ rmdir _build/.copy-db
  $ mv _saved _build/.copy-db
  $ dune build marker
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

The database is unreadable while another action replaces foo.ml. When
the database becomes readable again, a cache hit removes the stale entry.

  $ dune build foo.ml
  $ mv _build/.copy-db _saved
  $ mkdir _build/.copy-db
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (write-file foo.ml "")))
  > EOF
  $ dune build foo.ml
  $ rmdir _build/.copy-db
  $ mv _saved _build/.copy-db
  $ dune build foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

Restoring an older snapshot should not bring back the stale entry.

  $ echo '(library (name foo)) (rule (action (copy# input.txt foo.ml)))' > dune
  $ dune build foo.ml
  $ echo '(library (name foo)) (rule (action (write-file foo.ml "")))' > dune
  $ dune build foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ mv _original _build/.copy-db
  $ dune build foo.ml
  $ lookup
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
