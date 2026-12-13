Building with a warm shared cache preserves the Merlin mapping from the
original source to the copy# target.

  $ make_dune_project 3.16
  $ export DUNE_CACHE_ROOT="$PWD/.cache" DUNE_CACHE=enabled DUNE_SANDBOX=copy
  $ echo 'let value = 42' > input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (copy# input.txt foo.ml)))
  > EOF
  $ dune build @check foo.ml
  $ query_ocaml_merlin_pp input.txt | grep UNIT_NAME
   (UNIT_NAME foo)

Start with an empty build directory but keep the shared cache.

  $ mv _build _previous
  $ dune build @check foo.ml
  $ diff _previous/default/foo.ml _build/default/foo.ml
  $ query_ocaml_merlin_pp foo.ml | grep UNIT_NAME
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
