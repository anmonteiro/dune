Replacing a directory target should drop mappings for its previous contents.

  $ make_dune_project 3.25
  $ export DUNE_CACHE=disabled
  $ echo 'let value = 42' > first.txt
  $ echo 'let value = 43' > second.txt
  $ lookup () {
  >   cat > dune <<EOF
  > (library (name foo))
  > (rule (targets (dir gen))
  >  (deps first.txt second.txt)
  >  (action (no-infer (progn (run mkdir gen) ($1 gen/input.txt)))))
  > (rule (action (copy# gen/input.txt foo.ml)))
  > EOF
  >   dune build .merlin-conf/lib-foo foo.ml &&
  >   tail -1 _build/default/foo.ml &&
  >   query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  > }
  $ lookup "copy# first.txt"
  let value = 42
   (UNIT_NAME foo)

Recreating the directory can produce a new mapping at the same path.

  $ echo 'let value = 44' > first.txt
  $ lookup "copy# first.txt"
  let value = 44
   (UNIT_NAME foo)

A replacement without a copy# should invalidate the mapping.

  $ lookup "run cp second.txt"
  let value = 43
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

A recursive copy replaces the child of a directory target in the same
action. The old source no longer maps to foo.ml.

  $ mkdir seed overlay
  $ touch seed/keep
  $ cp second.txt overlay/input.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets (dir gen)) (deps first.txt seed/keep (glob_files overlay/*))
  >  (action
  >   (no-infer
  >    (progn
  >     (copy seed gen)
  >     (copy# first.txt gen/input.txt)
  >     (copy overlay gen)))))
  > (rule (action (copy# gen/input.txt foo.ml)))
  > EOF
  $ dune build foo.ml
  $ cat _build/default/gen/input.txt
  let value = 43
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
  ((ERROR "No config found for file first.txt. Try calling 'dune build'."))

When the overlay contains the same bytes as the copy#, the original
mapping survives even though the plain copy replaced the child.

  $ printf '# 1 "first.txt"\nlet value = 44\n' > overlay/input.txt
  $ dune build foo.ml
  $ diff overlay/input.txt _build/default/gen/input.txt
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)

An overlay that leaves the child alone should keep the mapping.

  $ mv overlay/input.txt overlay/other
  $ dune build foo.ml
  $ diff overlay/other _build/default/gen/input.txt
  $ query_ocaml_merlin_pp first.txt | grep -E 'ERROR|UNIT_NAME'
   (UNIT_NAME foo)
