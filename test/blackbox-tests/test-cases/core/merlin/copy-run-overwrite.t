The external command replaces the entire output of copy#, including its
line directive. Merlin should not associate input.txt with foo.ml.

  $ make_dune_project 3.25
  $ echo 'let value = 1' > input.txt
  $ echo 'let value = 2' > other.txt
  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    (copy# input.txt foo.ml)
  >    (run cp %{dep:other.txt} foo.ml))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ cat _build/default/foo.ml
  let value = 2
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))

Overwriting an intermediate after it was read must not change the origin
of the file that consumed it.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    (copy# input.txt tmp)
  >    (copy# tmp foo.ml)
  >    (run cp %{dep:other.txt} tmp))))
  > EOF
  $ dune build .merlin-conf/lib-foo foo.ml
  $ cat _build/default/foo.ml
  # 1 "tmp"
  # 1 "input.txt"
  let value = 1
  $ cat _build/default/tmp
  let value = 2
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
  $ query_ocaml_merlin_pp tmp | grep -E 'UNIT_NAME|ERROR'
  ((ERROR "No config found for file tmp. Try calling 'dune build'."))

When the command replaces tmp before the read, foo.ml comes from the
new tmp. The lookup currently loses that direct link too.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule
  >  (action
  >   (progn
  >    (copy# input.txt tmp)
  >    (run cp %{dep:other.txt} tmp)
  >    (copy# tmp foo.ml))))
  > EOF
  $ lookup () { query_ocaml_merlin_pp "$1" | grep -E 'UNIT_NAME|ERROR'; }
  $ dune build foo.ml
  $ cat _build/default/foo.ml
  # 1 "tmp"
  let value = 2
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ lookup tmp
  ((ERROR "No config found for file tmp. Try calling 'dune build'."))

The redirect only opens tmp at the first write, after the copy to foo.ml.
Merlin currently follows the replacement instead of the original.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (targets tmp foo.ml) (deps input.txt other.txt)
  >  (action
  >   (no-infer
  >    (progn
  >     (copy# input.txt tmp)
  >     (with-stdout-to tmp (progn (copy# tmp foo.ml) (cat other.txt)))))))
  > EOF
  $ dune build foo.ml
  $ cat _build/default/foo.ml _build/default/tmp
  # 1 "tmp"
  # 1 "input.txt"
  let value = 1
  let value = 2
  $ lookup input.txt
  ((ERROR "No config found for file input.txt. Try calling 'dune build'."))
  $ lookup tmp
   (UNIT_NAME foo)

A command that leaves the copy intact should not drop the mapping.

  $ cat > dune <<EOF
  > (library (name foo))
  > (rule (action (progn (copy# input.txt foo.ml) (run cat foo.ml))))
  > EOF
  $ dune build foo.ml
  # 1 "input.txt"
  let value = 1
  $ query_ocaml_merlin_pp input.txt | grep -E 'UNIT_NAME|ERROR'
   (UNIT_NAME foo)
