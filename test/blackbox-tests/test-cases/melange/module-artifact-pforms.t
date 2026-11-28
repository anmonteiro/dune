Module artifact variables should resolve artifacts produced by Melange-only
libraries.

  $ make_melange_project 3.21 1.0

  $ cat > dune <<'EOF'
  > (library
  >  (name foo)
  >  (modes melange))
  > EOF

  $ cat > foo.mli <<'EOF'
  > val x : int
  > EOF

  $ cat > foo.ml <<'EOF'
  > let x = 42
  > EOF

Requesting an interface artifact does not compile the implementation.

  $ dune build .foo.objs/melange/foo.cmti
  $ ls _build/default/.foo.objs/melange/foo.* | sort
  _build/default/.foo.objs/melange/foo.cmi
  _build/default/.foo.objs/melange/foo.cmti

The remaining module artifacts can still be requested directly.

  $ dune build .foo.objs/melange/foo.{cmi,cmj,cmt,cmti}
  $ ls _build/default/.foo.objs/melange/foo.* | sort
  _build/default/.foo.objs/melange/foo.cmi
  _build/default/.foo.objs/melange/foo.cmj
  _build/default/.foo.objs/melange/foo.cmt
  _build/default/.foo.objs/melange/foo.cmti

Module artifact variables resolve artifacts from the Melange object directory
for a Melange-only library.

  $ dune build '%{cmi:foo}'
  $ dune build '%{cmt:foo}'
  $ dune build '%{cmti:foo}'

The variable for Melange's compiled module artifact is not recognized.

  $ dune build '%{cmj:foo}'
  Usage: dune build [--help] [OPTION]… [TARGET]…
  dune: TARGET… arguments: Unknown macro %{cmj:..}
  [1]

Private compilation of a mixed-mode library uses the OCaml context.

  $ cat > dune <<'EOF'
  > (library
  >  (name foo)
  >  (modes melange byte))
  > EOF
  $ dune ocaml top-module foo.ml > /dev/null
  $ test -f _build/default/.topmod/foo.ml/foo.cmo
  $ test ! -e _build/default/.topmod/foo.ml/foo.cmj
