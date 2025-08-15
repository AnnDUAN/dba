# ToyC Compiler (OCaml, ocamllex + Menhir, RV32)

This is a minimal educational compiler for the ToyC language defined in your PDF. It parses, does basic semantic checks, generates a tiny TAC IR with simple optimizations, and emits RV32I assembly (.s).

## Build

```
opam switch create . 5.3.0 --no-install
opam install . --deps-only -y
dune build
```

## Use

```
dune exec toycc_cli -- examples/hello.tc
# -> hello.s
```

Limitations:
- Very small register/stack allocation, no full break/continue lowering (MVP).
- Function calls supported in syntax and semantic checks; argument passing is not fully implemented in codegen.
- Only `int` type as per spec.
