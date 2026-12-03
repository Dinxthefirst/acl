# Contributing

## Tools

Written in OCaml and built with Dune.

The lexer is generated with ocamllex and the parser with the Menhir LR(1) parser generator, which turns program text into an AST.

## Project layout

| Path           | Library   | Contents                                               |
| -------------- | --------- | ------------------------------------------------------ |
| `bin/`         |           | `main.ml` (the `acl` command)                          |
| `lib/asts/`    | `asts`    | `Ast` (untyped), `Tast` (typed), `Position`, printers  |
| `lib/parsing/` | `parsing` | `lexer.mll`, `parser.mly`, `Parse` (entry points)      |
| `lib/semant/`  | `semant`  | `Robinson` (type inference), `Substitution`, `Prelude` |
| `lib/eval/`    | `eval`    | `Evaluator`, `Semobj` (runtime values), `Prelude`      |
| `lib/library/` | `library` | The standard library, written in ACL                   |
| `lib/util/`    | `util`    | `Env` (environments)                                   |
| `test/`        |           | `test_acl.ml`, end-to-end tests                        |

## Pipeline

    source -> lexer -> tokens -> parser -> AST -> typechecker -> TAST -> evaluator -> value

1. **Lexer** (`lexer.mll`, ocamllex): turns text into tokens. Handles comments, keywords and integer literals. Errors raise `Lexer.Err`.
2. **Parser** (`parser.mly`, Menhir): builds the `Ast`. Syntactic sugar is removed here: `\x y -> e` and `let f x = e` become nested `Abs` nodes, and `[a; b]` becomes `Cons`/`Nil`. Errors raise `Parser.Error`.
3. **Typechecker** (`Robinson`, algorithm W): processes type declarations, then infers a type for every node and produces the `Tast`, with each node's type and each `let` binding's type scheme. Errors raise `Type_error`.
4. **Evaluator** (`Evaluator`): an environment-based interpreter over the `Tast`. Types are ignored at runtime. Errors raise `Runtime_error`.

Before a user program runs, `Library.initial_envs` loads the standard library.
It sends each library entry through the same pipeline and collects the
resulting type and value environments.

Every node carries a source position, so errors from any stage are reported as
`file:line:col`. The `acl` command uses exit codes 10 (lexer), 20 (parser),
30 (type) and 40 (runtime).

## Adding a library function

### In ACL

Prefer this whenever possible. Add an entry to `sources` in `lib/library/library.ml`. Each entry is a name and a complete ACL program whose value is the function:

```ocaml
; "sum", "let sum xs = foldl (\\acc x -> acc + x) 0 xs in sum"
```

- Entries load in order, so an entry can use the ones before it.
- The type is inferred, so there is nothing to write by hand.
- Entries must not declare types.
- Use `let rec` for recursive functions.

### As an OCaml primitive

Only for things ACL cannot express. A primitive needs two entries:

- its type scheme in `lib/semant/prelude.ml`, using the helpers in `Types` (`poly`, `mono`, `@->`, `list`, ...);
- its implementation in `lib/eval/prelude.ml`, as a `Prim`. Use `prim2` for two arguments, since primitives are curried.

### Checklist

- Add `type_ok` and `eval_ok` tests.
- Add the function to the table in `docs/stdlib.md`.
- `dune test` checks that each primitive has both a type and an implementation, that no library function shadows a primitive, and that no name is defined twice.

## Tests

All tests are in `test/test_acl.ml` and run with `dune test`. Each one
runs a source string through the whole pipeline:

| Helper                 | Passes when                                       |
| ---------------------- | ------------------------------------------------- |
| `eval_ok src expected` | `src` evaluates to a value printing as `expected` |
| `eval_wrong src`       | `src` type checks but fails at runtime            |
| `type_ok src expected` | `src` has type `expected`                         |
| `type_err src`         | `src` parses but is rejected by the typechecker   |
| `syntax_err src`       | `src` is rejected by the lexer or parser          |

- Type variables are renamed to `a`, `b`, ... in order of first occurrence,
  so expected types don't depend on fresh-variable numbering.
- Each failure prints the source and the reason. The run exits with code 1 if
  any test fails.
- Tests are grouped into functions (`lists`, `type_errors`, ...). Add new
  tests to the matching group, or add a group and call it in the main `let ()`.
- When fixing a bug, add a test that reproduces it first.

## Further work

- Records
- Mutually recursive functions (`let rec f = ... and g = ...`)
- Redefine built-in lists as an algebraic data type
- Exhaustiveness and redundancy checks for `match`
- I/O
