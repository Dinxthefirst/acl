# ACL - a coding language

ACL (**A** **C**oding **L**anguage) is a small functional programming language with Hindley–Milner type inference.

## Features

ACL is built on the lambda calculus with let-polymorphism. Every program is
type checked before it runs, and types are inferred — no annotations are needed.

- Integers (64-bit) and booleans
- First-class functions, closures and currying
- Let-polymorphism (`let id x = x in id id 1`)
- If-then-else
- Pairs `(1, true)` with projections `fst` and `snd`
- Lists with literal syntax `[1; 2; 3]` and cons `::`
- Built-in list functions `hd`, `tl`, `rev`, `is_empty`
- Syntactic sugar for multi-argument lambdas and function bindings

### Lambda abstractions

A lambda abstraction is written

```
\x -> x + 1
```

which corresponds to $\lambda x . x + 1$ and has type `int -> int`.

Multiple parameters can be listed, or lambdas nested:

```
\x y -> x + y
\x -> \y -> x + y
```

Both correspond to $\lambda x. \lambda y. x + y$ and have type `int -> int -> int`.

### Let expressions

`let` binds a name in an expression:

```
let x = 1 in x
```

Functions can be bound as lambdas, or with their parameters written directly
after the name. These two are equivalent:

```
let inc = \x -> x + 1 in inc
let inc x = x + 1 in inc
```

`inc` adds one to its argument and has type `int -> int`.

### Application

Application is juxtaposition and associates to the left:

```
inc 1                              (* 2 *)
(\x -> x + 1) 1                    (* 2 *)
let add x y = x + y in add 2 3     (* 5 *)
```

Functions are curried, so partial application works:

```
let add x y = x + y in
let inc = add 1 in
inc 41                             (* 42 *)
```

### Polymorphism

Names bound by `let` are generalized, so they can be used at several types:

```
let id x = x in id id 1            (* 1 *)
```

Here `id` has type `∀a. a -> a`, and is used both at `int -> int` and at
`(int -> int) -> (int -> int)`.

Lambda-bound variables are monomorphic, so the same program written with a
lambda is rejected by the type checker:

```
(\id -> id id 1) (\x -> x)         (* type error *)
```

### Pairs

```
(1, true)                          (* type: (int, bool) *)
\x -> (x, x)                       (* type: a -> (a, a) *)
fst (1, 2) + snd (3, 4)            (* 5 *)
```

| Function | Type         | Description      |
| -------- | ------------ | ---------------- |
| `fst`    | `a × b -> a` | First component  |
| `snd`    | `a × b -> b` | Second component |

Larger tuples can be built by nesting pairs: `(1, (true, [2]))`.

### Lists

```
[]                                 (* type: [a] *)
[1; 2; 3]                          (* type: [int] *)
1 :: 2 :: []                       (* [1; 2] *)
\x xs -> x :: xs                   (* type: a -> [a] -> [a] *)
```

All elements of a list must have the same type, so `[1; true]` is a type error.

Built-in functions:

| Function   | Type          | Description                       |
| ---------- | ------------- | --------------------------------- |
| `hd`       | `[a] -> a`    | First element (error on `[]`)     |
| `tl`       | `[a] -> [a]`  | All but the first (error on `[]`) |
| `rev`      | `[a] -> [a]`  | Reverse a list                    |
| `is_empty` | `[a] -> bool` | Is the list empty?                |

### Operators

From lowest to highest precedence:

| Operator                                | Associativity | Types                        |
| --------------------------------------- | ------------- | ---------------------------- |
| `let ... in`, `\ ... ->`, `if ... else` | extend right  |
| `or`                                    | left          | `bool -> bool -> bool`       |
| `and`                                   | left          | `bool -> bool -> bool`       |
| `=` `<>` `<` `<=` `>` `>=`              | none          | see below                    |
| `::`                                    | right         | `a -> [a] -> [a]`            |
| `+` `-`                                 | left          | `int -> int -> int`          |
| `*` `/` `mod`                           | left          | `int -> int -> int`          |
| unary `-`, `not`                        | prefix        | `int -> int`, `bool -> bool` |
| application                             | left          |                              |

- `<`, `<=`, `>` and `>=` compare integers.
- `=` and `<>` compare two values of the same type structurally (integers, booleans and lists). Comparing functions is a runtime error.
- `and` and `or` short-circuit: `is_empty xs or hd xs = 0` never calls `hd` on an empty list.
- Comparisons do not chain: `1 < 2 < 3` is a syntax error.
- `f -1` parses as subtraction; write `f (-1)` to pass a negative number.

### Lexical syntax

- Identifiers start with a letter or `_`, followed by letters, digits or `_`.
- Integer literals are decimal without leading zeros (`0`, `42`, not `007`).
- Keywords: `let`, `in`, `true`, `false`, `not`, `and`, `or`, `mod`.
- Comments are written `(* ... *)` and can be nested.

### Errors

Errors are reported with file, line and column:

- **Syntax errors** from the lexer or parser.
- **Type errors**, e.g. `1 + true`, applying a non-function, or infinite types such as `\x -> x x`.
- **Runtime errors** in well-typed programs: division or `mod` by zero, `hd []`, `tl []`, and comparing functions with `=`.

## Tools

Written in OCaml and built with Dune.
The lexer is generated with ocamllex and the parser with the Menhir LR(1)
parser generator, which turns program text into an AST.

## Develop using Dune

To build the project

```
dune build
```

To run the tests

```
dune test
```

To type check a file

```
dune exec acl -- sem FILE
```

To run a file

```
dune exec acl -- run FILE
```

To get the abstract syntax tree

```
dune exec acl -- ast FILE
```

## Develop using Nix

To enter the development shell

```
nix develop
```

Then all Dune commands are available.

## Further work

- Recursive bindings (`let rec`), needed to write functions such as `map` and
  `length`
- Pattern matching on lists
- Records
- Recursive types (`μa. t`, which unfolds to `t[μa. t / a]`)

## Based on

[Operational Semantics and Polymorphic Type Inference](https://era.ed.ac.uk/items/cabb5760-1575-40be-83cd-0de78cec344e/full)

[A Machine-Oriented Logic Based on the Resolution Principle](https://dl.acm.org/doi/10.1145/321250.321253)
