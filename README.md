# ACL — A Coding Language

ACL (**A** **C**oding **L**anguage) is a small functional programming language with Hindley–Milner type inference.

## Example

A binary-tree sort:

```
type option a = None | Some a in
type tree a = Leaf | Node (tree a) a (tree a) in

let rec insert x t = match t with
  | Leaf -> Node Leaf x Leaf
  | Node l y r ->
      if x < y then Node (insert x l) y r
      else Node l y (insert x r)
in
let to_list t =
  let rec go t acc = match t with
    | Leaf -> acc
    | Node l x r -> go l (x :: go r acc)
  in go t []
in
let rec find p xs = match xs with
  | [] -> None
  | x :: rest -> if p x then Some x else find p rest
in
let sort xs = to_list (foldl (\t x -> insert x t) Leaf xs) in
let sorted = sort [5; 2; 8; 1; 9] in
match find (\x -> x > 4) sorted with
  | None -> (0, sorted)
  | Some x -> (x, sorted)
```

Evaluates to (5, [1; 2; 5; 8; 9]), with type int × [int]

## Features

ACL is built on the lambda calculus with let-polymorphism. Every program is
type checked before it runs, and types are inferred — no annotations are needed.

- Integers (64-bit) and booleans
- First-class functions, closures and currying
- Let-polymorphism (`let id x = x in id id 1`)
- If-then-else
- Pairs `(1, true)` with projections `fst` and `snd`
- Lists with literal syntax `[1; 2; 3]` and cons `::`
- Algebraic data types (`type option a = None | Some a`)
- A standard library (`map`, `filter`, `foldl`, ...) written in ACL itself
- Pattern matching on integers, booleans, pairs, lists and constructors
- Syntactic sugar for multi-argument lambdas and function bindings

## Getting started

### Build

To build the project

```
dune build
```

### Test

To run the tests

```
dune test
```

### Run, type check

To run a file

```
dune exec acl -- run FILE
```

To type check a file

```
dune exec acl -- sem FILE
```

The `--` separates Dune's arguments from those passed to `acl`.

### Nix

To enter the development shell

```
nix develop
```

Then all Dune commands are available.

## Documentation

[Language](docs/language.md)

[Standard library](docs/stdlib.md)

[Contributing](docs/contributing.md)

## Based on

[Operational Semantics and Polymorphic Type Inference](https://era.ed.ac.uk/items/cabb5760-1575-40be-83cd-0de78cec344e/full)

[A Machine-Oriented Logic Based on the Resolution Principle](https://dl.acm.org/doi/10.1145/321250.321253)
