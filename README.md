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
- Algebraic data types (`type option a = None | Some a`)
- Pattern matching on integers, booleans, pairs, lists and constructors
- Syntactic sugar for multi-argument lambdas and function bindings

## Program structure

A program is zero or more type declarations, each ended by `in`, followed by a
single expression:

```
type tree a = Leaf | Node (tree a) a (tree a) in

let rec size t = match t with
  | Leaf -> 0
  | Node l _ r -> size l + 1 + size r
in size (Node Leaf 1 Leaf)                 (* 1 *)
```

## Expressions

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

### Recursive functions

`let rec` makes the bound name visible in its own definition:

```
let rec fact n = if n = 0 then 1 else n * fact (n - 1) in fact 5      (* 120 *)

let rec map f xs = match xs with
  | [] -> []
  | x :: rest -> f x :: map f rest
in map                                     (* type: (a -> b) -> [a] -> [b] *)
```

The right-hand side of `let rec` must be a function, so `let rec x = x + 1`
is rejected. Inside its own body the function is monomorphic; it is
generalized afterwards, so `map` above can be used at any type.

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

Here `id` has type `∀a. a -> a`, and is used both at `int -> int` and at `(int -> int) -> (int -> int)`.

Lambda-bound variables are monomorphic, so the same program written with a lambda is rejected by the type checker:

```
(\id -> id id 1) (\x -> x)         (* type error *)
```

### If-then-else

```
if 1 < 2 then 10 else 20           (* 10 *)
\c -> if c then 1 else 2           (* type: bool -> int *)
```

The condition must be a `bool`, and both branches must have the same type, so
`if true then 1 else false` is a type error. The `else` branch is required.
Only the chosen branch is evaluated.

### Pairs

```
(1, true)                          (* type: int × bool *)
\x -> (x, x)                       (* type: a -> a × a *)
fst (1, 2) + snd (3, 4)            (* 5 *)
```

| Function | Type         | Description      |
| -------- | ------------ | ---------------- |
| `fst`    | `a × b -> a` | First component  |
| `snd`    | `a × b -> b` | Second component |

Larger tuples can be built by nesting pairs: `(1, (true, [2]))` has type `int × (bool × [int])`.

`×` binds tighter than `->`, so `a × b -> a` means `(a × b) -> a`. Nested pairs and function types inside a pair are always parenthesized.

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

## Algebraic data types

A type declaration introduces a new type and its constructors:

```
type color = Red | Green | Blue in
type option a = None | Some a in
type tree a = Leaf | Node (tree a) a (tree a) in
...
```

- Type names start with a lowercase letter and may take type parameters (`option a`). `int`, `bool` and `list` are reserved.
- Constructors start with an uppercase letter and take zero or more arguments.
- Types can be recursive (`tree a` refers to itself) and can refer to types declared later in the same program.

Argument types are written with:

| Syntax        | Meaning                          |
| ------------- | -------------------------------- |
| `int`, `bool` | Base types                       |
| `a`           | A parameter of the declared type |
| `tree a`      | A declared type applied to types |
| `[t]`         | List of `t`                      |
| `t1 * t2`     | Pair, printed `t1 × t2`          |
| `t1 -> t2`    | Function                         |

Constructors are curried functions, so they can be partially applied:

```
Some                               (* type: a -> option a *)
Node Leaf                          (* type: a -> tree a -> tree a *)
```

Values of the same type can be compared with `=` and `<>`, as long as they do not contain functions.

## Pattern matching

```
match e with
| p1 -> e1
| p2 -> e2
...
```

The cases are tried from top to bottom, and the first matching pattern wins.
The leading `|` is optional.

| Pattern       | Matches                                  |
| ------------- | ---------------------------------------- |
| `_`           | Anything, binds nothing                  |
| `x`           | Anything, binds it to `x`                |
| `0`, `true`   | That integer or boolean                  |
| `[]`          | The empty list                           |
| `p1 :: p2`    | A non-empty list (head and tail)         |
| `[p1; p2]`    | A list of exactly that length            |
| `(p1, p2)`    | A pair                                   |
| `C p1 ... pn` | Constructor `C` applied to `n` arguments |

Patterns can be nested:

```
type option a = None | Some a in
let rec find p xs = match xs with
  | [] -> None
  | x :: rest -> if p x then Some x else find p rest
in match find (\x -> x > 2) [1; 2; 3; 4] with
  | None -> 0
  | Some x -> x                    (* 3 *)
```

Typing rules:

- Every pattern must have the type of the matched expression, and every case body must have the same type.
- A variable may only appear once in a pattern, so `(x, x)` is rejected.
- A constructor pattern must have exactly as many arguments as the constructor.

A `match` whose cases do not cover the value fails at runtime with a match
failure. There is no exhaustiveness check yet.

A nested `match` takes all cases that follow it, so wrap an inner `match` in
parentheses:

```
match a with
| [] -> (match b with [] -> 0 | _ -> 1)
| _ -> 2
```

## Operators

From lowest to highest precedence:

| Operator                                                | Associativity | Types                        |
| ------------------------------------------------------- | ------------- | ---------------------------- |
| `let ... in`, `\ ... ->`, `if ... else`, `match ... ->` | extend right  |
| `or`                                                    | left          | `bool -> bool -> bool`       |
| `and`                                                   | left          | `bool -> bool -> bool`       |
| `=` `<>` `<` `<=` `>` `>=`                              | none          | see below                    |
| `::`                                                    | right         | `a -> [a] -> [a]`            |
| `+` `-`                                                 | left          | `int -> int -> int`          |
| `*` `/` `mod`                                           | left          | `int -> int -> int`          |
| unary `-`, `not`                                        | prefix        | `int -> int`, `bool -> bool` |
| application                                             | left          |                              |

- `<`, `<=`, `>` and `>=` compare integers.
- `=` and `<>` compare two values of the same type structurally (integers, booleans and lists). Comparing functions is a runtime error.
- `and` and `or` short-circuit: `is_empty xs or hd xs = 0` never calls `hd` on an empty list.
- Comparisons do not chain: `1 < 2 < 3` is a syntax error.
- `f -1` parses as subtraction; write `f (-1)` to pass a negative number.

## Lexical syntax

- Variables and type names start with a lowercase letter or `_`, followed by letters, digits or `_`.
- Constructors start with an uppercase letter.
- `_` on its own is the wildcard pattern.
- Integer literals are decimal without leading zeros (`0`, `42`, not `007`).
- Keywords: `let`, `rec`, `in`, `if`, `then`, `else`, `match`, `with`, `type`, `true`, `false`, `not`, `and`, `or`, `mod`.
- Comments are written `(* ... *)` and can be nested.

## Errors

Errors are reported with file, line and column:

- **Syntax errors** from the lexer or parser.
- **Type errors**, for example:
  - `1 + true`, a non-`bool` condition, or branches of different types
  - applying a non-function, or infinite types such as `\x -> x x`
  - unknown or duplicate types and constructors, unbound type variables, and constructors applied to the wrong number of arguments in patterns
  - a variable bound twice in a pattern
  - a `let rec` whose right-hand side is not a function
- **Runtime errors** in well-typed programs: division or `mod` by zero, `hd []`, `tl []`, comparing functions with `=`, and match failures.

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

To run a file

```
dune exec acl -- run FILE
```

To type check a file

```
dune exec acl -- sem FILE
```

To get the typed AST of a file

```
dune exec acl -- ast FILE
```

The `--` separates Dune's arguments from those passed to `acl`.

## Develop using Nix

To enter the development shell

```
nix develop
```

Then all Dune commands are available.

## Further work

- Records
- Mutually recursive functions (`let rec f = ... and g = ...`)
- Redefine built-in lists as an algebraic data type
- Exhaustiveness and redundancy checks for `match`

## Based on

[Operational Semantics and Polymorphic Type Inference](https://era.ed.ac.uk/items/cabb5760-1575-40be-83cd-0de78cec344e/full)

[A Machine-Oriented Logic Based on the Resolution Principle](https://dl.acm.org/doi/10.1145/321250.321253)
