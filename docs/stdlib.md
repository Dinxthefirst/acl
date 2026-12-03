# Standard library

## Functions

These functions are available in every program. They are written in ACL itself (in `lib/library/library.ml`), so their types are inferred like any other definition, and they can be shadowed by user bindings (`let map = 1 in map` is fine).

| Function   | Type                             | Description                              |
| ---------- | -------------------------------- | ---------------------------------------- |
| `hd`       | `[a] -> a`                       | First element                            |
| `tl`       | `[a] -> [a]`                     | All but the first element                |
| `is_empty` | `[a] -> bool`                    | Is the list empty?                       |
| `length`   | `[a] -> int`                     | Number of elements                       |
| `rev`      | `[a] -> [a]`                     | Reverse a list                           |
| `map`      | `(a -> b) -> [a] -> [b]`         | Apply a function to every element        |
| `filter`   | `(a -> bool) -> [a] -> [a]`      | Keep the elements satisfying a predicate |
| `foldl`    | `(a -> b -> a) -> a -> [b] -> a` | Combine the elements from the left       |
| `fst`      | `a × b -> a`                     | First component of a pair                |
| `snd`      | `a × b -> b`                     | Second component of a pair               |

## Examples

```
foldl (\acc x -> acc + x) 0 (map (\x -> x * x) (filter (\x -> x > 1) [1; 2; 3]))
```

Evaluates to 13.

```
let xs = [3; 1; 4; 1; 5; 9; 2; 6] in
let evens = filter (\x -> x mod 2 = 0) xs in
let sum = foldl (\acc x -> acc + x) 0 (map (\x -> x * x) evens) in
let max = foldl (\m x -> if x > m then x else m) (hd xs) (tl xs) in
let first_even = if is_empty evens then 0 else hd evens in
let squares = map (\x -> (x, x * x)) (rev evens) in
(map fst squares, [sum; max; first_even; length xs])
```

Evaluates to ([6; 2; 4], [56; 9; 4; 8]), with type [int] × [int].

## Functions that can fail

`hd` and `tl` fail with a match failure on `[]`.
