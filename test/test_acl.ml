(* End-to-end tests for ACL: lexer -> parser -> typechecker -> evaluator *)

module Lexer = Parsing.Lexer
module Parser = Parsing.Parser
module Tast = Asts.Tast
module SO = Eval.Semobj

(* ---------- pipeline ---------- *)

let parse src = Parsing.Parse.from_string src
let tenv, venv = Library.initial_envs ()
let typecheck src = Semant.Robinson.infer_program ~env:tenv (parse src)
let run src = Eval.Evaluator.eval_program ~env:venv (typecheck src)

(* ---------- printers (independent of Unparser/Semobj formats) ---------- *)

(* Renames type variables to a, b, c... in order of first occurrence, so
   tests do not depend on fresh-variable numbering. *)
let show_type (t : Tast.tau) : string =
  let names = Hashtbl.create 8 in
  let name v =
    match Hashtbl.find_opt names v with
    | Some n -> n
    | None ->
      let n =
        String.make 1 (Char.chr (Char.code 'a' + Hashtbl.length names))
      in
      Hashtbl.add names v n;
      n
  in
  (* explicit lets: OCaml evaluates (^) operands right-to-left *)
  let rec go = function
    | Tast.TyCon Tast.Int -> "int"
    | Tast.TyCon Tast.Bool -> "bool"
    | Tast.TyVar v -> name v
    | Tast.TList { tp } ->
      let s = go tp in
      "[" ^ s ^ "]"
    | Tast.TFunc { intp; outtp } ->
      let l = match intp with Tast.TFunc _ -> paren intp | _ -> go intp in
      let r = go outtp in
      l ^ " -> " ^ r
    | Tast.TPair { fst; snd } ->
      let l = component fst in
      let r = component snd in
      l ^ " \u{00D7} " ^ r
    | Tast.TCon { name; args } ->
      let args =
        List.rev (List.fold_left (fun acc t -> arg t :: acc) [] args)
      in
      String.concat " " (name :: args)
  and component t =
    match t with Tast.TFunc _ | Tast.TPair _ -> paren t | _ -> go t
  and arg t =
    match t with
    | Tast.TCon { args = _ :: _; _ } | Tast.TFunc _ | Tast.TPair _ -> paren t
    | _ -> go t
  and paren t =
    let s = go t in
    "(" ^ s ^ ")"
  in
  go t
;;

let rec show_value (v : SO.value) : string =
  match v with
  | Int i -> Int64.to_string i
  | Bool b -> string_of_bool b
  | List { vs } -> "[" ^ String.concat "; " (List.map show_value vs) ^ "]"
  | Closure _ | Prim _ -> "<fun>"
  | Pair { fst; snd } -> "(" ^ show_value fst ^ ", " ^ show_value snd ^ ")"
  | Con { name; args } ->
    name ^ " " ^ String.concat " " (List.map show_value args)
;;

(* ---------- harness ---------- *)

let total = ref 0
let failures = ref 0

let report src msg =
  incr failures;
  Printf.printf "FAIL  %S\n      %s\n" src msg
;;

let guard src f =
  incr total;
  try f () with
  | e -> report src ("unexpected exception: " ^ Printexc.to_string e)
;;

let builtins_consistent () =
  incr total;
  let names l = List.map fst l |> List.sort String.compare in
  let typed = names Semant.Prelude.builtins in
  let impl = names Eval.Prelude.builtins in
  let lib = names Library.sources in
  let missing a b = List.filter (fun n -> not (List.mem n b)) a in
  let dups l =
    let rec go = function
      | a :: (b :: _ as rest) -> if a = b then a :: go rest else go rest
      | _ -> []
    in
    List.sort_uniq String.compare (go l)
  in
  let problems =
    [ "typed but not implemented", missing typed impl
    ; "implemented but not typed", missing impl typed
    ; "library shadows prim", List.filter (fun n -> List.mem n typed) lib
    ; "duplicate library name", dups lib
    ]
    |> List.filter (fun (_, ns) -> ns <> [])
  in
  if problems <> []
  then
    report
      "builtins"
      (String.concat
         "; "
         (List.map
            (fun (what, ns) -> what ^ ": [" ^ String.concat ", " ns ^ "]")
            problems))
;;

(* program evaluates to a value printing as [expected] *)
let eval_ok src expected =
  guard src (fun () ->
    match run src with
    | v ->
      let got = show_value v in
      if got <> expected
      then report src (Printf.sprintf "expected %s, got %s" expected got)
    | exception SO.Runtime_error msg ->
      report src ("expected value, got Runtime Error: " ^ msg))
;;

(* program type checks but fails at runtime *)
let eval_wrong src =
  guard src (fun () ->
    match run src with
    | exception SO.Runtime_error _ -> ()
    | v -> report src ("expected Runtime Error, got " ^ show_value v))
;;

(* program has type [expected] (up to renaming of type variables) *)
let type_ok src expected =
  guard src (fun () ->
    let got = show_type (typecheck src).tp in
    if got <> expected
    then report src (Printf.sprintf "expected type %s, got %s" expected got))
;;

(* program parses but is rejected by the typechecker *)
let type_err src =
  incr total;
  match parse src with
  | exception e ->
    report src ("parse failed, expected type error: " ^ Printexc.to_string e)
  | ast ->
    (match Semant.Robinson.infer_program ~env:tenv ast with
     | exception Semant.Robinson.Type_error _ -> ()
     | exception e -> report src ("wrong exception: " ^ Printexc.to_string e)
     | texpr -> report src ("expected type error, got " ^ show_type texpr.tp))
;;

(* program is rejected by the lexer or parser *)
let syntax_err src =
  incr total;
  match parse src with
  | exception (Lexer.Err _ | Parser.Error) -> ()
  | exception e -> report src ("wrong exception: " ^ Printexc.to_string e)
  | _ -> report src "expected syntax error, parsed fine"
;;

(* ---------- tests ---------- *)

let arithmetic () =
  eval_ok "1 + 2 * 3" "7";
  eval_ok "(1 + 2) * 3" "9";
  eval_ok "10 - 3 - 2" "5";
  eval_ok "7 / 2" "3";
  eval_ok "7 mod 2" "1";
  eval_ok "-3 + 5" "2";
  eval_ok "- (2 + 3)" "-5";
  eval_ok "1 < 2" "true";
  eval_ok "2 <= 2" "true";
  eval_ok "3 > 4" "false";
  eval_ok "1 = 1" "true";
  eval_ok "1 <> 1" "false"
;;

let booleans () =
  eval_ok "not true or true" "true";
  eval_ok "true and false" "false";
  eval_ok "1 < 2 and 2 < 3" "true";
  eval_ok "true = false" "false"
;;

let short_circuit () =
  eval_ok "false and 1 / 0 = 0" "false";
  eval_ok "true or 1 / 0 = 0" "true";
  eval_ok "is_empty [] or hd [] = 0" "true"
;;

let functions () =
  eval_ok "(\\x -> x + 1) 1" "2";
  eval_ok "(\\x y -> x + y) 1 2" "3";
  eval_ok "(\\x -> \\y -> x - y) 5 3" "2";
  eval_ok "let inc x = x + 1 in inc 1" "2";
  eval_ok "let add x y = x + y in add 2 3" "5";
  eval_ok "let add x y = x + y in let inc = add 1 in inc 41" "42";
  eval_ok "let twice f x = f (f x) in twice (\\x -> x * 2) 3" "12";
  eval_ok "let f x = x in f" "<fun>"
;;

let scoping () =
  eval_ok "let x = 1 in let x = 2 in x" "2";
  eval_ok "let x = 1 in let f y = x + y in let x = 10 in f 1" "2";
  eval_ok "(\\x -> (\\x -> x) 2) 1" "2"
;;

let let_polymorphism () =
  eval_ok "let id x = x in id id 1" "1";
  eval_ok "let id x = x in let a = id 1 in id true" "true";
  type_ok "let id x = x in id" "a -> a";
  type_ok "let id x = x in let f = id id in f" "a -> a";
  (* no value restriction: f must be generalized although id id is an
     application *)
  type_ok "let id x = x in let f = id id in let a = f 1 in f true" "bool"
;;

let lists () =
  eval_ok "[]" "[]";
  eval_ok "[1; 2; 3]" "[1; 2; 3]";
  eval_ok "1 :: 2 :: []" "[1; 2]";
  eval_ok "1 :: [2; 3]" "[1; 2; 3]";
  eval_ok "1 + 1 :: []" "[2]";
  eval_ok "let f x = x in 1 :: f [2]" "[1; 2]";
  eval_ok "[[1]; []]" "[[1]; []]";
  eval_ok "hd [1; 2]" "1";
  eval_ok "tl [1; 2]" "[2]";
  eval_ok "rev [1; 2; 3]" "[3; 2; 1]";
  eval_ok "is_empty []" "true";
  eval_ok "is_empty [1]" "false";
  eval_ok "[1; 2] = [1; 2]" "true";
  eval_ok "[1] = [1; 2]" "false";
  eval_ok "[1] <> [2]" "true";
  (* nil/cons are AST nodes: user bindings must not break list syntax *)
  eval_ok "let nil = 5 in [1]" "[1]";
  eval_ok "let cons = 5 in 1 :: []" "[1]"
;;

let runtime_errors () =
  eval_wrong "1 / 0";
  eval_wrong "5 mod 0";
  eval_wrong "hd []";
  eval_wrong "tl []";
  eval_wrong "(\\x -> x) = (\\x -> x)"
;;

let types () =
  type_ok "1" "int";
  type_ok "true" "bool";
  type_ok "\\x -> x" "a -> a";
  type_ok "\\x -> x + 1" "int -> int";
  type_ok "\\x y -> x" "a -> b -> a";
  type_ok "\\f x -> f (f x)" "(a -> a) -> a -> a";
  type_ok "\\f g x -> f (g x)" "(a -> b) -> (c -> a) -> c -> b";
  type_ok "\\x -> x = x" "a -> bool";
  type_ok "[]" "[a]";
  type_ok "[1]" "[int]";
  type_ok "[[true]]" "[[bool]]";
  type_ok "\\x xs -> x :: xs" "a -> [a] -> [a]";
  type_ok "hd" "[a] -> a";
  type_ok "is_empty" "[a] -> bool";
  (* regression: UnOp must return a substituted type *)
  type_ok "let f x = -x in f" "int -> int";
  type_ok "let f x = not x in f" "bool -> bool"
;;

let type_errors () =
  type_err "1 + true";
  type_err "true and 1";
  type_err "1 = true";
  type_err "not 1";
  type_err "-true";
  type_err "1 2";
  type_err "y";
  type_err "\\x -> x x";
  type_err "[1; true]";
  type_err "true :: [1]";
  type_err "1 :: 2";
  type_err "hd 1";
  (* lambda-bound variables are monomorphic *)
  type_err "(\\id -> id id 1) (\\x -> x)";
  (* regression: f must be int -> int, not int -> 'a *)
  type_err "let f x = -x in not (f 1)"
;;

let syntax_errors () =
  syntax_err "let x = in 5";
  syntax_err "\\ -> 1";
  syntax_err "\\x -> y -> x";
  syntax_err "1 +";
  syntax_err "(1";
  syntax_err "1 < 2 < 3";
  syntax_err "[1; 2;]";
  syntax_err "007";
  syntax_err "12abc";
  syntax_err "1 $ 2";
  syntax_err "(* unterminated";
  syntax_err "1 *) 2"
;;

let lexing () =
  eval_ok "1 (* comment *) + 2" "3";
  eval_ok "1 (* outer (* nested *) still outer *) + 2" "3";
  eval_ok "let x_1 = 4 in x_1" "4";
  eval_ok "let letx = 1 in letx" "1";
  eval_ok "1\r\n+\t2" "3"
;;

let pair () =
  type_ok "(1, true)" "int \u{00D7} bool";
  type_ok "(1, (1, false))" "int \u{00D7} (int \u{00D7} bool)";
  type_ok "\\x -> (x, x)" "a -> a \u{00D7} a";
  type_ok "fst" "a \u{00D7} b -> a";
  type_ok "snd" "a \u{00D7} b -> b";
  type_err "(\\p -> fst p + 1) (true, 2)";
  type_err "\\x -> (\\p -> fst p + snd p) (x, true)";
  eval_ok "fst (1, 2) + snd (3, 4)" "5";
  eval_ok "(1, true) = (1, true)" "true";
  eval_ok "(1, [2]) = (1, [3])" "false";
  eval_ok "(1, 2) <> (2, 1)" "true";
  eval_wrong "(1, \\x -> x) = (1, \\x -> x)"
;;

let if_then_else () =
  type_err "if 1 then 2 else 3";
  type_err "if true then 1 else false";
  type_ok "\\c -> if c then 1 else 2" "bool -> int";
  eval_ok "if is_empty [] then 0 else hd []" "0"
;;

let recursive () =
  eval_ok
    "let rec fact n = if n = 0 then 1 else n * fact (n - 1) in fact 5"
    "120";
  eval_ok
    "let rec len xs = if is_empty xs then 0 else 1 + len (tl xs) in len [1; \
     2; 3]"
    "3";
  eval_ok
    "let rec map f xs = if is_empty xs then [] else f (hd xs) :: map f (tl \
     xs) in map (\\x -> x * 2) [1; 2]"
    "[2; 4]";
  type_ok
    "let rec map f xs = if is_empty xs then [] else f (hd xs) :: map f (tl \
     xs) in map"
    "(a -> b) -> [a] -> [b]";
  type_ok
    "let rec len xs = if is_empty xs then 0 else 1 + len (tl xs) in len"
    "[a] -> int";
  (* param shadows self *)
  eval_ok "let rec f f = f + 1 in f 1" "2";
  (* rhs not a lambda *)
  type_err "let rec x = x + 1 in x";
  (* infinite type *)
  type_err "let rec f x = f in f";
  eval_ok "let f x = x in let rec g y = f y in g 3" "3"
;;

let pattern_matching () =
  eval_ok "match [1; 2] with [] -> 0 | x :: _ -> x" "1";
  eval_ok
    "let rec len xs = match xs with [] -> 0 | _ :: t -> 1 + len t in len \
     [1; 2; 3]"
    "3";
  eval_ok "match (1, true) with (n, b) -> if b then n else 0" "1";
  eval_ok "match 3 with 0 -> false | _ -> true" "true";
  eval_ok "match [1; 2] with [a; b] -> a + b | _ -> 0" "3";
  type_ok "\\xs -> match xs with [] -> 0 | x :: _ -> x" "[int] -> int";
  type_err "match 1 with true -> 0";
  type_err "match [1] with [] -> 0 | x :: _ -> true";
  type_err "match (1, 2) with (x, x) -> x";
  eval_wrong "match [] with x :: _ -> x"
;;

let type_constructors () =
  eval_ok
    "type option a = None | Some a in match Some 1 with None -> 0 | Some x \
     -> x"
    "1";
  eval_ok
    "type tree a = Leaf | Node (tree a) a (tree a) in\n\
    \         let rec size t = match t with Leaf -> 0 | Node l _ r -> size \
     l + 1 + size r\n\
    \         in size (Node (Node Leaf 1 Leaf) 2 Leaf)"
    "2";
  type_ok "type option a = None | Some a in Some" "a -> option a";
  type_ok
    "type option a = None | Some a in \\o -> match o with None -> 0 | Some \
     x -> x"
    "option int -> int";
  eval_ok "type c = R | G in R = R" "true";
  type_err "type option a = None | Some a in match Some 1 with Some -> 0";
  type_err "type t = A in type t = B in A";
  type_err "type t = A b in A";
  type_err "Foo"
;;

let library () =
  type_ok "map" "(a -> b) -> [a] -> [b]";
  type_ok "filter" "(a -> bool) -> [a] -> [a]";
  type_ok "foldl" "(a -> b -> a) -> a -> [b] -> a";
  type_ok "length" "[a] -> int";
  eval_ok "map (\\x -> x * 2) [1; 2; 3]" "[2; 4; 6]";
  eval_ok "filter (\\x -> x > 1) [1; 2; 3]" "[2; 3]";
  eval_ok "foldl (\\acc x -> acc + x) 0 [1; 2; 3]" "6";
  eval_ok "length [true; false]" "2";
  (* polymorphic use *)
  eval_ok "map length [[1]; []]" "[1; 0]";
  (* library names are shadowable *)
  eval_ok "let map = 1 in map" "1";
  type_ok "rev" "[a] -> [a]";
  type_ok "tl" "[a] -> [a]";
  eval_ok "rev [1; 2; 3]" "[3; 2; 1]";
  eval_ok "fst (snd (1, (2, 3)))" "2";
  eval_ok "let hd = 5 in hd" "5"
;;

let programs () =
  let prog1 =
    {|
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
    |}
  in
  let prog2 =
    {|
      let xs = [3; 1; 4; 1; 5; 9; 2; 6] in
      let evens = filter (\x -> x mod 2 = 0) xs in
      let sum = foldl (\acc x -> acc + x) 0 (map (\x -> x * x) evens) in
      let max = foldl (\m x -> if x > m then x else m) (hd xs) (tl xs) in
      let first_even = if is_empty evens then 0 else hd evens in
      let squares = map (\x -> (x, x * x)) (rev evens) in
      (map fst squares, [sum; max; first_even; length xs])
    |}
  in
  eval_ok prog1 "(5, [1; 2; 5; 8; 9])";
  type_ok prog1 "int \u{00D7} [int]";
  eval_ok prog2 "([6; 2; 4], [56; 9; 4; 8])";
  type_ok prog2 "[int] \u{00D7} [int]"
;;

let () =
  builtins_consistent ();
  arithmetic ();
  booleans ();
  short_circuit ();
  functions ();
  scoping ();
  let_polymorphism ();
  lists ();
  runtime_errors ();
  types ();
  type_errors ();
  syntax_errors ();
  lexing ();
  pair ();
  if_then_else ();
  recursive ();
  pattern_matching ();
  type_constructors ();
  library ();
  programs ();
  Printf.printf "%d/%d passed\n" (!total - !failures) !total;
  if !failures > 0 then exit 1
;;
