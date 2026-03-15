(* OCaml 模式匹配演示 *)

(* 基本匹配 *)
let rec fib n =
  match n with
  | 0 -> 0
  | 1 -> 1
  | n -> fib (n - 1) + fib (n - 2)

(* 列表模式匹配 *)
let rec sum_list lst =
  match lst with
  | [] -> 0
  | x :: xs -> x + sum_list xs

(* 元组匹配 *)
let describe_point (x, y) =
  match x, y with
  | 0, 0 -> "Origin"
  | 0, _ -> "On Y axis"
  | _, 0 -> "On X axis"
  | _ -> "In quadrant"

(* 选项类型匹配 *)
let safe_divide a b =
  match b with
  | 0 -> None
  | _ -> Some (a / b)

(* 类型匹配 *)
type shape =
  | Circle of float
  | Rectangle of float * float

let area shape =
  match shape with
  | Circle r -> 3.14159 *. r *. r
  | Rectangle (w, h) -> w *. h

(* 主程序 *)
let () =
  print_endline ("Fibonacci 10: " ^ string_of_int (fib 10));
  print_endline ("Sum [1,2,3,4,5]: " ^ string_of_int (sum_list [1;2;3;4;5]));
  print_endline ("Point (0,5): " ^ describe_point (0, 5));
  print_endline ("Point (3,4): " ^ describe_point (3, 4));

  (match safe_divide 10 2 with
   | Some v -> print_endline ("10/2 = " ^ string_of_int v)
   | None -> print_endline "Error");

  let c = Circle 2.0 in
  print_endline ("Circle area: " ^ string_of_float (area c))
