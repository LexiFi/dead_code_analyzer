(* recursion_lib.ml *)

let rec unused_recursive n =
  if n <= 0 then 0 else unused_recursive (n - 1)

let rec factorial n =
  if n <= 1 then 1 else n * factorial (n - 1)
