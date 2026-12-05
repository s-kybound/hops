type 'el t =
  | (::) of 'el * 'el list

let hd (x :: _)  = x
let tl (_ :: xs) = xs

let to_list (x :: xs) = List.(x :: xs)
let of_list_opt = function
  | []      -> None
  | x :: xs -> Some (x :: xs)

let map f (x :: xs) = f x :: List.map f xs

(* option.get is fine here, None branch is impossible *)
let rev xs = Option.get (of_list_opt (List.rev (to_list xs)))

let fold_left  f init xs = List.fold_left  f init (to_list xs)
let fold_right f init xs = List.fold_right f init (to_list xs)

let fold1 f (x :: xs) = List.fold_left f x xs
