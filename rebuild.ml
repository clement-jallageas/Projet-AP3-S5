(* Parcours infixe : O(n^2) dans le pire cas *)
let rec flatten(t : 'a t_bst) : 'a list =
  match t with
  | Empty -> []
  | Node (v, g, d) -> flatten g @ [v] @ flatten d
;;

(* Parcours infixe linéaire avec accumulateur : O(n)*)
let rec flatten_acc (t : 'a t_bst) (acc : 'a list) : 'a list =
  match t with
  | Empty -> acc
  | Node (v, g, d) -> flatten_acc g (v :: flatten_acc d acc)
;;

