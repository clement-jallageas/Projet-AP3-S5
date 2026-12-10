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

(* Descend le long du bord droit de [t] en empilant les sous-arbres non vides rencontrés *)
let right_path (t : 'a Bst.t_bst) (p : 'a Bst.t_bst list) : 'a Bst.t_bst list =
  let a = ref t in
  let p1 = ref p in
  while !a <> Bst.Empty do
    p1 := !a :: !p1;
    match !a with
    | Bst.Empty -> ()
    | Bst.Node (_, _, d) -> a := d
  done;
  !p1
;;

let flatten_iter (t : 'a Bst.t_bst) : 'a list =
  let acc = ref [] in
  let p = ref (right_path t []) in
  while !p <> [] do
    match !p with
    | [] -> ()
    | Bst.Empty :: tl -> p := tl
    | Bst.Node (v, g, _) :: tl ->
        acc := v :: !acc;
        p := right_path g tl
  done;
  !acc
;;