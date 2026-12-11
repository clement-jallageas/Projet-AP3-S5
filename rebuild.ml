let nb_rebuild : int ref = ref 0
let nb_rebuilt_nodes : int ref = ref 0

(* Parcours infixe : O(n^2) dans le pire cas *)
let rec flatten (t : 'a Bst.t_bst) : 'a list =
  match t with
  | Bst.Empty -> []
  | Bst.Node (v, g, d) -> flatten g @ [v] @ flatten d
;;

(* Parcours infixe linéaire avec accumulateur : O(n) *)
let rec flatten_acc (t : 'a Bst.t_bst) (acc : 'a list) : 'a list =
  match t with
  | Bst.Empty -> acc
  | Bst.Node (v, g, d) -> flatten_acc g (v :: flatten_acc d acc)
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

(* Parcours infixe itératif *)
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

(* Construction d'un arbre h-équilibré à partir des n premiers éléments de l : O(n) *)
let rec build (n : int) (l : 'a list) : 'a Bst.t_bst * 'a list =
  if n = 0 then (Bst.Empty, l)
  else
    let ng = (n - 1) / 2 in
    let nd = n - 1 - ng in
    let (g, l1) = build ng l in
    match l1 with
    | [] -> failwith "build : liste trop courte"
    | v :: l2 ->
        let (d, rest) = build nd l2 in
        (Bst.Node (v, g, d), rest)
;;

(* Reconstruction d'un arbre h-équilibré contenant les mêmes valeurs que t : O(n) *)
let rebuild (t : 'a Bst.t_bst) : 'a Bst.t_bst =
  let l = flatten_acc t [] in
  let n = Bst.bst_size t in
  nb_rebuild := !nb_rebuild + 1;
  nb_rebuilt_nodes := !nb_rebuilt_nodes + n;
  fst (build n l)
;;