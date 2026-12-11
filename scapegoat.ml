(* Type abstrait pour représenter un arbre scapegoat *)
type 'a t_scapegoat = {
  alpha : float;        (* le paramètre alpha, fixe avec 1/2 < alpha < 1 *)
  tree : 'a Bst.t_bst;  (* l'arbre binaire de recherche *)
  size : int;           (* nombre de nœuds de tree *)
  max_size : int;       (* maximum atteint par size depuis la dernière reconstruction totale *)
}

(* Constructeur d'un arbre vide : O(n) *)
let sg_empty (alpha : float) : 'a t_scapegoat =
  if alpha <= 0.5 || alpha >= 1.0 then
    failwith "0.5 < alpha < 1"
  else
    {alpha = alpha; tree = Bst.Empty; size = 0; max_size = 0}
;;

(* Differents accesseurs *)
let sg_alpha (t : 'a t_scapegoat) : float = t.alpha ;; 

let sg_tree (t : 'a t_scapegoat) : 'a Bst.t_bst = t.tree ;; 

let sg_size (t : 'a t_scapegoat) : int = t.size ;; 

let sg_max_size (t : 'a t_scapegoat) : int = t.max_size ;;

(* Recherche d'un élement dans l'arbre (utilise la fonction de bst) *)
let sg_search (t : 'a t_scapegoat) (x : 'a) : bool =
  Bst.bst_search t.tree x
;;

(* Calcule la partie entière de log(1/alpha)(n) pour n >= 1 *)
let h_alpha (alpha : float) (n : int) : int =
  if n < 1 || alpha <= 0.5 || alpha >= 1.0 then
    failwith "arguments invalides"
  else
    int_of_float (log (float_of_int n) /. log (1.0 /. alpha))
;;

(* Teste si une reconstruction totale est nécessaire après une suppression *)
let needs_rebuild (alpha : float) (size : int) (max_size : int) : bool =
  float_of_int size < alpha *. float_of_int max_size
;;

(* Suppression d'un élément x dans l'arbre scapegoat t *)
let sg_delete (t : 'a t_scapegoat) (x : 'a) : 'a t_scapegoat =
  if not (Bst.bst_search t.tree x) then t
  else
    let new_tree = Bst.bst_delete t.tree x in
    let n = t.size - 1 in
    if needs_rebuild t.alpha n t.max_size then { alpha = t.alpha; tree = Rebuild.rebuild new_tree; size = n; max_size = n }
    else { alpha = t.alpha; tree = new_tree; size = n; max_size = t.max_size }
;;