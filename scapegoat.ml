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

(* Type pour le retour d'insertion *)
type 'a ins_result =
  | Done of 'a Bst.t_bst (* insertion terminee *)
  | Too_deep of 'a Bst.t_bst * int (* nouveau noeud trop profond *)
;;

(* Insertion récursive avec reconstruction et scapegoat *)
let rec ins_aux (alpha : float) (limit : int) (x : 'a) (t : 'a Bst.t_bst) (depth : int) : 'a ins_result =
  match t with
  | Bst.Empty ->
      let feuille = Bst.Node (x, Bst.Empty, Bst.Empty)
      in
      if depth > limit then Too_deep (feuille, 1)
      else Done feuille
  | Bst.Node (v, g, d) ->
      if x = v then Done t
      else if x < v then
        match ins_aux alpha limit x g (depth + 1) with
        | Done gg -> Done (Bst.Node (v, gg, d))
        | Too_deep (gg, sg) ->
            let sd = Bst.bst_size d 
            in
            let s = sg + sd + 1 
            in
            if float_of_int sg > alpha *. float_of_int s then
              Done (Rebuild.rebuild (Bst.Node (v, gg, d)))
            else
              Too_deep (Bst.Node (v, gg, d), s)
      else
        match ins_aux alpha limit x d (depth + 1) with
        | Done dd -> Done (Bst.Node (v, g, dd))
        | Too_deep (dd, sd) ->
            let sg = Bst.bst_size g 
            in
            let s = sg + sd + 1 
            in
            if float_of_int sd > alpha *. float_of_int s then
              Done (Rebuild.rebuild (Bst.Node (v, g, dd)))
            else
              Too_deep (Bst.Node (v, g, dd), s)
;;

(* Ajout de x dans l'arbre scapegoat t *)
let sg_insert (t : 'a t_scapegoat) (x : 'a) : 'a t_scapegoat =
  if Bst.bst_search t.tree x then t
  else
    let n = t.size + 1 in
    let limit = h_alpha t.alpha n in
    match ins_aux t.alpha limit x t.tree 0 with
    | Done new_tree ->
        {
          alpha = t.alpha;
          tree = new_tree;
          size = n;
          max_size = max t.max_size n;
        }
    | Too_deep _ ->
        failwith "aucun scapegoat"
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