type 'a t_bst =
  | Empty
  | Node of 'a * 'a t_bst * 'a t_bst
;;

(* Taille de l'arbre : nombre de nœuds *)
let rec bst_size(t : 'a t_bst) : int =
  match t with
  | Empty -> 0
  | Node (_, g, d) -> 1 + bst_size(g) + bst_size(d)
;;

(* Hauteur de l'arbre : -1 pour l'arbre vide, 0 pour une feuille *)
let rec bst_height(t : 'a t_bst) : int =
  match t with
  | Empty -> -1
  | Node (_, g, d) -> 1 + max (bst_height(g)) (bst_height(d))
;;

(* Recherche d'un élément x dans l'ABR t *)
let rec bst_search (t : 'a t_bst) (x : 'a) : bool =
  match t with
  | Empty -> false
  | Node (v, g, d) ->
      if x = v then true
      else if x < v then bst_search g x
      else bst_search d x
;;

(* Insertion aux feuilles d'un élément x dans l'ABR t *)
let rec bst_insert (t : 'a t_bst) (x : 'a) : 'a t_bst =
  match t with
  | Empty -> Node (x, Empty, Empty)
  | Node (v, g, d) ->
      if x = v then t
      else if x < v then Node (v, bst_insert g x, d)
      else Node (v, g, bst_insert d x)
;;

(* Fonction auxiliaire : renvoie le minimum d'un ABR non vide. Complexite : O(h)*)
let rec bst_min(t : 'a t_bst) : 'a =
  match t with
  | Empty -> failwith "bst_min : arbre vide"
  | Node (v, Empty, _) -> v
  | Node (_, g, _) -> bst_min(g)
;;

(* Fonction auxiliaire : supprime le minimum d'un ABR non vide. Complexite : O(h)*)
let rec bst_del_min(t : 'a t_bst) : 'a t_bst =
  match t with
  | Empty -> failwith "bst_del_min : arbre vide"
  | Node (_, Empty, d) -> d
  | Node (v, g, d) -> Node (v, bst_del_min(g), d)
;;

(* Suppression d'un élément x dans l'ABR t *)
let rec bst_delete (t : 'a t_bst) (x : 'a) : 'a t_bst =
  match t with
  | Empty -> Empty
  | Node (v, g, d) ->
      if x < v then Node (v, bst_delete g x, d)
      else if x > v then Node (v, g, bst_delete d x)
      else
        match (g, d) with
        | (Empty, Empty) -> Empty
        | (_, Empty) -> g
        | (Empty, _) -> d
        | (_, _) ->
            let m : 'a = bst_min(d)
            in 
            Node (m, g, bst_del_min(d))
;;

(* Vérification qu'un arbre binaire est bien un ABR *)
let bst_valid(t : 'a t_bst) : bool =
  (* Fonction auxiliaire : parcours infixe avec accumulateur *)
  let rec infix(arb, acc : 'a t_bst * 'a list) : 'a list =
    match arb with
    | Empty -> acc
    | Node (v, g, d) -> infix(g, v :: infix(d, acc))
  in
  (* Fonction auxiliaire : teste la croissance *)
  let rec is_increasing(l : 'a list) : bool =
    match l with
    | [] -> true
    | [_] -> true
    | x :: y :: tl -> (x < y) && is_increasing(y :: tl)
  in
  is_increasing(infix(t, []))
;;


(* Conversion en chaîne parenthésée *)
let rec bst_to_string (f : 'a -> string) (t : 'a t_bst) : string =
  match t with
  | Empty -> "."
  | Node (v, Empty, Empty) -> f(v)
  | Node (v, g, d) ->
      "(" ^ bst_to_string f g ^ " " ^ f(v) ^ " " ^ bst_to_string f d ^ ")"
;;