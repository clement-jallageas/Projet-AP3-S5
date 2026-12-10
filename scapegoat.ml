(* Type abstrait pour représenter un arbre scapegoat *)
type 'a t_scapegoat = {
  alpha : float;
  tree : 'a Bst.t_bst;
  size : int;
  max_size : int;
}

(* Constructeur d'un arbre vide *)
let sg_empty (alpha : float) : 'a t_scapegoat =
  if alpha <= 0.5 || alpha >= 1.0 then
    failwith "0.5 < alpha < 1"
  else
    {alpha = alpha; tree = Bst.Empty; size = 0; max_size = 0}
;;