(* Type abstrait pour représenter un arbre scapegoat *)
type 'a t_scapegoat = {
  alpha : float;
  tree : 'a Bst.t_bst;
  size : int;
  max_size : int;
}