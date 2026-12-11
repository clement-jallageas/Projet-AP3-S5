let () =
  Random.self_init ();
  for _ = 1 to 100 do
    let t = ref Bst.Empty in
    for _ = 1 to 50 do
      t := Bst.bst_insert !t (Random.int 1000)
    done;
    assert (Rebuild.flatten_iter !t = Rebuild.flatten_acc !t [])
  done;
  print_endline "Tests flatten_iter vs flatten_acc : OK"
;;

(* Exos 10 *)
let () =
  let alpha = 0.6 in
  let valeurs = [10; 20; 30; 40; 50; 60; 70; 80] in
  let sg = ref (Scapegoat.sg_empty alpha) in
  print_endline "Tests Exo 10";
  List.iter
    (fun x ->
      sg := Scapegoat.sg_insert !sg x;
      let tree = Scapegoat.sg_tree !sg in
      let n = Scapegoat.sg_size !sg in
      let h = Bst.bst_height tree in
      let h_max = Scapegoat.h_alpha alpha n + 1 in
      print_endline ("Ajout " ^ string_of_int x ^ " -> n=" ^ string_of_int n ^ ", h=" ^ string_of_int h ^ " (max=" ^ string_of_int h_max ^ ")" ^ " | arbre : " ^ Bst.bst_to_string string_of_int tree);
      assert (Bst.bst_valid tree);
      assert (Bst.bst_size tree = n);
      assert (h <= h_max))
    valeurs;
  print_endline "Tests OK"
;;

let verif_invariants (sg : 'a Scapegoat.t_scapegoat) : unit =
  let tree = Scapegoat.sg_tree sg in
  let n = Scapegoat.sg_size sg in
  let m = Scapegoat.sg_max_size sg in
  let alpha = Scapegoat.sg_alpha sg in
  assert (Bst.bst_valid tree);
  assert (Bst.bst_size tree = n);
  assert (n <= m);
  assert (float_of_int n >= alpha *. float_of_int m);
  if n >= 1 then
    assert (Bst.bst_height tree <= Scapegoat.h_alpha alpha n + 1)
;;

(* Exo 14 *)
let () =
  let alpha = 0.6 in
  let ajouts_initiaux = [10; 20; 30; 40; 50; 60; 70; 80] in
  let suppressions = [10; 80; 20; 70] in
  let ajouts_suivants = [25; 35] in
  let sg = ref (Scapegoat.sg_empty alpha) in

  (* arbre de depart *)
  List.iter
    (fun x ->
      sg := Scapegoat.sg_insert !sg x;
      verif_invariants !sg)
    ajouts_initiaux;

  print_endline "tests sur exo 12";
  print_endline
    ("Arbre initial (fin Q8) -> size=" ^ string_of_int (Scapegoat.sg_size !sg) ^ ", max_size=" ^ string_of_int (Scapegoat.sg_max_size !sg) ^ " | arbre : " ^ Bst.bst_to_string string_of_int (Scapegoat.sg_tree !sg));

  (* suppression de 10, 80, 20, 70 *)
  List.iter
    (fun x ->
      sg := Scapegoat.sg_delete !sg x;
      verif_invariants !sg;
      let tree = Scapegoat.sg_tree !sg in
      let n = Scapegoat.sg_size !sg in
      let m = Scapegoat.sg_max_size !sg in
      print_endline
        ("Suppression " ^ string_of_int x ^ " -> size=" ^ string_of_int n ^ ", max_size=" ^ string_of_int m ^ " | arbre : " ^ Bst.bst_to_string string_of_int tree))
    suppressions;

  (* ajout 25, 35 *)
  List.iter
    (fun x ->
      sg := Scapegoat.sg_insert !sg x;
      verif_invariants !sg;
      let tree = Scapegoat.sg_tree !sg in
      let n = Scapegoat.sg_size !sg in
      let m = Scapegoat.sg_max_size !sg in
      print_endline
        ("Ajout " ^ string_of_int x ^ " -> size=" ^ string_of_int n ^ ", max_size=" ^ string_of_int m ^ " | arbre : " ^ Bst.bst_to_string string_of_int tree))
    ajouts_suivants;

  print_endline "tests OK"
;;

(* Exo 16 *)
(* Vérifie la borne de hauteur après chaque opération et bst_valid toutes les 100 opérations *)
let verif_operation (sg : 'a Scapegoat.t_scapegoat) (num_op : int) (max_diff : int ref) : unit =
  let tree = Scapegoat.sg_tree sg in
  let n = Scapegoat.sg_size sg in
  let alpha = Scapegoat.sg_alpha sg in
  if n >= 1 then begin
    let h = Bst.bst_height tree in
    let ha = Scapegoat.h_alpha alpha n in
    assert (h <= ha + 1);
    if h - ha > !max_diff then
      max_diff := h - ha
  end;
  if num_op mod 100 = 0 then
    assert (Bst.bst_valid tree)
;;

(* 5 suites aléatoires de 10 000 opérations *)
let exp_aleatoire (alpha : float) : int * int =
  Rebuild.nb_rebuild := 0;
  let max_diff = ref min_int in
  for _ = 1 to 5 do
    let sg = ref (Scapegoat.sg_empty alpha) in
    for op = 1 to 10000 do
      let v = Random.int 5000 in
      if Random.bool () then
        sg := Scapegoat.sg_insert !sg v
      else
        sg := Scapegoat.sg_delete !sg v;
      verif_operation !sg op max_diff
    done
  done;
  (!max_diff, !Rebuild.nb_rebuild)
;;

(* ajouts 1 a 10000 puis suppressions 10000 a 1 *)
let exp_croissant_suppr_croissant (alpha : float) : int * int =
  Rebuild.nb_rebuild := 0;
  let max_diff = ref min_int in
  let sg = ref (Scapegoat.sg_empty alpha) in
  let num_op = ref 0 in
  for i = 1 to 10000 do
    sg := Scapegoat.sg_insert !sg i;
    num_op := !num_op + 1;
    verif_operation !sg !num_op max_diff
  done;
  for i = 1 to 10000 do
    sg := Scapegoat.sg_delete !sg i;
    num_op := !num_op + 1;
    verif_operation !sg !num_op max_diff
  done;
  (!max_diff, !Rebuild.nb_rebuild)
;;

(* ajouts 1 a 10000 puis suppressions 10000 a 1 en inverse*)
let exp_croissant_suppr_decroissant (alpha : float) : int * int =
  Rebuild.nb_rebuild := 0;
  let max_diff = ref min_int in
  let sg = ref (Scapegoat.sg_empty alpha) in
  let num_op = ref 0 in
  for i = 1 to 10000 do
    sg := Scapegoat.sg_insert !sg i;
    num_op := !num_op + 1;
    verif_operation !sg !num_op max_diff
  done;
  for i = 10000 downto 1 do
    sg := Scapegoat.sg_delete !sg i;
    num_op := !num_op + 1;
    verif_operation !sg !num_op max_diff
  done;
  (!max_diff, !Rebuild.nb_rebuild)
;;

(* Exécution des tests pour alpha = 0.55, 0.7, 0.9 et 0.99 *)
let () =
  Random.self_init ();
  let alphas = [0.55; 0.7; 0.9; 0.99] in
  print_endline "";
  print_endline "test verif theoreme";
  List.iter
    (fun alpha ->
      let (diff1, reb1) = exp_aleatoire alpha in
      let (diff2a, reb2a) = exp_croissant_suppr_croissant alpha in
      let (diff2b, reb2b) = exp_croissant_suppr_decroissant alpha in
      print_endline ("alpha = " ^ string_of_float alpha);
      print_endline ("1. Aleatoire (5 x 10 000 ops)      -> max(h - h_alpha) = " ^ string_of_int diff1 ^ " | reconstructions = " ^ string_of_int reb1);
      print_endline ("2a. Croissant + suppr. croissant   -> max(h - h_alpha) = " ^ string_of_int diff2a ^ " | reconstructions = " ^ string_of_int reb2a);
      print_endline ("2b. Croissant + suppr. decroissant -> max(h - h_alpha) = " ^ string_of_int diff2b ^ " | reconstructions = " ^ string_of_int reb2b))
    alphas;
  print_endline "Tests Question 16 : OK"
;;


(* TEsts Exo 17 *)
let () =
  Random.self_init ();
  let alphas = [0.55; 0.6; 0.75; 0.9] in
  let nb_suites = 1000 in
  let nb_ajouts = 50 in
  print_endline "";
  print_endline "tests exo 17";
  List.iter
    (fun alpha ->
      for _ = 1 to nb_suites do
        let sg_rec = ref (Scapegoat.sg_empty alpha) in
        let sg_it = ref (Scapegoat.sg_empty alpha) in
        for _ = 1 to nb_ajouts do
          let v = Random.int 40 in
          sg_rec := Scapegoat.sg_insert !sg_rec v;
          sg_it := Scapegoat.sg_insert_iter !sg_it v;
          assert (!sg_rec = !sg_it)
        done
      done;
      print_endline ("alpha = " ^ string_of_float alpha ^ " (" ^ string_of_int nb_suites ^ " suites de " ^ string_of_int nb_ajouts ^ " ajouts) : OK"))
    alphas;
  print_endline "Tests OK"
;;