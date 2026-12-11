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