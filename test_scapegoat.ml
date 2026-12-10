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