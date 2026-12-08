let () =
  let seed =
    if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1)
    else (
      Random.self_init ();
      Random.int 1_000_000)
  in
  Server_lib.Server.run ~static_dir:"public" seed
