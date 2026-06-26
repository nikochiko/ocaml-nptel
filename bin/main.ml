open Ocaml_nptel

let lec2_list_monad () =
  let open Module_8.ListM in

  let l = Link (1, Link (2, Link (3, End))) in
  print_endline "Case 1.1: map (fun x -> x + 2) [1; 2; 3]";
  let l' = map (fun x -> x + 2) l in
  print_endline "Output:\t\t\tExpected: [3; 4; 5]";
  print l' string_of_int;
  print_endline "\n";

  print_endline "Case 1.2: map (fun x -> x + 2) [1; 2; 3] (with let+ notation)";
  let l' = let+ x = l in x + 2 in
  print_endline "Output:\t\t\tExpected: [3; 4; 5]";
  print l' string_of_int;
  print_endline "\n";

  let l = Link (1, Link (10, Link (20, Link (30, Link (50, Link (100, Link (200, Link (1000, End)))))))) in
  print_endline "Case 2: filter small (<=100)";
  let l' =
    let* x = l in
    if x <= 100 then return x else End
  in
  print_endline "Output:\t\t\tExpected: [1; 10; 20; 30; 50; 100]";
  print l' string_of_int;
  print_endline "\n"

let lec3_state_monad_gensym () =
  let open Module_8.IntState in

  let gensym prefix : string t =
    let* n = get in
    let* () = set (n + 1) in
    return (prefix ^ "_" ^ string_of_int n)
  in
  let program =
    let* a = gensym "x" in 
    let* b = gensym "x" in
    let* c = gensym "y" in
    return (a, b, c)
  in
  let ((sym1, sym2, sym3), i) = run program 1 in
  print_endline "Case 1: Gensym:\t\t\tExpected: (x_1, x_2, y_3), 4";
  Printf.printf "Symbols: (%S, %S, %S), counter: %i\n" sym1 sym2 sym3 i;
  print_endline "\n"

let lec3_state_monad () =
  lec3_state_monad_gensym ();
  ()

let () =
  lec2_list_monad ();
  lec3_state_monad ();
  ()
