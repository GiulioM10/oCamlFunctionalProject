open Interpreter_lib

let eval_message env line = snd (Repl.evaluate_line env line)

let test_sum () =
  Alcotest.(check string) "somma semplice" "7" (eval_message [] "3 + 4")

(* let test_unbound_var_leaves_bound_var_intact () =
  Alcotest.(check List) "bound_intact" () ()
 *)
 
let () =
  Alcotest.run "gm_lang"
    [ ("evaluate_line", [ Alcotest.test_case "somma" `Quick test_sum ]) ]
