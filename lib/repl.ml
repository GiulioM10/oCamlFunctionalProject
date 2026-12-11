let evaluate_line context line =
  let interpreted = Interpreter.interpret line context in
  match interpreted with
  | Ok (updated_context, interpreter_result) -> (
      match interpreter_result with
      | Successful_evaluation value -> (updated_context, string_of_int value)
      | Successful_assignment (var_name, value) ->
          (updated_context, var_name ^ " = " ^ string_of_int value))
  | Error error -> (context, Messages.interpreter_error_to_string error)

let trim_string_option string_opt =
  Option.map (fun string_ -> String.trim string_) string_opt

let rec repl_loop env =
  Printf.printf "> %!";
  let line = trim_string_option (In_channel.input_line stdin) in
  match line with
  | Some user_expr when user_expr = "quit" -> print_endline "Quitting REPL..."
  | Some user_expr when user_expr = "" -> repl_loop env
  | Some user_expr ->
      let new_env, message = evaluate_line env user_expr in
      print_endline message;
      repl_loop new_env
  | None -> print_endline "\nQuitting REPL..."
