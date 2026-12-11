open Utils
open Evaluator

type interpreter_error =
  | Parsing_error of Primitives.parse_error
  | Evaluation_error of eval_error

type intepreted_instruction =
  | Successful_evaluation of int
  | Successful_assignment of string * int

let evaluate_expr_mapping_errors context expression =
  Result.map_error
    (fun error -> Evaluation_error error)
    (eval_safe context expression)

let interpret line context =
  let* parsed_instruction =
    Result.map_error
      (fun error -> Parsing_error error)
      (Parser.parse_instruction line)
  in
  match parsed_instruction with
  | Ast.Assignment (variable, expression) ->
      let* expression_value = evaluate_expr_mapping_errors context expression in
      Ok
        ( (variable, expression_value) :: context,
          Successful_assignment (variable, expression_value) )
  | Ast.Expression expression ->
      let* expr_evaluation = evaluate_expr_mapping_errors context expression in
      Ok (context, Successful_evaluation expr_evaluation)
