open Primitives
open Interpreter

let rec eval_error_to_string_w_level level error =
  match error with
  | Evaluator.Division_by_zero -> "Divisor evaluated to zero!"
  | Unbound_variable name ->
      "No variable named " ^ name ^ " found in evaluation context!"
  | Operation_failed (op_name, cause) ->
      op_name ^ " failed!\n"
      ^ String.make (2 * level) ' '
      ^ "|_Caused by: "
      ^ eval_error_to_string_w_level (level + 1) cause

let eval_error_to_string = eval_error_to_string_w_level 0

let token_to_string token =
  match token with
  | Int value -> Int.to_string value
  | Primitives.Var name -> name
  | Plus -> "+"
  | Minus -> "-"
  | Times -> "*"
  | Divide -> "/"
  | Left_paren -> "("
  | Right_paren -> ")"
  | Equals -> "="

let in_quotes message = "'" ^ message ^ "'"

let parse_error_to_string error =
  match error with
  | Unexpected_end -> "Expression ended unexpectedly!"
  | Unmatched_parenthesis -> "Expression contains unmatched parenthesis!"
  | Unexpected_symbol symbol ->
      "Found unrecognizable symbol: " ^ in_quotes symbol ^ "!"
  | Invalid_number num_str ->
      "Could not convert number " ^ in_quotes num_str ^ " to valid Int!"
  | Unexpected_token token ->
      "Encountered token "
      ^ in_quotes (token_to_string token)
      ^ " in unexpected location!"
  | Unparsable_expression token ->
      "Parser could not group expression correctly: "
      ^ in_quotes (token_to_string token)
      ^ " could not be grouped in atom, term or expression!"

let interpreter_error_to_string error =
  match error with
  | Evaluation_error eval_err -> eval_error_to_string eval_err
  | Parsing_error parse_err -> parse_error_to_string parse_err
