open Utils
open Ast
open Primitives

let apply_item_operator base_expr_ast tokens parse_sub_item parse_item_tail
    operator_constructor =
  let* second_operand, unparsed_tokens = parse_sub_item tokens in
  parse_item_tail
    (operator_constructor base_expr_ast second_operand)
    unparsed_tokens

let parse_item parse_sub_item parse_item_tail token_list =
  let* first_operand, other_tokens = parse_sub_item token_list in
  match other_tokens with
  | [] -> Ok (first_operand, other_tokens)
  | _ -> parse_item_tail first_operand other_tokens

let rec parse_item_tail parse_sub_item process_item_operator base_expr_ast
    tokens =
  match tokens with
  | [] -> Ok (base_expr_ast, tokens)
  | next_token :: remaining ->
      let update_with_operator =
        apply_item_operator base_expr_ast remaining parse_sub_item
          (parse_item_tail parse_sub_item process_item_operator)
      in
      let process_to_this_ast = process_item_operator base_expr_ast tokens in
      process_to_this_ast next_token update_with_operator

let process_expr_operator base_expr_ast tokens token updater =
  match token with
  | Plus -> updater (fun a b -> Sum (a, b))
  | Minus -> updater (fun a b -> Sub (a, b))
  | Right_paren -> Ok (base_expr_ast, tokens)
  | _ -> Error (Unexpected_token token)

let process_term_operator base_expr_ast tokens token updater =
  match token with
  | Times -> updater (fun a b -> Mul (a, b))
  | Divide -> updater (fun a b -> Div (a, b))
  | Right_paren -> Ok (base_expr_ast, tokens)
  | Plus -> Ok (base_expr_ast, tokens)
  | Minus -> Ok (base_expr_ast, tokens)
  | _ -> Error (Unexpected_token token)

let rec parse_atom tokens =
  match tokens with
  | [] -> Error Unexpected_end
  | this_token :: remaining_tokens -> (
      match this_token with
      | Int value -> Ok (Num value, remaining_tokens)
      | Primitives.Var name -> Ok (Ast.Var name, remaining_tokens)
      | Left_paren -> (
          let* parsed_expression, left = parse_expr remaining_tokens in
          match left with
          | [] -> Error Unmatched_parenthesis
          | token :: yet_to_be_parsed -> (
              match token with
              | Right_paren -> Ok (parsed_expression, yet_to_be_parsed)
              | _ -> Error Unmatched_parenthesis))
      | _ -> Error (Unexpected_token this_token))

and parse_expr_tail base_expr_ast tokens =
  parse_item_tail parse_term process_expr_operator base_expr_ast tokens

and parse_term_tail base_expr_ast tokens =
  parse_item_tail parse_atom process_term_operator base_expr_ast tokens

and parse_term token_list = parse_item parse_atom parse_term_tail token_list
and parse_expr token_list = parse_item parse_term parse_expr_tail token_list

let parse_complete_expr tokens =
  let* parsed_expression, remaining_tokens = parse_expr tokens in
  match remaining_tokens with
  | [] -> Ok parsed_expression
  | next :: _ -> (
      match next with
      | Right_paren -> Error Unmatched_parenthesis
      | _ -> Error (Unparsable_expression next))

let parse_assignment first_token expression_tokens =
  match first_token with
  | Var name ->
      let* parsed_expression = parse_complete_expr expression_tokens in
      Ok (Assignment (name, parsed_expression))
  | _ -> Error (Unexpected_token first_token)

let parse_instruction source =
  let characters = List.of_seq (String.to_seq source) in
  let* tokens = Lexer.tokenize characters in
  match tokens with
  | [] -> Error Unexpected_end
  | first :: second :: rest when second = Equals -> parse_assignment first rest
  | _ ->
      let* parsed_expression = parse_complete_expr tokens in
      Ok (Expression parsed_expression)
