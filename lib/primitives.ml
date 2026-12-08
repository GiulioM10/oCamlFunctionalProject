type token =
  | Int of int
  | Var of string
  | Plus
  | Minus
  | Times
  | Divide
  | Left_paren
  | Right_paren
  | Equals

type parse_error =
  | Unexpected_token of token
  | Unexpected_symbol of string
  | Unexpected_end
  | Invalid_number of string
  | Unmatched_parenthesis
  | Unparsable_expression of token
