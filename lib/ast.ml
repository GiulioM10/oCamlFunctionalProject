type expr =
  | Num of int
  | Var of string
  | Sum of expr * expr
  | Sub of expr * expr
  | Mul of expr * expr
  | Div of expr * expr

type instruction =
  | Assignment of string * expr
  | Expression of expr


