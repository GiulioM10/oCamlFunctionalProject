open Utils
open Ast

type env = (string * int) list

type eval_error =
  | Division_by_zero
  | Unbound_variable of string
  | Operation_failed of string * eval_error

type binary_operator = {
  apply : int -> int -> (int, eval_error) result;
  name : string;
}

let lookup_safe env name =
  match List.assoc_opt name env with
  | None -> Error (Unbound_variable name)
  | Some value -> Ok value

let update_context_with_operator_failure binary_operator_name error_context =
  Operation_failed (binary_operator_name, error_context)

let map_evaluation_error binary_operator_name value =
  Result.map_error
    (update_context_with_operator_failure binary_operator_name)
    value

let apply_safe left_operand right_operand binary_operator =
  let operator_result =
    (* numerical computation of the restult *)
    let* left_value = left_operand in
    let* right_value = right_operand in
    binary_operator.apply left_value right_value
  in
  map_evaluation_error binary_operator.name
    operator_result (* Update error context if necessary *)

let sum_operator =
  { apply = (fun first second -> Ok (first + second)); name = "Sum" }

let sub_operator =
  { apply = (fun first second -> Ok (first - second)); name = "Sub" }

let mul_operator =
  { apply = (fun first second -> Ok (first * second)); name = "Mul" }

let safe_division dividend divisor =
  if divisor = 0 then Error Division_by_zero else Ok (dividend / divisor)

let div_operator =
  { apply = (fun first second -> safe_division first second); name = "Div" }

let rec eval_safe env expression =
  match expression with
  | Num value -> Ok value
  | Ast.Var name -> lookup_safe env name
  | Sum (left, right) ->
      apply_safe (eval_safe env left) (eval_safe env right) sum_operator
  | Sub (left, right) ->
      apply_safe (eval_safe env left) (eval_safe env right) sub_operator
  | Mul (left, right) ->
      apply_safe (eval_safe env left) (eval_safe env right) mul_operator
  | Div (left, right) ->
      apply_safe (eval_safe env left) (eval_safe env right) div_operator
