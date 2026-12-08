open Utils
open Primitives

let is_digit c = c >= '0' && c <= '9'

let is_valid_variable_first_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'

let rec collect_following_chars is_valid characters =
  match characters with
  | [] -> ("", characters)
  | character :: remaining ->
      if is_valid character then
        let other_chars, characters_to_parse =
          collect_following_chars is_valid remaining
        in
        (String.make 1 character ^ other_chars, characters_to_parse)
      else ("", characters)

let read_string is_valid first following =
  let rest_of_string, to_be_parsed =
    collect_following_chars is_valid following
  in
  Ok (String.make 1 first ^ rest_of_string, to_be_parsed)

let read_number first following =
  let* complete_number_as_str, characters_to_parse =
    read_string is_digit first following
  in
  let complete_number = int_of_string_opt complete_number_as_str in
  match complete_number with
  | None -> Error (Invalid_number complete_number_as_str)
  | Some value -> Ok (Int value, characters_to_parse)

let read_var_name first following =
  let* complete_name, characters_to_parse =
    read_string
      (fun c -> is_digit c || is_valid_variable_first_char c)
      first following
  in
  Ok (Var complete_name, characters_to_parse)

let parse_valid_symbol character =
  match character with
  | '+' -> Ok Plus
  | '-' -> Ok Minus
  | '*' -> Ok Times
  | '/' -> Ok Divide
  | '(' -> Ok Left_paren
  | ')' -> Ok Right_paren
  | '=' -> Ok Equals
  | _ -> Error (Unexpected_symbol (String.make 1 character))

let tokenize_this character remaining =
  if is_digit character then read_number character remaining
  else if is_valid_variable_first_char character then
    read_var_name character remaining
  else
    let* valid_token = parse_valid_symbol character in
    Ok (valid_token, remaining)

let rec tokenize characters =
  match characters with
  | [] -> Ok []
  | character :: remaining -> (
      match character with
      | ' ' -> tokenize remaining
      | _ ->
          let* this_token, to_be_parsed = tokenize_this character remaining in
          let* following_tokens = tokenize to_be_parsed in
          Ok (this_token :: following_tokens))
