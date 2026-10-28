(* Expression types for chart definitions *)
type t =
  | ValueRowCol of int * int
  | Constant of float
  | Add of t * t
  | Sub of t * t
  | Mul of t * t
  | Div of t * t
  | Percent of t

(* Token types for expression parsing *)
type token =
  | Number of float
  | ValRowCol of int * int
  | Op of char
  | PercentOp
  | LParen
  | RParen

(* Generic character sequence finder for tokenizer *)
let find_char_sequence_end str start_pos len char_predicate =
  let rec aux j = if j < len && char_predicate str.[j] then aux (j + 1) else j in
  aux start_pos

(* Tokenize an expression string *)
let tokenize expr_str =
  let len = String.length expr_str in
  let rec aux i acc =
    if i >= len then List.rev acc
    else
      match expr_str.[i] with
      | ' '
      | '\t' ->
          aux (i + 1) acc
      | ('+' | '-' | '*' | '/') as op -> aux (i + 1) (Op op :: acc)
      | '%' -> aux (i + 1) (PercentOp :: acc)
      | '(' -> aux (i + 1) (LParen :: acc)
      | ')' -> aux (i + 1) (RParen :: acc)
      | '0' .. '9'
      | '.' ->
          let j =
            find_char_sequence_end expr_str i len (function
              | '0' .. '9'
              | '.' ->
                  true
              | _ -> false)
          in
          let num_str = String.sub expr_str i (j - i) in
          aux j (Number (float_of_string num_str) :: acc)
      | 'c' ->
          let j =
            find_char_sequence_end expr_str (i + 1) len (function
              | '0' .. '9' -> true
              | _ -> false)
          in
          if j > i + 1 then
            let col_str = String.sub expr_str (i + 1) (j - i - 1) in
            aux j (ValRowCol (0, int_of_string col_str) :: acc)
          else failwith ("Invalid character in expression: " ^ String.make 1 'c')
      | 'r' ->
          let row_end =
            find_char_sequence_end expr_str (i + 1) len (function
              | '0' .. '9' -> true
              | _ -> false)
          in
          if row_end > i + 1 && row_end < len && expr_str.[row_end] = 'c' then
            let col_end =
              find_char_sequence_end expr_str (row_end + 1) len (function
                | '0' .. '9' -> true
                | _ -> false)
            in
            if col_end > row_end + 1 then
              let row_str = String.sub expr_str (i + 1) (row_end - i - 1) in
              let col_str = String.sub expr_str (row_end + 1) (col_end - row_end - 1) in
              aux col_end (ValRowCol (int_of_string row_str, int_of_string col_str) :: acc)
            else failwith "Invalid row,column syntax: missing column number"
          else failwith "Invalid row,column syntax: expected rNcN format"
      | c -> failwith ("Invalid character in expression: " ^ String.make 1 c)
  in
  aux 0 []

(* Parse tokens into expression AST using precedence climbing *)
let parse_tokens tokens =
  let rec parse_expr tokens min_prec =
    let left, tokens = parse_primary tokens in
    parse_expr_rest tokens left min_prec
  and parse_primary tokens =
    let expr, tokens =
      match tokens with
      | Number f :: rest -> (Constant f, rest)
      | ValRowCol (row, col) :: rest -> (ValueRowCol (row, col), rest)
      | LParen :: rest -> (
          let expr, tokens = parse_expr rest 0 in
          match tokens with
          | RParen :: rest -> (expr, rest)
          | _ -> failwith "Missing closing parenthesis")
      | _ -> failwith "Expected number, column, or opening parenthesis"
    in
    (* Handle postfix % operator *)
    match tokens with
    | PercentOp :: rest -> (Percent expr, rest)
    | _ -> (expr, tokens)
  and parse_expr_rest tokens left min_prec =
    match tokens with
    | Op op :: rest when precedence op >= min_prec ->
        let right, tokens = parse_expr rest (precedence op + 1) in
        let combined =
          match op with
          | '+' -> Add (left, right)
          | '-' -> Sub (left, right)
          | '*' -> Mul (left, right)
          | '/' -> Div (left, right)
          | _ -> failwith ("Unknown operator: " ^ String.make 1 op)
        in
        parse_expr_rest tokens combined min_prec
    | _ -> (left, tokens)
  and precedence = function
    | '+'
    | '-' ->
        1
    | '*'
    | '/' ->
        2
    | _ -> 0
  in
  match parse_expr tokens 0 with
  | expr, [] -> expr
  | _, _ -> failwith "Unexpected tokens at end of expression"

(* Evaluate expression with 2D data structure *)
let rec eval expr current_row all_rows =
  match expr with
  | Constant f -> f
  | ValueRowCol (row, col) ->
      if row < 0 || row >= Array.length all_rows then failwith ("r" ^ string_of_int row ^ " out of range")
      else if col < 0 || col >= Array.length all_rows.(row) then failwith ("c" ^ string_of_int col ^ " out of range")
      else all_rows.(row).(col)
  | Add (l, r) -> eval l current_row all_rows +. eval r current_row all_rows
  | Sub (l, r) -> eval l current_row all_rows -. eval r current_row all_rows
  | Mul (l, r) -> eval l current_row all_rows *. eval r current_row all_rows
  | Div (l, r) ->
      let divisor = eval r current_row all_rows in
      if divisor = 0.0 then failwith "Division by zero" else eval l current_row all_rows /. divisor
  | Percent e -> eval e current_row all_rows /. 100.0

(* Parse a chart specification: "Label:expression" or "expression" *)
let parse_chart_spec spec =
  match String.split_on_char ':' spec with
  | [ expr_str ] -> (None, tokenize expr_str |> parse_tokens)
  | [ label; expr_str ] -> (Some label, tokenize expr_str |> parse_tokens)
  | _ -> failwith ("Invalid chart specification: " ^ spec)

(* Drop a "key=" label from a data field, so "total=341" reads as 341 and
   "rootfs=14/170" as the fraction. Applied to data only, never to chart
   specifications, so the expression grammar is unchanged. *)
let strip_label part =
  match String.rindex_opt part '=' with
  | Some i -> String.sub part (i + 1) (String.length part - i - 1)
  | None -> part

(* Parse line-by-line data into 2D numeric array *)
let parse_numeric_values lines =
  let parsed_rows =
    List.map
      (fun line ->
        let parts = String.split_on_char ' ' line |> List.filter (fun s -> s <> "") in
        List.fold_left
          (fun acc part ->
            try
              let tokens = tokenize (strip_label part) in
              let expr = parse_tokens tokens in
              let value = eval expr [||] [||] in
              value :: acc
            with
            | _ -> acc)
          [] parts
        |> List.rev |> Array.of_list)
      lines
  in
  Array.of_list parsed_rows
