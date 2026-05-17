open Sedlexing

exception Lexing_error of string

(* Characters *)
let digit = [%sedlex.regexp? '0' .. '9']
let lower = [%sedlex.regexp? 'a' .. 'z']
let upper = [%sedlex.regexp? 'A' .. 'Z']

(* Identifiers *)
let lower_id =
  [%sedlex.regexp? lower, Star (lower | digit | '_')]

let upper_id =
  [%sedlex.regexp? upper, Star (upper | digit | '_')]

let rec token (lexbuf : Sedlexing.lexbuf) : Parser.token =
  match%sedlex lexbuf with
  (* Whitespace *)
  | Plus (' ' | '\t' | '\n' | '\r') ->
      token lexbuf

  (* Top-level keywords *)
  | "DEF" ->
      Parser.DEF
  | "END" ->
      Parser.END
  | "EXECUTE" ->
      Parser.EXECUTE
  | "HALT" ->
      Parser.HALT

  (* Signature keywords *)
  | "PUBLIC" ->
      Parser.PUBLIC
  | "PRIVATE" ->
      Parser.PRIVATE
  | "BODY" ->
      Parser.BODY

  (* Statement keywords *)
  | "ALLOCATE" ->
      Parser.ALLOCATE
  | "DEALLOCATE" ->
      Parser.DEALLOCATE
  | "ADJOINT" ->
      Parser.ADJOINT
  | "MAP" ->
      Parser.MAP
  | "MEASURE" ->
      Parser.MEASURE
  | "CONTROLLED" ->
      Parser.CONTROLLED

  (* Gate identifiers *)
  | "X" ->
      Parser.GATE_ID "X"
  | "Y" ->
      Parser.GATE_ID "Y"
  | "Z" ->
      Parser.GATE_ID "Z"

  (* Register element-type tags *)
  | "Q" ->
      Parser.QUBIT_TAG
  | "B" ->
      Parser.BIT_TAG

  (* Symbols *)
  | "<" ->
      Parser.LT
  | ">" ->
      Parser.GT
  | "[" ->
      Parser.LBRACK
  | "]" ->
      Parser.RBRACK
  | ":" ->
      Parser.COLON
  | "+" ->
      Parser.PLUS
  | "-" ->
      Parser.MINUS
  | "*" ->
      Parser.STAR
  | "&" ->
      Parser.AMP
  | "$" ->
      Parser.DOLLAR
  | "~" ->
      Parser.TILDE

  (* Numbers *)
  | Plus digit ->
      let n = int_of_string (Utf8.lexeme lexbuf) in
      Parser.NUMBER n

  (* Identifiers *)
  | lower_id ->
      Parser.LOWER_ID (Utf8.lexeme lexbuf)

  | upper_id ->
      Parser.UPPER_ID (Utf8.lexeme lexbuf)

  (* End of file *)
  | eof ->
      Parser.EOF

  (* Error handling *)
  | any ->
      let lexeme = Utf8.lexeme lexbuf in
      raise (Lexing_error ("Unexpected input: " ^ lexeme))

  | _ ->
      raise (Lexing_error "Unexpected input")