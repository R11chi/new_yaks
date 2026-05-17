
(* The type of tokens. *)

type token = 
  | UPPER_ID of (string)
  | TILDE
  | STAR
  | RBRACK
  | QUBIT_TAG
  | PUBLIC
  | PRIVATE
  | PLUS
  | NUMBER of (int)
  | MINUS
  | MEASURE
  | MAP
  | LT
  | LOWER_ID of (string)
  | LBRACK
  | HALT
  | GT
  | GATE_ID of (string)
  | EXECUTE
  | EOF
  | END
  | DOLLAR
  | DEF
  | DEALLOCATE
  | CONTROLLED
  | COLON
  | BODY
  | BIT_TAG
  | AMP
  | ALLOCATE
  | ADJOINT

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val program: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (Ast.program)

module MenhirInterpreter : sig
  
  (* The incremental API. *)
  
  include MenhirLib.IncrementalEngine.INCREMENTAL_ENGINE
    with type token = token
  
end

(* The entry point(s) to the incremental API. *)

module Incremental : sig
  
  val program: Lexing.position -> (Ast.program) MenhirInterpreter.checkpoint
  
end

(* The parse tables. *)

(* Warning: this submodule is undocumented. In the future,
   its type could change, or it could disappear altogether. *)

module Tables : MenhirLib.TableFormat.TABLES
  with type token = token
