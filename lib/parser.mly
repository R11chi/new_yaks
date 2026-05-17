%{
open Ast

let make_reg name width bits loc =
  {
    reg_name = name;
    reg_width = width;
    bit_type = bits;
    reg_location = loc;
  }
%}

%token DEF END EXECUTE HALT

%token PUBLIC PRIVATE
%token BODY

%token ALLOCATE DEALLOCATE
%token ADJOINT MAP MEASURE CONTROLLED

%token QUBIT_TAG BIT_TAG

%token LT GT LBRACK RBRACK COLON
%token PLUS MINUS STAR AMP DOLLAR TILDE

%token <string> GATE_ID
%token <string> UPPER_ID
%token <string> LOWER_ID
%token <int> NUMBER

%token EOF

%start <Ast.program> program

%%

(* ===================================================================== *)
(* Top-level program                                                     *)
(* ===================================================================== *)

program:
  | frags = list(frag); exec = execute_block; EOF
      {
        {
          frag_library = frags;
          execution = exec;
          prog_loc = { line = $startpos.pos_lnum };
        }
      }

execute_block:
  | EXECUTE; stmts = list(exec_stmt); HALT       { stmts }

(* ===================================================================== *)
(* Fragment definition                                                   *)
(* ===================================================================== *)

frag:
  | DEF; name = UPPER_ID; sg = signature;
    BODY; body = list(frag_stmt); END
      {
        {
          frag_name = name;
          frag_signature = sg;
          frag_body = body;
          frag_loc = { line = $startpos.pos_lnum };
        }
      }

(* ----- Signature ------------------------------------------------------ *)

signature:
  | pubs = public_section; privs = private_section
      { { publics = pubs; privates = privs } }

public_section:
  |                                              { [] }
  | PUBLIC;  rs = list(reg_decl)                 { rs }

private_section:
  |                                              { [] }
  | PRIVATE; rs = list(reg_decl)                 { rs }

reg_decl:
  | name = LOWER_ID; LT; n = NUMBER; GT
      { make_reg name (Fixed n)
          (Some (List.init n (fun _ -> Qubit)))
          { line = $startpos.pos_lnum } }
  | name = LOWER_ID; LT; terms = nonempty_list(rl_term); GT
      { let bits = List.concat terms in
        make_reg name (Fixed (List.length bits)) (Some bits)
          { line = $startpos.pos_lnum } }
  | name = LOWER_ID; LT; TILDE; GT
      { make_reg name Variadic None
          { line = $startpos.pos_lnum } }

rl_term:
  | n = NUMBER; QUBIT_TAG                        { List.init n (fun _ -> Qubit) }
  | n = NUMBER; BIT_TAG                          { List.init n (fun _ -> Bit) }

(* ===================================================================== *)
(* Fragment body                                                         *)
(* ===================================================================== *)

frag_stmt:
  | desc = frag_stmt_desc
      {
        {
          frag_stmt_desc = desc;
          frag_stmt_loc = { line = $startpos.pos_lnum };
        }
      }

frag_stmt_desc:
  | g = gate_stmt                                { GateOperation g }
  | c = frag_call                                { FragOperation c }
  | m = measure_stmt                             { m }

(* ----- Gate statement (optionally CONTROLLED-prefixed) --------------- *)

gate_stmt:
  | CONTROLLED; ctrls = nonempty_list(named_ref); g = gate_app
      {
        { g with
          controls = List.map (fun n -> QuantumControl n) ctrls;
        }
      }
  | g = gate_app
      { g }

gate_app:
  | g = GATE_ID; LT; a = signed_int; GT; targets = nonempty_list(named_ref)
      {
        let axis = match g with
          | "X" -> X
          | "Y" -> Y
          | "Z" -> Z
          | _   -> failwith ("unknown gate axis: " ^ g)
        in
        {
          axis;
          angle = a;
          controls = [];
          gate_targets = targets;
        }
      }

signed_int:
  | n = NUMBER                                   { n }
  | MINUS; n = NUMBER                            { -n }
  | PLUS;  n = NUMBER                            { n }

(* ----- MEASURE ------------------------------------------------------- *)

measure_stmt:
  | MEASURE; src = named_ref; dst = named_ref
      {
        MeasureOperation
          { measure_source = src; measure_destination = dst }
      }

(* ----- Fragment call ------------------------------------------------- *)

frag_call:
  | name = UPPER_ID; args = list(named_ref)
      {
        {
          frag_name = name;
          frag_args = args;
          frag_operation_loc = { line = $startpos.pos_lnum };
        }
      }

(* ===================================================================== *)
(* References, positions, slices                                         *)
(* ===================================================================== *)

named_ref:
  | name = LOWER_ID
      { NamedRef name }
  | name = LOWER_ID; LBRACK; p = position; RBRACK
      { NamedIndex (name, p) }
  | name = LOWER_ID; LBRACK; s = position_slice; RBRACK
      { NamedSlice (name, s) }

position:
  | n = NUMBER                                   { PosNumber n }
  | p = pos_expr                                 { PosExpr p }

pos_expr:
  | AMP                                          { Amp }
  | MINUS; AMP                                   { MinusAmp }
  | AMP; PLUS;  n = NUMBER                       { AmpPlus n }
  | AMP; MINUS; n = NUMBER                       { AmpMinus n }
  | MINUS; AMP; PLUS;  n = NUMBER                { MinusAmpPlus n }
  | MINUS; AMP; MINUS; n = NUMBER                { MinusAmpMinus n }
  | DOLLAR                                       { Anchor }
  | DOLLAR; MINUS; n = NUMBER                    { AnchorMinus n }

(* Slice over `position` (used inside DEF bodies, allows `&`/`$`).      *)
position_slice:
  | COLON
      { { slice_start = None;    slice_stop = None;    slice_step = None  } }
  | p = position; COLON
      { { slice_start = Some p;  slice_stop = None;    slice_step = None  } }
  | COLON; p = position
      { { slice_start = None;    slice_stop = Some p;  slice_step = None  } }
  | p1 = position; COLON; p2 = position
      { { slice_start = Some p1; slice_stop = Some p2; slice_step = None  } }
  | COLON; s = step_clause
      { { slice_start = None;    slice_stop = None;    slice_step = Some s } }
  | p = position; COLON; s = step_clause
      { { slice_start = Some p;  slice_stop = None;    slice_step = Some s } }
  | COLON; p = position; s = step_clause
      { { slice_start = None;    slice_stop = Some p;  slice_step = Some s } }
  | p1 = position; COLON; p2 = position; s = step_clause
      { { slice_start = Some p1; slice_stop = Some p2; slice_step = Some s } }

step_clause:
  | COLON; n = signed_int                        { n }

(* ===================================================================== *)
(* Execute block                                                         *)
(* ===================================================================== *)

exec_stmt:
  | name = UPPER_ID; args = list(bare_ref)
      {
        {
          exec_stmt_desc = ExecCall (name, args);
          exec_stmt_loc = { line = $startpos.pos_lnum };
        }
      }

bare_ref:
  | LBRACK; n = NUMBER; RBRACK                   { BareIndex n }
  | LBRACK; s = int_slice; RBRACK                { BareSlice s }

(* Slice over `int` (used inside EXECUTE, no `&`/`$`).                  *)
int_slice:
  | COLON
      { { slice_start = None;     slice_stop = None;     slice_step = None  } }
  | n = NUMBER; COLON
      { { slice_start = Some n;   slice_stop = None;     slice_step = None  } }
  | COLON; n = NUMBER
      { { slice_start = None;     slice_stop = Some n;   slice_step = None  } }
  | n1 = NUMBER; COLON; n2 = NUMBER
      { { slice_start = Some n1;  slice_stop = Some n2;  slice_step = None  } }
  | COLON; s = step_clause
      { { slice_start = None;     slice_stop = None;     slice_step = Some s } }
  | n = NUMBER; COLON; s = step_clause
      { { slice_start = Some n;   slice_stop = None;     slice_step = Some s } }
  | COLON; n = NUMBER; s = step_clause
      { { slice_start = None;     slice_stop = Some n;   slice_step = Some s } }
  | n1 = NUMBER; COLON; n2 = NUMBER; s = step_clause
      { { slice_start = Some n1;  slice_stop = Some n2;  slice_step = Some s } }
