type location = {
  line :int;
}
[@@deriving show, eq]

type step = int
[@@deriving show, eq]

type pos_expr =
  | Amp
  | MinusAmp
  | MinusAmpPlus of int
  | MinusAmpMinus of int
  | AmpPlus of int
  | AmpMinus of int
  | Anchor
  | AnchorMinus of int
[@@deriving show, eq]

type position =
  | PosExpr of pos_expr
  | PosNumber of int
[@@deriving show, eq]

type 'p slice = {
  slice_start : 'p option;
  slice_stop : 'p option;
  slice_step : step option;
}
[@@deriving show, eq]

type named_ref =
  | NamedRef of string
  | NamedIndex of string * position (* this could get removed because it is the same as NamedSlice with just one value *)
  | NamedSlice of string * position slice
[@@deriving show, eq]

type bare_ref =
  | BareIndex of int
  | BareSlice of int slice
[@@deriving show, eq]

type axis =
  | X
  | Y
  | Z
[@@deriving show, eq]

type gate_control =
  | QuantumControl of named_ref
  | ClassicalControl of named_ref
[@@deriving show, eq]

type gate = {
  axis : axis;
  angle : int; (* Might need to make this into a seperate type *)
  controls : gate_control list;
  gate_targets : named_ref list;
}
[@@deriving show, eq]

type frag_operation = {
  frag_name : string;
  frag_args : named_ref list;
  frag_operation_loc : location;
}
[@@deriving show, eq]

type frag_stmt_desc =
  | GateOperation of gate
  | FragOperation of frag_operation
  | MeasureOperation of {
      measure_source : named_ref;       (* quantum register reference *)
      measure_destination : named_ref;  (* classical register reference *)
    }
  (* NEED A PREPARE OPERATION *)
[@@deriving show, eq]

type frag_stmt = {
  frag_stmt_desc : frag_stmt_desc;
  frag_stmt_loc : location;
}
[@@deriving show, eq]

type reg_width =
  | Fixed of int
  | Variadic
[@@deriving show, eq]

type bit_type =
  | Bit
  | Qubit
[@@deriving show, eq]

(* a = [ Qubit, Qubit, Qubit, ...]  (Measure)-> [ Bit, Bit, Quantum, ....] *)
type register = {
  reg_name : string;
  reg_width : reg_width;
  bit_type : bit_type list option;
  reg_location : location;
}
[@@deriving show, eq]

type signature = {
  publics : register list;
  privates : register list;
}
[@@deriving show, eq]

type frag = {
  frag_name : string;
  frag_signature : signature;
  frag_body : frag_stmt list;
  frag_loc : location;
}
[@@deriving show, eq]


(* MIGHT NOT NEED EXECUTE BLOCKS *)
type exec_stmt_desc =
  | Measure of bare_ref list
  | Prep of unit
  | ExecCall of string * bare_ref list
[@@deriving show, eq]

type exec_stmt = {
  exec_stmt_desc : exec_stmt_desc;
  exec_stmt_loc : location;
  }
[@@deriving show, eq]

type exec_block = exec_stmt list
[@@deriving show, eq]

type program = {
  frag_library : frag list;
  execution : exec_block; 
  prog_loc : location;
}
[@@deriving show, eq]
