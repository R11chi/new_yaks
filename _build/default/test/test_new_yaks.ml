open New_yaks

let loc line : Ast.location = { line }

let empty_program : Ast.program =
  { frag_library = []; execution = []; prog_loc = loc 1 }

let test name f =
  try
    f ();
    Printf.printf "[ok] %s\n" name
  with
  | Assert_failure (file, line, _) ->
      Printf.printf "[FAIL] %s (assertion at %s:%d)\n" name file line;
      exit 1
  | exn ->
      Printf.printf "[FAIL] %s (exception: %s)\n" name (Printexc.to_string exn);
      exit 1

let parse_string source =
  let buf = Sedlexing.Utf8.from_string source in
  let supplier = Sedlexing.with_tokenizer Lexer.token buf in
  let startp =
    { Lexing.pos_fname = "<test>"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  let init = Parser.Incremental.program startp in
  Parser.MenhirInterpreter.loop supplier init

let test_equal_program_reflexive () =
  assert (Ast.equal_program empty_program empty_program)

let test_equal_program_distinct () =
  let other : Ast.program =
    { empty_program with prog_loc = loc 99 }
  in
  assert (not (Ast.equal_program empty_program other))

let test_equal_frag_stmt () =
  let stmt_a : Ast.frag_stmt =
    {
      frag_stmt_desc =
        MeasureOperation
          {
            measure_source = NamedRef "q";
            measure_destination = NamedRef "c";
          };
      frag_stmt_loc = loc 1;
    }
  in
  let stmt_b : Ast.frag_stmt =
    {
      frag_stmt_desc =
        MeasureOperation
          {
            measure_source = NamedRef "q";
            measure_destination = NamedRef "c";
          };
      frag_stmt_loc = loc 1;
    }
  in
  assert (Ast.equal_frag_stmt stmt_a stmt_b)

let test_show_program_nonempty () =
  let s = Ast.show_program empty_program in
  assert (String.length s > 0)

(* ------------------------------------------------------------------ *)
(* Parser smoke tests                                                 *)
(* ------------------------------------------------------------------ *)

let target_example = {|
DEF FOO
    PUBLIC
        a<1> b<1>
        result<1B>
    PRIVATE
        tmp<1>
BODY
    CONTROLLED a X<1> b
    MEASURE b result
END

EXECUTE
HALT
|}

let test_parse_target_example () =
  let p = parse_string target_example in
  assert (List.length p.frag_library = 1);
  assert (p.execution = []);
  let foo = List.hd p.frag_library in
  assert (foo.frag_name = "FOO");
  (* PUBLIC section: a (qubit), b (qubit), result (bit) *)
  let pubs = foo.frag_signature.publics in
  assert (List.length pubs = 3);
  let pub_names = List.map (fun (r : Ast.register) -> r.reg_name) pubs in
  assert (pub_names = ["a"; "b"; "result"]);
  let pub_bits = List.map (fun (r : Ast.register) -> r.bit_type) pubs in
  assert (pub_bits = [Some [Qubit]; Some [Qubit]; Some [Bit]]);
  (* PRIVATE section: tmp (qubit) *)
  let privs = foo.frag_signature.privates in
  assert (List.length privs = 1);
  let tmp = List.hd privs in
  assert (tmp.reg_name = "tmp");
  assert (tmp.bit_type = Some [Qubit]);
  assert (tmp.reg_width = Fixed 1);
  (* Body: CONTROLLED gate + MEASURE *)
  assert (List.length foo.frag_body = 2);
  (match (List.nth foo.frag_body 0).frag_stmt_desc with
   | GateOperation g ->
       assert (g.axis = X);
       assert (g.angle = 1);
       assert (g.controls = [QuantumControl (NamedRef "a")]);
       assert (g.gate_targets = [NamedRef "b"])
   | _ -> assert false);
  (match (List.nth foo.frag_body 1).frag_stmt_desc with
   | MeasureOperation { measure_source; measure_destination } ->
       assert (measure_source = NamedRef "b");
       assert (measure_destination = NamedRef "result")
   | _ -> assert false)

let test_parse_empty_signature () =
  let src = "DEF EMPTY BODY END EXECUTE HALT" in
  let p = parse_string src in
  assert (List.length p.frag_library = 1);
  let f = List.hd p.frag_library in
  assert (f.frag_name = "EMPTY");
  assert (f.frag_signature.publics = []);
  assert (f.frag_signature.privates = []);
  assert (f.frag_body = [])

let test_parse_multi_control () =
  let src =
    "DEF F PUBLIC a<1> b<1> c<1> BODY CONTROLLED a b X<1> c END \
     EXECUTE HALT"
  in
  let p = parse_string src in
  let f = List.hd p.frag_library in
  match (List.hd f.frag_body).frag_stmt_desc with
  | GateOperation g ->
      assert (g.controls =
              [QuantumControl (NamedRef "a"); QuantumControl (NamedRef "b")]);
      assert (g.gate_targets = [NamedRef "c"])
  | _ -> assert false

let test_parse_requires_execute () =
  let src = "DEF F BODY END" in
  let rejected =
    try
      let _ = parse_string src in
      false
    with _ -> true
  in
  assert rejected

let () =
  test "equal_program is reflexive" test_equal_program_reflexive;
  test "equal_program rejects distinct programs" test_equal_program_distinct;
  test "equal_frag_stmt on identical MEASURE stmts" test_equal_frag_stmt;
  test "show_program produces non-empty output" test_show_program_nonempty;
  test "parse target example" test_parse_target_example;
  test "parse empty signature + empty body" test_parse_empty_signature;
  test "parse multi-control CONTROLLED gate" test_parse_multi_control;
  test "parser rejects programs without EXECUTE" test_parse_requires_execute;
  print_endline "all AST + parser smoke tests passed"
