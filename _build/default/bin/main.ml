open New_yaks

let parse_channel ~fname ic =
  let buf = Sedlexing.Utf8.from_channel ic in
  let supplier = Sedlexing.with_tokenizer Lexer.token buf in
  let startp =
    { Lexing.pos_fname = fname; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  let init = Parser.Incremental.program startp in
  Parser.MenhirInterpreter.loop supplier init

let () =
  let prog =
    match Array.to_list Sys.argv with
    | _ :: path :: _ ->
        let ic = open_in path in
        Fun.protect
          ~finally:(fun () -> close_in_noerr ic)
          (fun () -> parse_channel ~fname:path ic)
    | _ -> parse_channel ~fname:"<stdin>" stdin
  in
  print_endline (Ast.show_program prog)
