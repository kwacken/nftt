module I = Parser.MenhirInterpreter
module S = MenhirLib.General

let state checkpoint : int =
  match Lazy.force (I.stack checkpoint) with
  | S.Nil -> 0
  | S.Cons (Element (s, _, _, _), _) -> I.number s

let handle_syntax_error lexbuf _ =
  let message = "" in
  Format.fprintf Format.err_formatter "%s %a\n%!" message Location.pp_loc
    (Location.loc @@ Sedlexing.lexing_positions lexbuf)

let rec loop next_token lexbuf (checkpoint : Location.loc Surf1.prog I.checkpoint) : Location.loc Surf1.prog =
  match checkpoint with
  | I.InputNeeded _env ->
      let token = next_token () in
      let checkpoint = I.offer checkpoint token in
      loop next_token lexbuf checkpoint
  | I.Shifting _ | I.AboutToReduce _ ->
      let checkpoint = I.resume checkpoint in
      loop next_token lexbuf checkpoint
  | I.HandlingError env -> handle_syntax_error lexbuf env; failwith "syntax error"
  | I.Accepted ast -> ast
  | I.Rejected -> failwith "rejected"

let process lexbuf =
  let lexer = Lexer.lexer lexbuf in
  try
    loop lexer lexbuf (Parser.Incremental.prog (fst @@ Sedlexing.lexing_positions lexbuf))
  with Lexer.LexError (pos, msg) ->
    Format.fprintf Format.err_formatter "lexing error : %s at %a%!" msg Location.pp_loc (Location.loc_of_position pos);
    exit 1

let surf1_of_lexbuf ?(name="") lexbuf =
  Sedlexing.set_filename lexbuf name;
  process lexbuf

let surf1_of_channel ?(name="") ch =
  surf1_of_lexbuf ~name:name (Sedlexing.Utf8.from_channel ch)

let surf1_of_string ?(name="") str =
  surf1_of_lexbuf ~name:name (Sedlexing.Utf8.from_string str)
