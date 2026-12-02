open Nftt

module Trans12 = Surf_trans12.Translate(struct type t = Location.loc end)
module Tc      = Surf_tc2.Tc(struct type t = Location.loc let show = Location.show end)

let usage_msg =
  Sys.executable_name ^ "[--verbose] [--repl] <file> [-o <output>]"

let verbose     = ref false
let interactive = ref false
let input_file  = ref ""
let output_file = ref ""

let arg_spec =
  [ ("--verbose", Arg.Set verbose, "Output pass information")
  ; ("--repl", Arg.Set interactive, "REPL mode")
  ; ("-o", Arg.Set_string output_file, "Output file")
  ]

let _ =
  Arg.parse arg_spec (fun s -> input_file := s) usage_msg;
  if !interactive then
    Repl.main ()
  else if !input_file = "" then
    prerr_endline "no input file provided"
  else
  let input =
      match open_in !input_file with
      | input       -> input
      | exception _ -> prerr_endline ("error: could not read \'" ^ !input_file ^ "\'"); exit 1
  in
  let output =
    if !output_file = "" then
      None
    else
      match open_out !output_file with
      | output      -> Some output
      | exception _ -> prerr_endline ("error: could not open \'" ^ !output_file ^ "\'"); None
  in

  let out = Option.value output ~default:stdout in
  let p   = Surf_trans01.surf1_of_channel ~name:!input_file input in
  match Trans12.surf2_of_surf1 p with
  | Error(e) ->
    prerr_endline ("error: " ^ Surf_trans12.show_error Location.show e); exit 1
  | Ok(q)    ->
    if !verbose then Printf.fprintf out "%s\n\n" (Surf2.show_expr q);
    let (r, log) = Tc.check_ty q in
    output_string out log;
    match r with
    | Ok(sch)  -> Printf.fprintf out "%s\n" (Tc.Scheme.show sch)
    | Error(e) -> prerr_endline ("error: " ^ Tc.show_error e); exit 1
