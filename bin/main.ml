open Nftt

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

  let p = Surf_trans01.surf1_of_channel ~name:!input_file input in
  Printf.fprintf (Option.value output ~default:stdout) "%s\n" (Surf1.show_expr (Location.pp_loc) p);
  ()
