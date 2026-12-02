(* Add a REPL to an existing interpreter *)

open React
open Lwt
open LTerm_text
open Nftt

(* +-----------------------------------------------------------------+
   | Interpreter                                                     |
   +-----------------------------------------------------------------+ *)

(* A simple model of an interpreter. It maintains some state, and exposes a function
 *   eval : state -> input -> (new_state, output) *)
module Interpreter = struct
  type state = { n : int }

  module Trans12 = Surf_trans12.Translate(struct type t = Location.loc end)
  module Tc      = Surf_tc2.Tc(struct type t = Location.loc let show = Location.show end)

  let check p =
    match Trans12.surf2_of_surf1 p with
    | Error(e) -> "error: " ^ (Surf_trans12.show_error (Location.show) e)
    | Ok(p)    ->
      let (r, log) = Tc.check_ty p in
      log ^ Surf2.show_expr p ^ "\n: " ^
      (match r with
       | Ok(sch)  -> Tc.Scheme.show sch
       | Error(e) -> "error: " ^ Tc.show_error e)

  let eval state s =
    let new_state = { n = state.n + 1 } in
    (new_state, match Surf_trans01.surf1_of_string s with
      | p                 -> check p
      | exception Failure(msg) -> "error: " ^ msg)
end

(* +-----------------------------------------------------------------+
   | Prompt and output wrapping                                      |
   +-----------------------------------------------------------------+ *)

(* Create a prompt based on the current interpreter state *)
let make_prompt state =
  let prompt = Printf.sprintf "In  [%d]: " state.Interpreter.n in
  eval [ S prompt ]

(* Format the interpreter output for REPL display *)
let make_output _ out =
  let output = Printf.sprintf "%s" out in
  eval [ S output ]

(* +-----------------------------------------------------------------+
   | Customization of the read-line engine                           |
   +-----------------------------------------------------------------+ *)

class read_line ~term ~history ~state = object(self)
  inherit LTerm_read_line.read_line ~history ()
  inherit [Zed_string.t] LTerm_read_line.term term

  method! show_box = false

  initializer
    self#set_prompt (S.const (make_prompt state))
end

(* +-----------------------------------------------------------------+
   | Main loop                                                       |
   +-----------------------------------------------------------------+ *)

let rec loop term history state =
  Lwt.catch (fun () ->
    let rl = new read_line ~term ~history:(LTerm_history.contents history) ~state in
    rl#run >|= fun command -> Some command)
    (function
      | Sys.Break -> return None
      | exn -> Lwt.fail exn)
  >>= function
  | Some command ->
    let command_utf8= Zed_string.to_utf8 command in
    let state, out = Interpreter.eval state command_utf8 in
    LTerm.fprintls term (make_output state out)
    >>= fun () ->
    LTerm_history.add history command;
    loop term history state
  | None ->
    loop term history state

      (* +-----------------------------------------------------------------+
     | Entry point                                                     |
     +-----------------------------------------------------------------+ *)

let main () =
  let entrypoint () =
  LTerm_inputrc.load ()
  >>= fun () ->
  Lwt.catch (fun () ->
    let state = { Interpreter.n = 1 } in
    Lazy.force LTerm.stdout
    >>= fun term ->
    loop term (LTerm_history.create []) state)
    (function
      | LTerm_read_line.Interrupt -> Lwt.return ()
      | exn -> Lwt.fail exn)
  in Lwt_main.run (entrypoint ())
