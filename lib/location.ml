type loc =
  { loc_fname : string
  ; loc_lnum  : int * int
  ; loc_bol   : int * int
  ; loc_cnum  : int * int
  }

let loc : Lexing.position * Lexing.position -> loc =
  fun (p, q) ->
  let { Lexing.pos_fname; pos_lnum; pos_bol; pos_cnum } = p in
  let { Lexing.pos_lnum = lnum2; pos_bol = bol2; pos_cnum = cnum2; _ } = q in
  { loc_fname = pos_fname
  ; loc_lnum  = pos_lnum, lnum2
  ; loc_bol   = pos_bol , bol2
  ; loc_cnum  = pos_cnum, cnum2
  }

let loc_of_position : Lexing.position -> loc =
  fun p ->
  let { Lexing.pos_fname; pos_lnum; pos_bol; pos_cnum } = p in
  { loc_fname = pos_fname
  ; loc_lnum  = pos_lnum, pos_lnum
  ; loc_bol   = pos_bol , pos_bol
  ; loc_cnum  = pos_cnum, pos_cnum
  }

let loc_start : loc -> Lexing.position =
  fun l ->
  let { loc_fname; loc_lnum; loc_bol; loc_cnum } = l in
  { Lexing.pos_fname = loc_fname
  ; pos_lnum = fst loc_lnum
  ; pos_bol  = fst loc_bol
  ; pos_cnum = fst loc_cnum }

let loc_end : loc -> Lexing.position =
  fun l ->
  let { loc_fname; loc_lnum; loc_bol; loc_cnum } = l in
  { Lexing.pos_fname = loc_fname
  ; pos_lnum = snd loc_lnum
  ; pos_bol  = snd loc_bol
  ; pos_cnum = snd loc_cnum }

let default : loc =
  loc_of_position Lexing.dummy_pos

let compose : loc -> loc -> loc =
  fun l1 l2 -> loc (loc_start l1, loc_end l2)

module Monoid = struct
  type t = loc
  let default = default
  let compose = compose
end

let pp_loc out loc =
  Format.fprintf out "%s : %d:%d--%d:%d"
    loc.loc_fname
    (fst loc.loc_lnum) (fst loc.loc_cnum - fst loc.loc_bol)
    (snd loc.loc_lnum) (snd loc.loc_cnum - snd loc.loc_bol)

let show loc =
  Format.sprintf "%s : %d:%d--%d:%d"
    loc.loc_fname
    (fst loc.loc_lnum) (fst loc.loc_cnum - fst loc.loc_bol)
    (snd loc.loc_lnum) (snd loc.loc_cnum - snd loc.loc_bol)

