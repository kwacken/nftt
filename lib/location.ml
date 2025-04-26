let pp_pos out { Ppxlib.pos_lnum; pos_cnum; pos_bol; _} =
  Format.fprintf out "line %d:%d" pos_lnum (pos_cnum - pos_bol)

type loc = Ppxlib.position * Ppxlib.position

let pp_loc out loc = Format.fprintf out "%a-%a" pp_pos (fst loc) pp_pos (snd loc)

