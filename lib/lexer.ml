open Sedlexing
open Parser

exception LexError of Lexing.position * string

let digit  = [%sedlex.regexp? '0' .. '9']
let number = [%sedlex.regexp? Plus digit]
let letter = [%sedlex.regexp? 'a' .. 'z' | 'A' .. 'Z']
let newline = [%sedlex.regexp? 0x000A | 0x000B | 0x000C | 0x000D | 0x0085 | 0x2028 | 0x02029 ]

let rec nom buf =
  match%sedlex buf with
  | Plus (xml_blank | white_space) -> nom buf
  | _ -> ()

let catchall buf =
  let position = fst @@ lexing_positions buf in
  let tok = Utf8.lexeme buf in
  raise @@ LexError (position, Printf.sprintf "unexpected character %S" tok)


let rec token buf =
  nom buf;
  match%sedlex buf with
  | "" | eof -> EOF
  | "let" -> LET     | "for" -> FOR
  | ":"   -> COLON   | "|" -> PIPE | ";"   -> SEMI | "," -> COMMA | "." -> PERIOD
  | "lam" | 0x03BB | 0x039B  -> LAM
  | "fun" -> FUN
  | "("   -> LPAREN  | ")"   -> RPAREN
  | "["   -> LSQUARE | "]"   -> RSQUARE
  | "{"   -> LCURL   | "}"   -> RCURL
  | "_"   -> HOLE
  | "empty"   | 0x2205 -> EMPTY
  | "forall"  | 0x2200 -> FORALL
  | "exists"  | 0x2203 -> EXIST
  | "not"     | 0x00AC -> NEG
  | "implies" | 0x21D2 -> IMPL
  | "neq"     | 0x2260 | 0x2262 -> NEQ
  | "and"     | 0x2227 -> AND
  | "or"      | 0x2228  -> OR
  | "eq" | "=" | 0x2250 | 0x2261 | 0x2254 | 0x225C  -> EQ
  | "in" | 0x2208 | 0x220A -> IN
  | "nin" | 0x2209 -> NIN
  | (ll | lu | sm | pd | pc | po | sc | alphabetic | math | other_alphabetic | other_math), Star ('A' .. 'Z' | 'a' .. 'z' | digit) -> VAR(Sedlexing.Utf8.lexeme buf)
  | "--" -> line_comment buf
  | _ -> catchall buf
and line_comment buf =
  match%sedlex buf with
  | "" | eof -> EOF
  | newline -> token buf
  | Compl(newline) -> line_comment buf
  | _ -> catchall buf

let lexer buf =
  Sedlexing.with_tokenizer token buf
