(* a lexer for the very simple signature file format *)

{
open Abstract
open Sigparse
}
let first = ['A'-'Z' 'a'-'z' '0'-'9' '_' '?' '#']
let letter = first | '-'
let word = first letter*
let option = '-' letter*

rule token = parse
  [' ' '\t' '\r' '\n']+		{ token lexbuf }
| 'T'				{ ONE Tainted }
| 'U'				{ ONE Untainted }
| "T*"				{ MANY Tainted }
| "U*"				{ MANY Untainted }
| word as s			{ NAME s }
| option as s			{ OPTION s }
| eof				{ EOF }
