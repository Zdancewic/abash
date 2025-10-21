(* set / map types *)

module IDS : Set.S with type elt = string
module IDM : Map.S with type key = string

(* helper functions for sh parsing *)

(* new buffers *)
val empty_buf : unit -> Buffer.t

(* string operations *)
val explode_str : string -> char list
val implode_str : char list -> string
val explode_until : (char -> string) -> (string -> bool) -> string ->
		    string list * string * string option

(* miscellaneous functions *)
val nothing : 'a -> bool
val everything : 'a -> bool

(* ugly recursion forwarding *)
val fw_parse_tri_arith : ((Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
			 -> (Syntax.arith * Syntax.arith * Syntax.arith)) ref
val fw_parse_arith : ((Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
		     -> Syntax.arith) ref
val fw_parse_cond : ((Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
		    -> Syntax.condition) ref
val fw_parse_stmts : ((Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
		     -> Syntax.statement list) ref
val fw_parse_word : (Lexing.lexbuf -> Grammar.token) ref
val fw_parse_quote : (Lexing.lexbuf -> Grammar.token) ref

val fw_lex_arith : (Lexing.lexbuf -> Grammar.token) ref
val fw_lex_cond : (Lexing.lexbuf -> Grammar.token) ref
val fw_lex_stmts : (Lexing.lexbuf -> Grammar.token) ref

(* redirection functions *)
val parse_tri_arith : string -> (Syntax.arith * Syntax.arith * Syntax.arith)
val parse_arith : string -> Syntax.arith
val parse_cond : string -> Syntax.condition
val parse_stmts : string -> Syntax.statement list
val parse_word : string -> Syntax.word
val parse_quote : string -> Syntax.word

val lex_arith : Lexing.lexbuf -> Grammar.token
val lex_cond : Lexing.lexbuf -> Grammar.token
val lex_stmts : Lexing.lexbuf -> Grammar.token
