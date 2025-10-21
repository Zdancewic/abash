(* set / map types *)

module IDS = Set.Make(String)
module IDM = Map.Make(String)

(* helper functions *)

(* new buffers *)
let empty_buf _ = Buffer.create 16

(* string operations *)
let explode_str s = 
  let rec explode cs s = function
    i when i < 0 -> cs
  | i -> explode ((String.get s i) :: cs) s (i-1)
  in
  explode [] s (String.length s - 1)

let implode_str =
  let rec implode b = function
    [] -> Buffer.contents b
  | c :: cs -> Buffer.add_char b c; implode b cs
  in
  implode (empty_buf ())

let explode_until strify stop s =
  let rec explode stop ss s i =
    try let subs = strify (String.get s i) in
	let i' = i + 1 in
	if stop subs
	then (subs :: ss, Some (String.sub s i' (String.length s - i')))
	else explode stop (subs :: ss) s i'
    with (Invalid_argument _) -> (ss, None)
  in
  let (l, o) = explode stop [] s 0 in
  match l with
    [] -> raise (Failure "explode")
  | h :: t -> (List.rev t, h, o)


(* miscellaneous *)
let nothing _ = false
let everything _ = true


(* ugly recursion forwarding *)
let fw_parse_tri_arith = ref ((fun x -> failwith "fw_parse_tri_arith")
			     : (Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
			       -> (Syntax.arith * Syntax.arith * Syntax.arith))

let fw_parse_arith = ref ((fun x -> failwith "fw_parse_arith")
			     : (Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
			       -> Syntax.arith)

let fw_parse_cond = ref ((fun x -> failwith "fw_parse_cond")
			     : (Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
			       -> Syntax.condition)

let fw_parse_stmts = ref ((fun x -> failwith "fw_parse_stmts")
			     : (Lexing.lexbuf -> Grammar.token) -> Lexing.lexbuf
			       -> Syntax.statement list)

let fw_parse_word = ref ((fun x -> failwith "fw_parse_word") : Lexing.lexbuf ->
							       Grammar.token)

let fw_parse_quote = ref ((fun x -> failwith "fw_parse_quote")
					       : Lexing.lexbuf -> Grammar.token)

let fw_lex_arith = ref ((fun x -> failwith "fw_lex_arith") : Lexing.lexbuf ->
							     Grammar.token)

let fw_lex_cond = ref ((fun x -> failwith "fw_lex_cond") : Lexing.lexbuf ->
							   Grammar.token)

let fw_lex_stmts = ref ((fun x -> failwith "fw_lex_stmts") : Lexing.lexbuf ->
						             Grammar.token)

(* redirection functions *)
let lex_arith lexbuf = (!fw_lex_arith) lexbuf
let lex_cond lexbuf = (!fw_lex_cond) lexbuf
let lex_stmts lexbuf = (!fw_lex_stmts) lexbuf

let parse_word s = match (!fw_parse_word) (Lexing.from_string s) with
  Grammar.WORD w -> w
| _ -> raise (Failure "top_cont somehow returned a non-word")

let parse_quote s = match (!fw_parse_quote) (Lexing.from_string s) with
  Grammar.WORD w -> w
| _ -> raise (Failure "quoted_word somehow returned a non-word")

let parse_tri_arith s = (!fw_parse_tri_arith) lex_arith (Lexing.from_string s)
let parse_arith s = (!fw_parse_arith) lex_arith (Lexing.from_string s)
let parse_cond s = (!fw_parse_cond) lex_cond (Lexing.from_string s)
let parse_stmts s = (!fw_parse_stmts) lex_stmts (Lexing.from_string s)
