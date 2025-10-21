(* A lexer for sh *)

{
open Grammar
open Lexing
open Syntax
open Util

(* (filename, line number, char number) *)
type location = string * int * int

(* exception for unexpected symbols *)
exception Unexpected of string * location

(* extract location information *)
let locate lexbuf = 
  let pos = lexbuf.lex_curr_p
  in
  (pos.pos_fname, pos.pos_lnum, pos.pos_cnum - pos.pos_bol)

let string_of_loc (f, l, c) = f
			    ^ ": line " ^ (string_of_int l)
			    ^ ", character " ^ (string_of_int c)

(* common error idioms *)
let error_char name c lexbuf =
let msg = Printf.sprintf "%C in %s" c name
in
raise (Unexpected (msg, locate lexbuf))

let error_str name s lexbuf =
let msg = Printf.sprintf "%S in %s" s name
in
raise (Unexpected (msg, locate lexbuf))

(* newlines and position processing *)
let do_newline lexbuf =
  let curr_p = lexbuf.lex_curr_p in
  let new_p = { curr_p with pos_lnum = curr_p.pos_lnum + 1;
			    pos_bol = curr_p.pos_cnum }
  in
  lexbuf.lex_curr_p <- new_p

let check_newlines s lexbuf = 
  let handle c =
    let crlf = ref false in
    match c with
      '\r' -> crlf := true; do_newline lexbuf
    | '\n' -> if (!crlf) then crlf := false else do_newline lexbuf
    | _ -> crlf := false
  in
  String.iter handle s

(* the empty continuation *)
let empty_cont b l = ()

(* assembling word tokens *)
let make_word w = WORD (List.rev w)

(* managing variable operations *)
let pre_vop = function
  None -> VValue
| Some '!' -> VIndirect VValue
| Some '#' -> VLength
| _ -> raise (Failure "Internal error; check vopt against pre_vop")

let merge_vop pre post lexbuf = match pre, post with
  VIndirect VValue, VPrefStr -> VPrefStr
| VIndirect VValue, VPrefList -> VPrefList
| op, VPrefStr | op, VPrefList ->
  raise (Unexpected ("Malformed variable prefix", locate lexbuf))
| VIndirect VValue, VDefAssign w -> VIndirect (VDefValue w)
| VIndirect VValue, op -> VIndirect op
| VValue, op -> op
| op, VValue -> op
| _ -> raise (Unexpected ("Erroneous (or confusing) variable action",
			  locate lexbuf))

let merge_arr_vop pre post lexbuf = match pre, post with
  VIndirect VValue, VValue -> VIndices
| VIndirect VValue, VPrefStr -> VPrefStr
| VIndirect VValue, VPrefList -> VPrefList
| op, VPrefStr | op, VPrefList ->
  raise (Unexpected ("Malformed array variable prefix", locate lexbuf))
| VIndirect VValue, VDefAssign w -> VIndirect (VDefValue w)
| VIndirect VValue, op -> VIndirect op
| VValue, op -> op
| op, VValue -> op
| _ -> raise (Unexpected ("Erroneous (or confusing) array variable action",
			  locate lexbuf))
    
(* QUOTE PROCESSING TODO *)
let do_esc_sing s = s

(* PATTERNS TODO (MAYBE) *)
let make_pattern w = w

}

let space = [' ' '\t' '\011' '\012']
let crlf = '\r' | '\n' | "\r\n"
let special = ['#' ';' '&' '|' '(' ')' '<' '>']
let white = space | crlf
let meta = white | special

let object = [^ '#' ';' '&' '|' '(' ')' '<' '>' '\'' '"' '`' '$' '\\'
              ' ' '\t' '\011' '\012' '\r' '\n']
(* let object = plain | ['[' ']' '{' '}' '~'] *)
let any = [^ '\r' '\n']

(* DOES NOT SUPPORT ARRAYS *)
let var_ok =  [^ ';' '&' '|' '(' ')' '<' '>' '[' ']' '\'' '"' '`' '\\' (*'{'*)
	       ' ' '\t' '\011' '\012' '\r' '\n' '$']	(* single $ hack *)
let dollar_ok = [^ '(' '[' '\'' '"' '`' '\\' ' ' '\t' '\011' '\012' '\r' '\n']
let var = '$' ('$' | var_ok+ | '{' var_ok+ '}')	
let varish = '$' (dollar_ok  | '{' var_ok+ '}')

(* the things that appear in variable operations *)
let vstr  = ([^ '}'] | '\\' _)
let vsub  = ([^ ':'] | '\\' _)
let vpre  = ([^ '#'] | '\\' _)
let vpost = ([^ '%'] | '\\' _)
let vrep  = ([^ '/'] | '\\' _)

let octal = ['0'-'7']
let hex = ['0'-'9' 'A'-'F' 'a'-'f']
let alpha = ['_' 'A'-'Z' 'a'-'z']
let digit = ['0'-'9']
let alphanum = alpha | digit
let number = ['+' '-']? digit+
let pnum = '+'? digit+

let ident = alpha alphanum*
let vident = ident | digit | ['!' '@' '#' '$' '*' '-' '?']
let vopt = ['!' '#']

let esc_any = '\\' any

let literal = [^ '\'']*
let squoted = ([^ '\\' '\''] | ('\\' _) )*	(* any/_ hack? *)
let dquoted = ([^ '\\' '"'] | ('\\' _) )*
let bquoted = ([^ '\\' '`'] | ('\\' _) )*
let primquote = ('\'' literal '\'') | ("$'" squoted '\'') 	(* Not really *)
	 | ('$'? '"'  dquoted '"')  | ('`'  bquoted '`')

(* let primquote = ('\'' literal '\'') | ("$'" squoted '\'') *)
let notquote = [^ '\'' '"' '`' '$' '[' ']' '(' ')' '{' '}' '\\']
let bracket = ['[' ']']
let paren = ['(' ')']
let brace = ['{' '}']
let cond_ok = [^ ';' '\'' '"' '`' '$' ']' '#' ' ' '\t' '\011' '\012' '\r' '\n']
	    | (']' object)

let safe_multi = alphanum | esc_any 
	       | ['!' '@' '%' '^' '-' '+' ',' '{' '}'] (* CLEAN UP {/[ *)
let bare_word = safe_multi* (object | esc_any) | '$'
let word_in_quote = (esc_any | [^ '$' '"' '`'])+ | '$'

let cond_word = (primquote | object | esc_any | var)+
let arith_word = (primquote | alphanum | esc_any | var)+

let var_body = (primquote | notquote | bracket | paren | esc_any | varish)+
let ncmd_body = (primquote | notquote | bracket | brace | esc_any | varish)+
let carith_body = (primquote | notquote | bracket | brace | esc_any | var)+
let narith_body = (primquote | notquote | bracket | brace | var)+
let oarith_body = (primquote | notquote | paren | brace | var)+
let cond_body = (primquote | cond_ok | esc_any | varish)+

(*
(* Reserved words.  Members of the first group are only recognized
   in the case that they are preceded by a list_terminator.  Members
   of the second group are for [[...]] commands.  Members of the
   third group are recognized only under special circumstances. *)
%token IF THEN ELSE ELIF FI CASE ESAC FOR SELECT WHILE UNTIL DO DONE FUNCTION
%token IN BANG TIME TIMEOPT LBRACE RBRACE

(* More general tokens. *)
%token <string> STRING
%token AMP PIPE AND_AND OR_OR SEMI_SEMI EOF
%token NEWLINE SEMI LPAREN RPAREN LBRACKET RBRACKET
%token SNGLQUOTE DBLQUOTE BANG

(* redirections *)
%token RAND_GREATER
%token <Syntax.number option> RGREATER RLESS RGREATER_GREATER RLESS_LESS
%token <Syntax.number option> RLESS_AND RLESS_LESS_LESS RLESS_LESS_MINUS
%token <Syntax.number option> RLESS_GREATER RGREATER_BAR RGREATER_AND

(* tokens for arithmetic *)
%token <string> ARITH
%token PLUS MINUS PLUS_PLUS MINUS_MINUS TILDE STAR STAR_STAR SLASH PERCENT
%token LESS_EQUAL GREATER_EQUAL EQUAL_EQUAL BANG_EQUAL QUESTION COLON COMMA
%token CARROT EQUAL TIMES_EQUAL DIV_EQUAL MOD_EQUAL PLUS_EQUAL MINUS_EQUAL
%token SHIFTL_EQUAL SHIFTR_EQUAL AND_EQUAL XOR_EQUAL OR_EQUAL
%token LESS GREATER LESS_LESS GREATER_GREATER

(* tokens for conditionals *)
%token <string> COND
%token AFILE BFILE CFILE DFILE EFILE FFILE GFILE HFILE KFILE PFILE RFILE SFILE
%token TFD UFILE WFILE XFILE OOFILE GGFILE LLFILE SSFILE NNFILE
%token NTFILE OTFILE EFFILE OPTNAME ZSTRING NSTRING LSTRING
%token OPEQ OPNE OPLT OPLE OPGT OPGE
*)

rule command = parse
  '#'			{ comment lexbuf }
| eof			{ EOF }
| crlf			{ do_newline lexbuf; NEWLINE }
| '\\' crlf		{ do_newline lexbuf; command lexbuf }
| space*		{ command lexbuf }

(* semi-reserved words *)
| "if"			{ IF }
| "then"		{ THEN }
| "else"		{ ELSE }
| "elif"		{ ELIF }
| "fi"			{ FI }
| "case"		{ CASE }
| "esac"		{ ESAC }
| "for"			{ FOR }
| "select"		{ SELECT }
| "while"		{ WHILE }
| "until"		{ UNTIL }
| "do"			{ DO }
| "done"		{ DONE }
| "function"		{ FUNCTION }
| "in"			{ IN }

(*| "time"		{ TIME } *)
(*| '['			{ LBRACKET }
  | ']'			{ RBRACKET } *)
| '[' white+		{ COND (ocond_str (empty_buf ()) lexbuf) } (* hack *)
| "[[" white+		{ COND (cond_str (empty_buf ()) lexbuf) }
(* TO ADD - "test" command *)

| '!'			{ BANG } 
(*| "-p"		{ TIMEOPT } *)
| '{'			{ LBRACE }
| '}'			{ RBRACE }

(* separators, terminators, and grouping *)
| ';'			{ SEMI }
| '&'			{ AMP }
| '|'			{ PIPE }
| "&&"			{ AND_AND }
| "||"			{ OR_OR }
| ";;"			{ SEMI_SEMI }
| '('			{ LPAREN }
| ')'			{ RPAREN }
| "(("			{ ARITH (arith_cmd_str 0 (empty_buf ()) lexbuf)}
(* TO ADD - "let" builtin *)

(* redirects *)
| '<'			{ RLESS None }
| '>'			{ RGREATER None }
| "<<"			{ RLESS_LESS None }
| ">>"			{ RGREATER_GREATER None }
| "<&"			{ RLESS_AND None }
| ">&"			{ RGREATER_AND None }
| "&>"			{ RAND_GREATER }	(* csh redirection *)
| "<<<"			{ RLESS_LESS_LESS None }
| "<<-"			{ RLESS_LESS_MINUS None }
| "<>"			{ RLESS_GREATER None }
| ">|"			{ RGREATER_BAR None }

(* redirects - with numbers *)
| (number as n) '<'	{ RLESS (Some (int_of_string n)) }
| (number as n) '>'	{ RGREATER (Some (int_of_string n)) }
| (number as n) "<<"	{ RLESS_LESS (Some (int_of_string n)) }
| (number as n) ">>"	{ RGREATER_GREATER (Some (int_of_string n)) }
| (number as n) "<&"	{ RLESS_AND (Some (int_of_string n)) }
| (number as n) ">&"	{ RGREATER_AND (Some (int_of_string n)) }
| (number as n) "<<<"	{ RLESS_LESS_LESS (Some (int_of_string n)) }
| (number as n) "<<-"	{ RLESS_LESS_MINUS (Some (int_of_string n)) }
| (number as n) "<>"	{ RLESS_GREATER (Some (int_of_string n)) }
| (number as n) ">|"	{ RGREATER_BAR (Some (int_of_string n)) }

(* words - everything else *)
| '\''  (literal as s) '\''	{ top_cont [WLit s] lexbuf }
| "$'"  (squoted as s) '\''	{ top_cont [WLit (do_esc_sing s)] lexbuf }
| '"'   (dquoted as s) '"'	{ top_cont [WQuote (parse_quote s)] lexbuf }
| "$\"" (dquoted as s) '"'	{ top_cont [WQuote (parse_quote s)] lexbuf }
| '`'   (bquoted as s) '`'	{ top_cont [WCmd (parse_stmts s)] lexbuf }
| "$("				{ let b = empty_buf () in
				  cmd_ex_str empty_cont false 0 b lexbuf;
				  let s = parse_stmts (Buffer.contents b)
				  in
				  top_cont [WCmd s] lexbuf }
| "$(("				{ let b = empty_buf () in
				  arith_ex_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b)
				  in
				  top_cont [WArith a] lexbuf }
| "$["				{ let b = empty_buf () in
				  arith_old_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b)
				  in
				  top_cont [WArith a] lexbuf }
| '$' (vident as s)		{ top_cont [WVar (VName s, VValue)]
					   lexbuf }
| "${" (vopt as o)?
  (vident as s)			{ let op = merge_vop (pre_vop o)
						     (post_vop lexbuf)
						     lexbuf in
				  top_cont [WVar (VName s, op)]
					   lexbuf }
| "${" (vopt as o)?
  (vident as s) '['		{ let b = empty_buf () in
				  arith_old_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b) in
				  let op = merge_vop (pre_vop o)
						     (post_vop lexbuf)
						     lexbuf in
				  top_cont [WVar (VSub (s, a), op)]
					   lexbuf }
| "${" (vopt as o)?
  (vident as s) "[*]"		{ let op = merge_arr_vop (pre_vop o)
							 (post_vop lexbuf)
							 lexbuf in
				  top_cont [WVar (VAllStr s, op)]
					   lexbuf }
| "${" (vopt as o)?
  (vident as s) "[@]"		{ let op = merge_arr_vop (pre_vop o)
							 (post_vop lexbuf)
							 lexbuf in
				  top_cont [WVar (VAllList s, op)]
					   lexbuf }

(* A QUICK SUBSTITUTE FOR SOMETHING BETTER *)
| (ident as i) ('[' ([^ ']']+ as s) ']')? '='
				{ let w = match top_cont [] lexbuf with
				    WORD w -> w
				  | _ ->
				    raise (Unexpected
					    ("internal error in top_cont",
					     locate lexbuf))
				  in
				  ASSIGN_SCALAR (i, s, w) }
| (ident as i) "=("		{ let ws = words [] lexbuf in
				  let rs = top_cont [] lexbuf in
				  match rs with
				    WORD [] -> ASSIGN_ARRAY (i, ws)
				  | _ ->
				    raise (Unexpected
					    ("array initializer found mid-word",
					     locate lexbuf)) }
| bare_word as s		{ top_cont [WString s] lexbuf }
| _ as c 			{ error_char "command" c lexbuf }

(* the continuation for top-level words *)
and top_cont w = parse
  ""				{ make_word w }
| '\''  (literal as s) '\''	{ top_cont (WLit s :: w) lexbuf }
| "$'"  (squoted as s) '\''	{ top_cont (WLit (do_esc_sing s) :: w)
					  lexbuf }
| '"'   (dquoted as s) '"'	{ top_cont (WQuote (parse_quote s) :: w)
					   lexbuf }
| "$\"" (dquoted as s) '"'	{ top_cont (WQuote (parse_quote s) :: w)
					   lexbuf }
| '`'   (bquoted as s) '`'	{ top_cont (WCmd (parse_stmts s) :: w)
					   lexbuf }
| "$("				{ let b = empty_buf () in
				  cmd_ex_str empty_cont false 0 b lexbuf;
				  let s = parse_stmts (Buffer.contents b)
				  in
				  top_cont (WCmd s :: w) lexbuf }
| "$(("				{ let b = empty_buf () in
				  arith_ex_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b)
				  in
				  top_cont (WArith a :: w) lexbuf }
| "$["				{ let b = empty_buf () in
				  arith_old_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b)
				  in
				  top_cont (WArith a :: w) lexbuf }
| '$' (vident as s)		{ top_cont (WVar (VName s, VValue) :: w)
					   lexbuf }
| "${" (vopt as o)?
  (vident as s)			{ let op = merge_vop (pre_vop o)
						     (post_vop lexbuf)
						     lexbuf in
				  top_cont (WVar (VName s, op) :: w)
					   lexbuf }
| "${" (vopt as o)?
  (vident as s) '['		{ let b = empty_buf () in
				  arith_old_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b) in
				  let op = merge_vop (pre_vop o)
						     (post_vop lexbuf)
						     lexbuf in
				  top_cont (WVar (VSub (s, a), op) :: w)
					   lexbuf }
| "${" (vopt as o)?
  (vident as s) "[*]"		{ let op = merge_arr_vop (pre_vop o)
							 (post_vop lexbuf)
							 lexbuf in
				  top_cont (WVar (VAllStr s, op) :: w)
					   lexbuf }
| "${" (vopt as o)?
  (vident as s) "[@]"		{ let op = merge_arr_vop (pre_vop o)
							 (post_vop lexbuf)
							 lexbuf in
				  top_cont (WVar (VAllList s, op) :: w)
					   lexbuf }
| bare_word as s		{ top_cont (WString s :: w) lexbuf }
| '\\' crlf			{ do_newline lexbuf; top_cont w lexbuf }

(* the continuation for top-level words *)
and quoted_word w = parse
  eof				{ make_word w }
(*| '\''  (literal as s) '\''	{ quoted_word (WLit s :: w) lexbuf }
  | "$'"  (squoted as s) '\''	{ quoted_word (WLit (do_esc_sing s) :: w)
					     lexbuf } *)
| '`'   (bquoted as s) '`'	{ quoted_word (WCmd (parse_stmts s) :: w)
					     lexbuf }
| "$("				{ let b = empty_buf () in
				  cmd_ex_str empty_cont false 0 b lexbuf;
				  let s = parse_stmts (Buffer.contents b)
				  in
				  quoted_word (WCmd s :: w) lexbuf }
| "$(("				{ let b = empty_buf () in
				  arith_ex_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b)
				  in
				  quoted_word (WArith a :: w) lexbuf }
| "$["				{ let b = empty_buf () in
				  arith_old_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b)
				  in
				  quoted_word (WArith a :: w) lexbuf }
| '$' (vident as s)		{ quoted_word (WVar (VName s, VValue) :: w)
					     lexbuf }
| "${" (vopt as o)?
  (vident as s)			{ let op = merge_vop (pre_vop o)
						     (post_vop lexbuf)
						     lexbuf in
				  quoted_word (WVar (VName s, op) :: w)
					     lexbuf }
| "${" (vopt as o)?
  (vident as s) '['		{ let b = empty_buf () in
				  arith_old_str empty_cont false 0 b lexbuf;
				  let a = parse_arith (Buffer.contents b) in
				  let op = merge_vop (pre_vop o)
						     (post_vop lexbuf)
						     lexbuf in
				  quoted_word (WVar (VSub (s, a), op) :: w)
					     lexbuf }
| "${" (vopt as o)?
  (vident as s) "[*]"		{ let op = merge_arr_vop (pre_vop o)
							 (post_vop lexbuf)
							 lexbuf in
				  quoted_word (WVar (VAllStr s, op) :: w)
					     lexbuf }
| "${" (vopt as o)?
  (vident as s) "[@]"		{ let op = merge_arr_vop (pre_vop o)
							 (post_vop lexbuf)
							 lexbuf in
				  quoted_word (WVar (VAllList s, op) :: w)
					     lexbuf }
| word_in_quote as s		{ check_newlines s lexbuf;
				  quoted_word (WString s :: w) lexbuf }
| '\\' crlf			{ do_newline lexbuf; quoted_word w lexbuf }
| _ as c			{ error_char "quoted_word" c lexbuf }

(* several words, terminted by a ')', as in array assignment *)
and words ws = parse
  ')'				{ ws }
| white as w			{ check_newlines w lexbuf; words ws lexbuf }
| ""				{ match ws with
				    [] :: _ ->
				      error_str "array assignment" "non-word"
				      lexbuf
				  | _ ->
				    let w = match top_cont [] lexbuf with
				      WORD w -> w
				    | _ ->
				      error_str "top_cont" "internal error"
						lexbuf
      				    in
				    words (w :: ws) lexbuf }

(* variable operations - does not return tokens *)
and post_vop = parse
  '}'				{ VValue }
| ":-"				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  VDefValue (parse_word (Buffer.contents b)) }
| ":="				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  VDefAssign (parse_word (Buffer.contents b)) }
| ":?"				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  VDefError (parse_word (Buffer.contents b)) }
| ":+"				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  VAlternate (parse_word (Buffer.contents b)) }
| ':'				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  VSubstring (parse_arith (Buffer.contents b),
					      None) }
| ':' (vsub as s) ':'		{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  VSubstring (parse_arith s,
				    Some (parse_arith (Buffer.contents b))) }
| "*}"				{ VPrefStr }
| "@}"				{ VPrefList }
| '#' 				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  let w = parse_word (Buffer.contents b)
				  in
				  VPreTrunc (MShortest, make_pattern w) }
| "##" 				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  let w = parse_word (Buffer.contents b)
				  in
				  VPreTrunc (MLongest, make_pattern w) }
| '%' 				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  let w = parse_word (Buffer.contents b)
				  in
				  VPostTrunc (MShortest, make_pattern w) }
| "%%" 				{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  let w = parse_word (Buffer.contents b)
				  in
				  VPostTrunc (MLongest, make_pattern w) }
| '/' (vrep+ as s) '/'		{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  let w1 = parse_word s and
				      w2 = parse_word (Buffer.contents b)
				  in
				  VReplace (MSingle, make_pattern w1, w2) }
| "//" (vrep+ as s) '/'		{ let b = empty_buf () in
				  var_str false 0 b lexbuf;
				  let w1 = parse_word s and
				      w2 = parse_word (Buffer.contents b)
				  in
				  VReplace (MMultiple, make_pattern w1, w2) }
| _ as c			{ error_char "post_vop" c lexbuf }

(* words in variable expansions *)
and var_str term n buf = parse
  eof                           { raise (Unexpected
                                    ("EOF in ${-expression",
                                     locate lexbuf)) }
| var_body as s			{ Buffer.add_string buf s;
                                  var_str term n buf lexbuf }
| '{'                           { Buffer.add_char buf '(';
                                  var_str term (n+1) buf lexbuf }
| ('$'? as d) '}'		{ Buffer.add_string buf d;
                                  match n with
                                  | 0 -> if term then Buffer.add_char buf '}'
                                  | _ -> Buffer.add_char buf '}';
					 var_str term (n-1) buf lexbuf }
| "$("                          { Buffer.add_string buf "$(";
                                  cmd_ex_str (var_str term n) true
                                             0 buf lexbuf }
| "$(("                         { Buffer.add_string buf "$((";
                                  arith_ex_str (var_str term n) true
                                               0 buf lexbuf }
| "$["                          { Buffer.add_string buf "$[";
                                  arith_old_str (var_str term n) true
                                                0 buf lexbuf }
| _ as c			{ error_char "var_str" c lexbuf }

(* $(...) expressions *)
and cmd_ex_str cont term n buf = parse
  eof                           { raise (Unexpected
                                    ("EOF in $(-expression",
                                     locate lexbuf)) }
| ncmd_body as s                { Buffer.add_string buf s;
                                  cmd_ex_str cont term n buf lexbuf }
| '('                           { Buffer.add_char buf '(';
                                  cmd_ex_str cont term (n+1) buf lexbuf }
| ('$'? as d) ')'		{ Buffer.add_string buf d;
                                  match n with
                                  | 0 -> if term then Buffer.add_char buf ')';
					 cont buf lexbuf
                                  | _ -> Buffer.add_char buf ')';
					 cmd_ex_str cont term (n-1) buf lexbuf }
| "$("                          { Buffer.add_string buf "$(";
                                  cmd_ex_str (cmd_ex_str cont term n) true
                                             0 buf lexbuf }
| "$(("                         { Buffer.add_string buf "$((";
                                  arith_ex_str (cmd_ex_str cont term n) true
                                               0 buf lexbuf }
| "$["                          { Buffer.add_string buf "$[";
                                  arith_old_str (cmd_ex_str cont term n) true
                                                0 buf lexbuf }
| '\\' crlf                     { do_newline lexbuf;
                                  cmd_ex_str cont term n buf lexbuf }
| _ as c			{ error_char "cmd_ex_str" c lexbuf }

(* ((...)) statements *)
and arith_cmd_str n buf = parse
  eof				{ raise (Unexpected
				    ("EOF in ((-command",
				     locate lexbuf)) }
| carith_body as s		{ Buffer.add_string buf s;
				  arith_cmd_str n buf lexbuf }
| '('				{ Buffer.add_char buf '(';
				  arith_cmd_str (n+1) buf lexbuf }
| "))"				{ match n with
				  | 0 -> Buffer.contents buf
				  | 1 -> raise (Unexpected
					   ("Unmatched ) in ((-command",
					    locate lexbuf))
				  | _ ->
				    Buffer.add_string buf "))";
				    arith_cmd_str (n-2) buf lexbuf }
| ')'				{ match n with
				  | 0 -> raise (Unexpected
					   ("Unmatched ) in ((-command",
					    locate lexbuf))
				  | _ ->
				    Buffer.add_char buf ')';
				    arith_cmd_str (n-1) buf lexbuf }
| "$("				{ Buffer.add_string buf "$(";
				  cmd_ex_str empty_cont true 0 buf lexbuf;
				  arith_cmd_str n buf lexbuf }
| "$(("				{ Buffer.add_string buf "$(";
				  arith_ex_str empty_cont true 0 buf lexbuf;
				  arith_cmd_str n buf lexbuf }
| "$["				{ Buffer.add_string buf "$(";
				  arith_old_str empty_cont true 0 buf lexbuf;
				  arith_cmd_str n buf lexbuf }
| '\\' crlf			{ do_newline lexbuf;
				  arith_cmd_str n buf lexbuf }
| _ as c			{ error_char "arith_cmd_str" c lexbuf }

(* $((...)) expressions *)
and arith_ex_str cont term n buf = parse
  eof				{ raise (Unexpected
				    ("EOF in $((-expression",
				     locate lexbuf)) }
| narith_body as s		{ Buffer.add_string buf s;
				  arith_ex_str cont term n buf lexbuf }
| '('				{ Buffer.add_char buf '(';
				  arith_ex_str cont term (n+1) buf lexbuf }
| ')'				{ match n with
				  | 0 -> raise (Unexpected
					   ("Unmatched ) in $((-expression",
					    locate lexbuf))
				  | _ ->
				    Buffer.add_char buf ')';
				    arith_ex_str cont term (n-1) buf lexbuf }
| "))"				{ match n with
				  | 0 -> if term then
					   Buffer.add_string buf "))";
					 cont buf lexbuf
				  | 1 -> raise (Unexpected
				  	   ("Unmatched ) in $((-expression",
					    locate lexbuf))
				  | _ -> Buffer.add_string buf "))";
					 arith_ex_str cont term
						      (n-2) buf lexbuf }
| "$("				{ Buffer.add_string buf "$(";
				  cmd_ex_str (arith_ex_str cont term n) true
					     0 buf lexbuf }
| "$(("				{ Buffer.add_string buf "$((";
				  arith_ex_str (arith_ex_str cont term n) true
					       0 buf lexbuf }
| "$["				{ Buffer.add_string buf "$[";
				  arith_old_str (arith_ex_str cont term n) true
						0 buf lexbuf }
| '\\' crlf			{ do_newline lexbuf;
				  arith_ex_str cont term n buf lexbuf }
| _ as c			{ error_char "arith_ex_str" c lexbuf }

(* $[...] expressions *)
and arith_old_str cont term n buf = parse
  eof				{ raise (Unexpected
				    ("EOF in $((-expression",
				     locate lexbuf)) }
| oarith_body as s		{ Buffer.add_string buf s;
	(*		print_string ("adding `" ^ s ^ "'\n"); *)
				  arith_old_str cont term n buf lexbuf }
| '['				{ Buffer.add_char buf '[';
				  arith_old_str cont term (n+1) buf lexbuf }
| ']'				{ match n with
				  | 0 -> if term then Buffer.add_char buf ']';
					 cont buf lexbuf
				  | _ -> Buffer.add_char buf ']';
					 arith_old_str cont term
						       (n-1) buf lexbuf }
| "$("				{ Buffer.add_string buf "$(";
				  cmd_ex_str (arith_old_str cont term n) true
					     0 buf lexbuf }
| "$(("				{ Buffer.add_string buf "$((";
				  arith_ex_str (arith_old_str cont term n) true
					       0 buf lexbuf }
| "$["				{ Buffer.add_string buf "$[";
				  arith_old_str (arith_old_str cont term n) true
						0 buf lexbuf }
| '\\' crlf			{ do_newline lexbuf;
				  arith_old_str cont term n buf lexbuf }
| _ as c			{ error_char "arith_old_str" c lexbuf }

(* [[...]] commands *)
and cond_str buf = parse
  eof					{ raise (Unexpected
					    ("EOF in [[-command",
					     locate lexbuf)) }
| (white* as w) '#'			{ check_newlines w lexbuf;
					  Buffer.add_string buf w;
					  ignore (comment lexbuf);
		(*		print_string "ignoring comment\n"; *)
					  cond_str buf lexbuf }
| ('$'? (white+ as w)) as s "]]"	{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
		(*		print_string "ending conditional\n"; *)
					  Buffer.contents buf }
| ((white* as w) cond_body) as s	{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
		(*		print_string ("adding `" ^ s ^ "'\n"); *)
					  cond_str buf lexbuf }
| ((white* as w) "$(") as s		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
					  cmd_ex_str empty_cont true
						     0 buf lexbuf;
					  cond_str buf lexbuf }
| ((white* as w) "$((") as s		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
					  arith_ex_str empty_cont true
						       0 buf lexbuf;
					  cond_str buf lexbuf }
| ((white* as w) "$[") as s		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
					  arith_old_str empty_cont true
							0 buf lexbuf;
					  cond_str buf lexbuf }
| (white* as w) '\\' crlf		{ check_newlines w lexbuf;
					  do_newline lexbuf;
					  Buffer.add_string buf w;
					  cond_str buf lexbuf }
| _ as c				{ error_char "cond_str" c lexbuf }

(* [...] pseudo-commands *)
and ocond_str buf = parse
  eof					{ raise (Unexpected
					    ("EOF in [-command",
					     locate lexbuf)) }
| '#'					{ ignore (comment lexbuf);
					  ocond_str buf lexbuf }
| ('$'? (white+ as w)) as s ']'		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
			(*	print_string "ending conditional\n"; *)
					  Buffer.contents buf }
| ((white* as w) cond_body) as s	{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
			(*	print_string ("adding `" ^ s ^ "'\n"); *)
					  ocond_str buf lexbuf }
| ((white* as w) "$(") as s		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
					  cmd_ex_str empty_cont true 
						     0 buf lexbuf;
					  ocond_str buf lexbuf }
| ((white* as w) "$((") as s		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
					  arith_ex_str empty_cont true
						       0 buf lexbuf;
					  ocond_str buf lexbuf }
| ((white* as w) "$[") as s		{ check_newlines w lexbuf;
					  Buffer.add_string buf s;
					  arith_old_str empty_cont true
							0 buf lexbuf;
					  ocond_str buf lexbuf }
| (white* as w) '\\' crlf		{ check_newlines w lexbuf;
					  do_newline lexbuf;
					  Buffer.add_string buf w;
					  ocond_str buf lexbuf }
| _ as c				{ error_char "ocond_str" c lexbuf }

(* the embedded language of arithmetic *)
and arith = parse
  eof				{ EOF }
| '#'				{ raise (Unexpected
				    ("# in arithmetic expression",
				     locate lexbuf)) }
| crlf				{ (* newline already processed *)
				  arith lexbuf }
| space+			{ arith lexbuf }
| '+'				{ PLUS }
| '-'				{ MINUS }
| '*'				{ STAR }
| '%'				{ PERCENT }
| '/'				{ SLASH }
| '~'				{ TILDE }
| '&'				{ AMP }
| '|'				{ PIPE }
| '^'				{ CARROT }
| "++"				{ PLUS_PLUS }
| "--"				{ MINUS_MINUS }
| "**"				{ STAR_STAR }
| "&&"				{ AND_AND }
| "||"				{ OR_OR }
| '='				{ EQUAL }
| '<'				{ LESS }
| '>'				{ GREATER }
| "=="				{ EQUAL_EQUAL }
| "!="				{ BANG_EQUAL }
| "<="				{ LESS_EQUAL }
| ">="				{ GREATER_EQUAL }
| "<<"				{ LESS_LESS }
| ">>"				{ GREATER_GREATER }
| "<<="				{ SHIFTL_EQUAL }
| ">>="				{ SHIFTR_EQUAL }
| "+="				{ PLUS_EQUAL }
| "-="				{ MINUS_EQUAL }
| "*="				{ TIMES_EQUAL }
| "/="				{ DIV_EQUAL }
| "%="				{ MOD_EQUAL }
| "&="				{ AND_EQUAL }
| "|="				{ OR_EQUAL }
| "^="				{ XOR_EQUAL }
| '('				{ LPAREN }
| ')'				{ RPAREN }
| ';'				{ SEMI }	(* for for loops *)

(* words again - but don't capture operators *)
| arith_word as s		{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf s;
				  arith_cont buf lexbuf;
				  WORD (parse_word (Buffer.contents buf)) }
| "$("				{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf "$(";
				  cmd_ex_str arith_cont true 0 buf lexbuf;
				  WORD (parse_word (Buffer.contents buf)) }
| "$(("				{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf "$((";
				  arith_ex_str arith_cont true 0 buf lexbuf;
				  WORD (parse_word (Buffer.contents buf)) }
| "$["				{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf "$[";
				  arith_old_str arith_cont true 0 buf lexbuf;
				  WORD (parse_word (Buffer.contents buf)) }
| _ as c			{ error_char "arith" c lexbuf }

(* the continuation for words in arithmetic expressions *)
and arith_cont buf = parse
  ""				{ () }
| arith_word as s		{ Buffer.add_string buf s;
				  arith_cont buf lexbuf }
| "$("				{ Buffer.add_string buf "$(";
				  cmd_ex_str arith_cont true 0 buf lexbuf }
| "$(("				{ Buffer.add_string buf "$((";
				  arith_ex_str arith_cont true 0 buf lexbuf }
| "$["				{ Buffer.add_string buf "$[";
				  arith_old_str arith_cont true 0 buf lexbuf }


(* conditional expressions, the last embedded language *)
and cond = parse
  eof				{ EOF }
| crlf				{ (* newline already processed *)
				  cond lexbuf }
| space+			{ cond lexbuf }
| '#'				{ ignore (comment lexbuf);
				  cond lexbuf }
| "-a"				{ AFILE }
| "-b"				{ BFILE }
| "-c"				{ CFILE }
| "-d"				{ DFILE }
| "-e"				{ EFILE }
| "-f"				{ FFILE }
| "-g"				{ GFILE }
| "-h"				{ HFILE }
| "-k"				{ KFILE }
| "-p"				{ PFILE }
| "-r"				{ RFILE }
| "-s"				{ SFILE }
| "-t"				{ TFD }
| "-u"				{ UFILE }
| "-w"				{ WFILE }
| "-x"				{ XFILE }
| "-O"				{ OOFILE }
| "-G"				{ GGFILE }
| "-L"				{ LLFILE }
| "-S"				{ SSFILE }
| "-N"				{ NNFILE }
| "-nt"				{ NTFILE }
| "-ot"				{ OTFILE }
| "-ef"				{ EFFILE }
| "-o"				{ OPTNAME }
| "-z"				{ ZSTRING }
| "-n"				{ NSTRING }
| "-l"				{ LSTRING }
| "-eq"				{ OPEQ }
| "-ne"				{ OPNE }
| "-lt"				{ OPLT }
| "-le"				{ OPLE }
| "-gt"				{ OPGT }
| "-ge"				{ OPGE }
| '='				{ EQUAL }
| '<'				{ LESS }
| '>'				{ GREATER }
| "=="				{ EQUAL_EQUAL }
| "!="				{ BANG_EQUAL }
| "<="				{ LESS_EQUAL }
| ">="				{ GREATER_EQUAL }
| "&&"				{ AND_AND }
| "||"				{ OR_OR }
| '!'				{ BANG }
| '('				{ LPAREN }
| ')'				{ RPAREN }

(* words yet again - but don't parse yet, as some might be ariths instead *)
| cond_word as s		{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf s;
				  cond_cont buf lexbuf;
				  STRING (Buffer.contents buf) }
| "$("				{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf "$(";
				  cmd_ex_str cond_cont true 0 buf lexbuf;
				  STRING (Buffer.contents buf) }
| "$(("				{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf "$((";
				  arith_ex_str cond_cont true 0 buf lexbuf;
				  STRING (Buffer.contents buf) }
| "$["				{ let buf = empty_buf ()
				  in
				  Buffer.add_string buf "$[";
				  arith_old_str cond_cont true 0 buf lexbuf;
				  STRING (Buffer.contents buf) }
| _ as c			{ error_char "cond" c lexbuf }

(* the continuation for words in conditional expressions *)
and cond_cont buf = parse
  '$'? as s			{ Buffer.add_string buf s }
| cond_word as s		{ Buffer.add_string buf s;
				  cond_cont buf lexbuf }
| "$("				{ Buffer.add_string buf "$(";
				  cmd_ex_str cond_cont true 0 buf lexbuf }
| "$(("				{ Buffer.add_string buf "$((";
				  arith_ex_str cond_cont true 0 buf lexbuf }
| "$["				{ Buffer.add_string buf "$[";
				  arith_old_str cond_cont true 0 buf lexbuf }

(* OLD AND CURRENTLY UNUSED *)
and squoted buf = parse
  eof			{ raise (Unexpected
			    ("EOF in '-quoted string", locate lexbuf)) }
| '\''			{ Buffer.add_char buf '\'' }
| _ as c		{ Buffer.add_char buf c; squoted buf lexbuf }

and dsquoted buf = parse
  eof			{ raise (Unexpected
			    ("EOF in $'-quoted string", locate lexbuf)) }
| '\\'			{ escape_special buf lexbuf; dsquoted buf lexbuf }
| '\''			{ STRING (Buffer.contents buf) }
| _ as c		{ Buffer.add_char buf c; dsquoted buf lexbuf }

and dquoted buf = parse
  eof			{ raise (Unexpected
			    ("EOF in \"-quoted string", locate lexbuf)) }
| '\\'			{ escape_quote buf lexbuf; dquoted buf lexbuf }
| '"'			{ STRING (Buffer.contents buf) }
| _ as c		{ Buffer.add_char buf c; dquoted buf lexbuf }


(* Should this do more? *)
and bquoted buf = parse
  eof			{ raise (Unexpected
			    ("EOF in `-quoted string", locate lexbuf)) }
| '\\'			{ escape_quote buf lexbuf; bquoted buf lexbuf }
| '`'			{ STRING (Buffer.contents buf) }
| _ as c		{ Buffer.add_char buf c; bquoted buf lexbuf }



and comment = parse
  crlf	{ do_newline lexbuf;
	  NEWLINE }
| eof	{ EOF }
| _	{ comment lexbuf }


(* general purpose *)

and escape_any buf = parse
  crlf			{ () }
| _ as c		{ Buffer.add_char buf c }

and escape_quote buf = parse
  crlf			{ () }
| '\\'			{ Buffer.add_char buf '\\' }
(* | '$'		{ Buffer.add_char buf '$' }	-- later phase! *)
| '\''			{ Buffer.add_char buf '\'' }
| '`'			{ Buffer.add_char buf '`' }
| '"'			{ Buffer.add_char buf '"' }
| _ as c		{ Buffer.add_char buf '\\';
			  Buffer.add_char buf c }

and escape_special buf = parse
  '\\'				{ Buffer.add_char buf '\\' }
| '\''				{ Buffer.add_char buf '\'' }
| 'a'				{ Buffer.add_char buf '\007' }
| 'b'				{ Buffer.add_char buf '\b' }
| 'e'				{ Buffer.add_char buf '\033' }
| 'f'				{ Buffer.add_char buf '\014' }
| 'n'				{ Buffer.add_char buf '\n' }
| 'r'				{ Buffer.add_char buf '\r' }
| 't'				{ Buffer.add_char buf '\t' }
| 'v'				{ Buffer.add_char buf '\013' }
| octal as o			{ Buffer.add_char buf 
                                    (char_of_int (int_of_string
						   ("0o" ^ String.make 1 o))) }
| (octal octal) as o		{ Buffer.add_char buf 
				    (char_of_int (int_of_string ("0o" ^ o))) }
| (octal octal octal) as o	{ Buffer.add_char buf 
				    (char_of_int (int_of_string ("0o" ^ o))) }
| hex as h			{ Buffer.add_char buf 
				    (char_of_int (int_of_string
						   ("0x" ^ String.make 1 h))) }
| (hex hex) as h		{ Buffer.add_char buf 
				    (char_of_int (int_of_string ("0x" ^ h))) }
| _ as c			{ Buffer.add_char buf '\\';
				  Buffer.add_char buf c }

{
(* ugly recursion forwarding resolution *)

let _ = Util.fw_lex_arith := arith;
	Util.fw_lex_cond := cond;
	Util.fw_lex_stmts := command;
	Util.fw_parse_word := top_cont [];
	Util.fw_parse_quote := quoted_word [];
	Util.fw_parse_tri_arith := Grammar.tri_arith_expr;
	Util.fw_parse_arith := Grammar.arith_expr;
	Util.fw_parse_cond := Grammar.cond_expr;
	Util.fw_parse_stmts := Grammar.compound_list;
}
