%{
(* a parser for sh *)

open Syntax
open Util

%}

/* Reserved words.  Members of the first group are only recognized
   in the case that they are preceded by a list_terminator.  Members
   of the second group are for [[...]] commands.  Members of the
   third group are recognized only under special circumstances. */
%token IF THEN ELSE ELIF FI CASE ESAC FOR SELECT WHILE UNTIL DO DONE FUNCTION
%token IN BANG TIME TIMEOPT LBRACE RBRACE

/* new */

/* More general tokens. */
%token <string> STRING
%token <Syntax.word> WORD
%token <Syntax.ident> IDENT
%token <Syntax.ident * string option * Syntax.word> ASSIGN_SCALAR
%token <Syntax.ident * Syntax.word list> ASSIGN_ARRAY
%token AMP PIPE AND_AND OR_OR SEMI_SEMI EOF
%token NEWLINE SEMI LPAREN RPAREN LBRACKET RBRACKET
%token SNGLQUOTE DBLQUOTE BANG
%token HIGH LOW				/* dummy token */

/* redirections */
%token RAND_GREATER
%token <Syntax.number option> RGREATER RLESS RGREATER_GREATER RLESS_LESS
%token <Syntax.number option> RLESS_AND RLESS_LESS_LESS RLESS_LESS_MINUS
%token <Syntax.number option> RLESS_GREATER RGREATER_BAR RGREATER_AND

/* tokens for arithmetic */
%token <string> ARITH
%token PLUS MINUS PLUS_PLUS MINUS_MINUS TILDE STAR STAR_STAR SLASH PERCENT
%token LESS_EQUAL GREATER_EQUAL EQUAL_EQUAL BANG_EQUAL QUESTION COLON COMMA
%token CARROT EQUAL TIMES_EQUAL DIV_EQUAL MOD_EQUAL PLUS_EQUAL MINUS_EQUAL
%token SHIFTL_EQUAL SHIFTR_EQUAL AND_EQUAL XOR_EQUAL OR_EQUAL
%token LESS GREATER LESS_LESS GREATER_GREATER
%token USIGN POST_MOD			/* dummy token */

/* tokens for conditionals */
%token <string> COND
%token AFILE BFILE CFILE DFILE EFILE FFILE GFILE HFILE KFILE PFILE RFILE SFILE
%token TFD UFILE WFILE XFILE OOFILE GGFILE LLFILE SSFILE NNFILE
%token NTFILE OTFILE EFFILE OPTNAME ZSTRING NSTRING LSTRING
%token OPEQ OPNE OPLT OPLE OPGT OPGE

/* The types that the various syntactical units return. */
/* Type inference should catch most of these. */
%type <Syntax.statement list> input_unit input_script compound_list
%type <Syntax.condition> cond_expr
%type <Syntax.arith> arith_expr
%type <Syntax.arith * Syntax.arith * Syntax.arith> tri_arith_expr

%start input_unit input_script cond_expr arith_expr tri_arith_expr compound_list


/* precedence - a bit hackish */
%left LOW

/* keywords vs. regular words */
%left NEWLINE IDENT WORD ASSIGN_SCALAR ASSIGN_ARRAY STRING SEMI
%left IF THEN ELSE ELIF FI CASE ESAC FOR SELECT WHILE UNTIL DO DONE FUNCTION IN TIME TIMEOPT LBRACE RBRACE COND
%left SEMI_SEMI LPAREN

/* familiar old arithmetic */
%left COMMA
%right EQUAL TIMES_EQUAL DIV_EQUAL PLUS_EQUAL MINUS_EQUAL SHIFTL_EQUAL SHIFTR_EQUAL AND_EQUAL XOR_EQUAL OR_EQUAL MOD_EQUAL
%right QUESTION COLON
%left OR_OR
%left AND_AND

/* conditionals */
%left AFILE BFILE CFILE DFILE EFILE FFILE GFILE HFILE KFILE PFILE RFILE SFILE TFD UFILE WFILE XFILE OOFILE GGFILE LLFILE SSFILE NNFILE NTFILE OTFILE EFFILE OPTNAME ZSTRING NSTRING LSTRING OPEQ OPNE OPLT OPLE OPGT OPGE

/* more arithmetic */
%left PIPE
%left CARROT
%left AMP
%left EQUAL_EQUAL BANG_EQUAL
%left LESS_EQUAL GREATER_EQUAL LESS GREATER
%left LESS_LESS GREATER_GREATER
%left PLUS MINUS
%left STAR SLASH PERCENT
%right STAR_STAR
%left BANG TILDE
%left USIGN
%left PLUS_PLUS MINUS_MINUS
%right POST_MOD

/* very high precedence */
%left HIGH

                      
%% /* Productions */

/* Does this need emptiness productions? */
input_unit:
  simple_list simple_list_terminator	{ $1 }
;

input_script:
  compound_list	simple_list_terminator	{ $1 }
| NEWLINE				{ [] }
| EOF					{ [] }
;


list_terminator:
  SEMI		{ () }
| NEWLINE	{ () }
| EOF		{ () }
;

simple_list_terminator:
  NEWLINE	{ () }
| EOF		{ () }
;



/* sh words are a bit complicated, but for now, we can leave them as strings */
word:
  plain_word		{ $1 }
/* | key_word %prec WORD	{ $1 } */

plain_word:
  WORD			{ $1 }

/* key_word:
  IF %prec IDENT	{ "if" }
| THEN %prec IDENT	{ "then" }
| ELSE %prec IDENT	{ "else" }
| ELIF %prec IDENT	{ "elif" }
| FI %prec IDENT	{ "fi" }
| CASE %prec IDENT	{ "case" }
| ESAC %prec IDENT	{ "esac" }
| FOR %prec IDENT	{ "for" }
| SELECT %prec IDENT	{ "select" }
| WHILE %prec IDENT	{ "while" }
| UNTIL %prec IDENT	{ "until" }
| DO %prec IDENT	{ "do" }
| DONE %prec IDENT	{ "done" }
| FUNCTION %prec IDENT	{ "function" }
| COND %prec IDENT	{ $1 }			/ * word-splitting time * /
| IN %prec IDENT	{ "in" }
| BANG %prec IDENT	{ "!" }
| TIME %prec IDENT	{ "time" }
| TIMEOPT %prec IDENT	{ "-p" }
| LBRACE %prec IDENT	{ "{" }
| RBRACE %prec IDENT	{ "}" }
| LBRACKET %prec IDENT	{ "[" }
| RBRACKET %prec IDENT	{ "]" }
; */

word_list:
  word			{ [$1] }
| word word_list	{ $1 :: $2 }

/*assignment:
  IDENT EQUAL words	{ ($1, $3) }
;*/


redirection:
  RLESS word			{ match $1 with
				  | None -> RInput (0, $2) 
				  | Some n -> RInput (n, $2) } 
| RGREATER word			{ match $1 with
				  | None -> ROutput (1, $2)
				  | Some n -> ROutput (n, $2) }
| RGREATER_GREATER word		{ match $1 with 
				  | None -> RAppend (1, $2)
				  | Some n -> RAppend (n, $2) }

/* "Here" documents */
| RLESS_LESS word		{ match $1 with
				  | None -> RUntil (0, $2)
				  | Some n -> RUntil (n, $2) }
| RLESS_LESS_MINUS word		{ match $1 with
				  | None -> RIndent (0, $2) 
				  | Some n -> RIndent (n, $2) }

/* I'm not 100% sure what these are... */
| RLESS_LESS_LESS word		{ match $1 with 
				  | None -> RString (0, $2)
				  | Some n -> RString (n, $2) }

/* Duplication - folding number case with word case */
| RLESS_AND word		{ match $1 with 
				  | None -> RDupIn (0, $2)
				  | Some n -> RDupIn (n, $2) }
| RGREATER_AND word		{ match $1 with
				  | None -> RAmbig $2	(* blame csh *)
				  | Some n -> RDupOut (n, $2) }

/* Moving - defer, for later analysis 
  | LESS_AND word MINUS			{ RMoveIn (0, $2) }
  | GREATER_AND word MINUS		{ RMoveOut (1, $2) }
  | NUMBER LESS_AND word MINUS		{ RMoveIn ($1, $3) }
  | NUMBER GREATER_AND word MINUS	{ RMoveOut ($1, $3) } */

/* Closing - defer, as above
  | RLESS_AND_MINUS			{ RCloseIn 0 }
  | RGREATER_AND_MINUS			{ RCloseOut 1 }
  | RNUMBER LESS_AND_MINUS		{ RCloseIn $1 }
  | RNUMBER GREATER_AND_MINUS		{ RCloseOut $1 } */

/* csh-style double redirection */
| RAND_GREATER word		{ RErrOut $2 }

/* Bidirectional redirection */
| RLESS_GREATER word		{ match $1 with
				  | None -> RInOut (0, $2)
				  | Some n -> RInOut (n, $2) }

/* Forced output */
| RGREATER_BAR word		{ match $1 with
				  | None -> RForce (1, $2)
				  | Some n -> RForce (n, $2) }
;

redirection_list:
  redirection			{ [$1] }
| redirection redirection_list	{ $1 :: $2 }
;


/* commands and simple commands */
command:
  simple_command			{ CmdSimple $1 }
| shell_command				{ CmdShell ($1, []) }
| shell_command redirection_list	{ CmdShell ($1, $2) }
| function_def				{ let w, c = $1 in CmdFunDef (w, c) }
;

simple_command:
  argument_list				{ let a, w, r = $1 in
					  {sc_args = List.rev w;
					   sc_vars = List.rev a;
					   sc_redir = List.rev r} }
;


/* ADD ASSIGNMENT PROCESSING HERE */
argument_list:
  assign			{ let (asgn, _) = $1 in ([asgn], [], []) }
| word				{ ([], [$1], []) }
| redirection			{ ([], [], [$1]) }
| argument_list assign		{ let a, w, r = $1 in
				  match (w, $2) with
				    [], (asgn, _) -> (asgn :: a, [], r)
				  | _, ((i, TyScalar (_, u)), wo) ->
				    let eq = WString "=" :: u in
				    let s = match wo with
					    None -> eq
					  | Some wa ->
					    WLit "[" :: (wa @ (WLit "]" :: eq))
				    in
				    (a, (WString i :: s) :: w, r)
				  | _, ((_, TyArray _), _) ->
				    raise Parse_error }
| argument_list	word		{ let a, w, r = $1
				  in
				  (a, $2 :: w, r) }
| argument_list	redirection	{ let a, w, r = $1
				  in
				  (a, w, $2 :: r) }
;

/* TODO: CAPTURE ARRAY ARG SOMEHOW */
assign:
  ASSIGN_SCALAR			{ let i, so, w  = $1 in 
				  let ao, wo = match so with
					       None -> (None, None)
					     | Some s ->
					       (Some (parse_arith s),
						Some (parse_word s)) in
				  ((i, TyScalar (ao, w)), wo) }
| ASSIGN_ARRAY			{ let i, ws = $1 in ((i, TyArray ws), None) }


/* the built-ins - while and until are simple */
shell_command:
  for_command %prec FOR				{ let v, ws, s = $1 in
						  SFor (v, ws, s) } 
| case_command %prec CASE			{ let w, cs = $1 in
						  SCase (w, cs) }
| WHILE compound_list DO compound_list DONE	{ SWhile ($2, $4) }
| UNTIL compound_list DO compound_list DONE	{ SUntil ($2, $4) }
| select_command %prec SELECT			{ let v, ws, s = $1 in
						  SSelect (v, ws, s) }
| if_command %prec IF				{ let si, st, se = $1 in
						  SIf (si, st, se) }
| subshell					{ SSub $1 }
| group_command	%prec LBRACE			{ SGroup $1 }
| arith_command					{ SArith $1 }
| cond_command %prec COND			{ SCond $1 }
| arith_for_command %prec FOR			{ let a, s = $1 in
						  SArithFor (a, s) }
;


/* the different varieties of "for" */
for_command:
  FOR word for_body					{ ($2, None, $3) }
| FOR word SEMI for_body				{ ($2, None, $4) }
| FOR word newlines IN list_terminator for_body		{ ($2, Some [], $6) }
| FOR word newlines IN word_list list_terminator for_body
							{ ($2, Some $5, $7) }
;

arith_for_command:
  FOR arith_for_expr DO compound_list DONE		{ ($2, $4) }
| FOR arith_for_expr LBRACE compound_list RBRACE	{ ($2, $4) }
| FOR arith_for_expr list_terminator for_body		{ ($2, $4) }
;  

for_body:
  newlines DO compound_list DONE	{ $3 }
| newlines LBRACE compound_list RBRACE	{ $3 }

arith_expr_opt:
  				{ AWord ([WString "1"]) }
| arith_expr			{ $1 }

tri_arith_expr:
  arith_expr_opt SEMI arith_expr_opt SEMI arith_expr_opt	{ ($1, $3, $5) }

arith_for_expr:
  ARITH		{ parse_tri_arith $1 }


/* select, case, and patterns */
select_command:
  SELECT word select_body				{ ($2, None, $3) }
| SELECT word SEMI select_body				{ ($2, None, $4) }
| SELECT word newlines IN word_list list_terminator select_body
							{ ($2, Some $5, $7) }
;

select_body:
  newlines DO standard_list DONE	{ $3 }
| newlines LBRACE standard_list DONE	{ $3 }
;

case_command:
  CASE word newlines IN case_clause ESAC	{ ($2, $5) }
;

case_clause:
  newlines					{ [] }
| newlines patterned_list			{ [$2] }
| newlines patterned_list SEMI_SEMI case_clause	{ $2 :: $4 }
;

patterned_list:
  pattern RPAREN newlines		{ ($1, []) }
| pattern RPAREN compound_list		{ ($1, $3) }
| LPAREN pattern RPAREN newlines	{ ($2, []) }
| LPAREN pattern RPAREN compound_list	{ ($2, $4) }
;

pattern:
  word			{ [$1] }
| word PIPE pattern	{ $1 :: $3 }
;


/* if - is there a problem folding elif and else/if? */
if_command:
  IF compound_list THEN compound_list FI
			{ ($2, $4, []) }
| IF compound_list THEN compound_list ELSE compound_list FI
			{ ($2, $4, $6) }
| IF compound_list THEN compound_list elif_clause
			{ let i, t, e = $5
			  in
			  ($2, $4, make_fg (CmdShell (SIf (i, t, e), []))) }
;

elif_clause:
  ELIF compound_list THEN compound_list FI
			{ ($2, $4, []) }
| ELIF compound_list THEN compound_list ELSE compound_list FI
			{ ($2, $4, $6) }
| ELIF compound_list THEN compound_list elif_clause
			{ let i, t, e = $5
			  in
			  ($2, $4, make_fg (CmdShell (SIf (i, t, e), []))) }
;


/* subshells - is there more to this? */
subshell:
  LPAREN compound_list RPAREN	{ $2 }
;


/* simple grouping */
group_command:
  LBRACE compound_list RBRACE	{ $2 }
;


/* bash does these... differently */
arith_command: 
  ARITH		{ parse_arith $1 }
;

arith_expr:
  word					{ AWord $1 }
| LPAREN arith_expr RPAREN		{ $2 }
| arith_expr PLUS_PLUS %prec POST_MOD	{ AUn (OPostInc, $1) }
| arith_expr MINUS_MINUS %prec POST_MOD	{ AUn (OPostDec, $1) }
| PLUS_PLUS arith_expr			{ AUn (OPreInc, $2) }
| MINUS_MINUS arith_expr		{ AUn (OPreDec, $2) }
| MINUS arith_expr %prec USIGN		{ AUn (ONeg, $2) }
| PLUS arith_expr %prec USIGN		{ $2 }
| BANG arith_expr			{ AUn (OLogNot, $2) }
| TILDE arith_expr			{ AUn (OBitNot, $2) }
| arith_expr STAR_STAR arith_expr	{ ABin (OExp, $1, $3) }
| arith_expr STAR arith_expr		{ ABin (OTimes, $1, $3) }
| arith_expr SLASH arith_expr		{ ABin (ODiv, $1, $3) }
| arith_expr PERCENT arith_expr		{ ABin (OMod, $1, $3) }
| arith_expr PLUS arith_expr		{ ABin (OPlus, $1, $3) }
| arith_expr MINUS arith_expr		{ ABin (OMinus, $1, $3) }
| arith_expr LESS_LESS arith_expr	{ ABin (OShiftL, $1, $3) }
| arith_expr GREATER_GREATER arith_expr	{ ABin (OShiftR, $1, $3) }
| arith_expr LESS_EQUAL arith_expr	{ ABin (OCmp RLessEq, $1, $3) }
| arith_expr GREATER_EQUAL arith_expr	{ ABin (OCmp RGreaterEq, $1, $3) }
| arith_expr LESS arith_expr		{ ABin (OCmp RLess, $1, $3) }
| arith_expr GREATER arith_expr		{ ABin (OCmp RGreater, $1, $3) }
| arith_expr EQUAL_EQUAL arith_expr	{ ABin (OCmp REqual, $1, $3) }
| arith_expr BANG_EQUAL arith_expr	{ ABin (OCmp RNotEqual, $1, $3) }
| arith_expr AMP arith_expr		{ ABin (OBitAnd, $1, $3) }
| arith_expr CARROT arith_expr		{ ABin (OXor, $1, $3) }
| arith_expr PIPE arith_expr		{ ABin (OBitOr, $1, $3) }
| arith_expr AND_AND arith_expr		{ ABin (OLogAnd, $1, $3) }
| arith_expr OR_OR arith_expr		{ ABin (OLogOr, $1, $3) }
| arith_expr QUESTION arith_expr COLON arith_expr
					{ ATern ($1, $3, $5) }
| word EQUAL arith_expr			{ ASet ($1, None, $3) }
| word TIMES_EQUAL arith_expr		{ ASet ($1, Some OTimes, $3) }
| word DIV_EQUAL arith_expr		{ ASet ($1, Some ODiv, $3) }
| word MOD_EQUAL arith_expr		{ ASet ($1, Some OMod, $3) }
| word PLUS_EQUAL arith_expr		{ ASet ($1, Some OPlus, $3) }
| word MINUS_EQUAL arith_expr		{ ASet ($1, Some OMinus, $3) }
| word SHIFTL_EQUAL arith_expr		{ ASet ($1, Some OShiftL, $3) }
| word SHIFTR_EQUAL arith_expr		{ ASet ($1, Some OShiftR, $3) }
| word AND_EQUAL arith_expr		{ ASet ($1, Some OBitAnd, $3) }
| word XOR_EQUAL arith_expr		{ ASet ($1, Some OXor, $3) }
| word OR_EQUAL arith_expr		{ ASet ($1, Some OBitOr, $3) }
| arith_expr COMMA arith_expr		{ ASeq ($1, $3) }
;


/* same here */
cond_command: 
  COND				{ parse_cond $1 }
;

cond_expr:
  AFILE STRING			{ CUn (UFile FExists, parse_word $2) }
| BFILE STRING			{ CUn (UFile FBlock, parse_word $2) }
| CFILE STRING			{ CUn (UFile FChar, parse_word $2) }
| DFILE STRING			{ CUn (UFile FDir, parse_word $2) }
| EFILE STRING			{ CUn (UFile FExists, parse_word $2) }
| FFILE STRING			{ CUn (UFile FReg, parse_word $2) }
| GFILE STRING			{ CUn (UFile FSetGID, parse_word $2) }
| HFILE STRING			{ CUn (UFile FLink, parse_word $2) }
| KFILE STRING			{ CUn (UFile FSticky, parse_word $2) }
| PFILE STRING			{ CUn (UFile FPipe, parse_word $2) }
| RFILE STRING			{ CUn (UFile FRead, parse_word $2) }
| SFILE STRING			{ CUn (UFile FSize, parse_word $2) }
| TFD STRING			{ CUn (UTerm, parse_word $2) }
| UFILE STRING			{ CUn (UFile FSetUID, parse_word $2) }
| WFILE STRING			{ CUn (UFile FWrite, parse_word $2) }
| XFILE STRING			{ CUn (UFile FExec, parse_word $2) }
| OOFILE STRING			{ CUn (UFile FUserOwn, parse_word $2) }
| GGFILE STRING			{ CUn (UFile FGroupOwn, parse_word $2) }
| LLFILE STRING			{ CUn (UFile FLink, parse_word $2) }
| SSFILE STRING			{ CUn (UFile FSocket, parse_word $2) }
| NNFILE STRING			{ CUn (UFile FNewness, parse_word $2) }
| STRING NTFILE STRING		{ CBin (BFile FNewer, parse_word $1,
						      parse_word $3) }
| STRING OTFILE STRING		{ CBin (BFile FOlder, parse_word $1,
						      parse_word $3) }
| STRING EFFILE STRING		{ CBin (BFile FEqual, parse_word $1,
						      parse_word $3) }
| OPTNAME STRING		{ CUn (UOption, parse_word $2) }
| ZSTRING STRING		{ CUn (UZero, parse_word $2) }
| STRING			{ CUn (USize, parse_word $1) }
| NSTRING STRING		{ CUn (USize, parse_word $2) }
| STRING EQUAL STRING		{ CBin (BString REqual, parse_word $1,
							parse_word $3) }
| STRING EQUAL_EQUAL STRING	{ CBin (BString REqual, parse_word $1,
							parse_word $3) }
| STRING BANG_EQUAL STRING	{ CBin (BString RNotEqual, parse_word $1,
							   parse_word $3) }
| STRING LESS STRING		{ CBin (BString RLess, parse_word $1,
						       parse_word $3) }
| STRING GREATER STRING		{ CBin (BString REqual, parse_word $1,
							parse_word $3) }
| caarg OPEQ caarg		{ CArith (REqual, $1, $3) }
| caarg OPNE caarg		{ CArith (RNotEqual, $1, $3) }
| caarg OPLT caarg		{ CArith (RLess, $1, $3) }
| caarg OPLE caarg		{ CArith (RLessEq, $1, $3) }
| caarg OPGT caarg		{ CArith (RGreater, $1, $3) }
| caarg OPGE caarg		{ CArith (RGreaterEq, $1, $3) }
| cond_expr AND_AND cond_expr	{ CAnd ($1, $3) }
| cond_expr AFILE cond_expr %prec AND_AND
				{ CAnd ($1, $3) }
| cond_expr OR_OR cond_expr 	{ COr ($1, $3) }
| cond_expr OPTNAME cond_expr %prec OR_OR
				{ COr ($1, $3) }
| BANG cond_expr		{ CNot ($2) }
| LPAREN cond_expr RPAREN	{ $2 }
;

/* conditional arithmetic argument */
caarg:
  STRING		{ parse_arith $1 }
| LSTRING STRING	{ ALen (parse_word $2) }


/* functions */
function_def:
  word LPAREN RPAREN newlines function_body		{ ($1, $5) }
| FUNCTION word LPAREN RPAREN newlines function_body	{ ($2, $6) }
| FUNCTION word newlines function_body			{ ($2, $4) }
;

function_body:
  shell_command				{ CmdShell ($1, []) }
| shell_command redirection_list	{ CmdShell ($1, $2) }
;


/* sh has several syntactic lists of commands, all with subtle differences */
standard_list:
  newlines closed_list	{ $2 }
;

compound_list:
  standard_list		{ $1 }
| newlines open_list	{ $2 }
;

/* "list1" in bash - special processing for AMP? */
open_list:
  command_phrase %prec LOW /* I think */	{ [Fore $1] }
| command_phrase AMP newlines open_list		{ Back $1 :: $4 }
| command_phrase SEMI newlines open_list	{ Fore $1 :: $4 }
| command_phrase NEWLINE newlines open_list	{ Fore $1 :: $4 }
;

/* "list0" in bash - again, what about AMP? */
closed_list:
  command_phrase NEWLINE newlines		{ [Fore $1] }
| command_phrase SEMI newlines			{ [Fore $1] }
| command_phrase AMP newlines			{ [Back $1] }
| command_phrase AMP newlines closed_list	{ Back $1 :: $4 }
| command_phrase SEMI newlines closed_list	{ Fore $1 :: $4 }
| command_phrase NEWLINE newlines closed_list	{ Fore $1 :: $4 }
;

/* simple lists contain no newlines,  but may be empty - AMP as above */
simple_list:
					{ [] }
| command_phrase			{ [Fore $1] }
| command_phrase AMP simple_list	{ Back $1 :: $3 }
| command_phrase SEMI simple_list	{ Fore $1 :: $3 }


/* phrases use && and ||; newlines are fine anywhere */
command_phrase:
  pipeline_command					{ PSingle $1 }
| pipeline_command AND_AND newlines command_phrase	{ PAnd ($1, $4) }
| pipeline_command OR_OR newlines command_phrase	{ POr ($1, $4) }
;


/* at last, pipelines */
pipeline_command:
  pipeline			{ (DNormal, None, $1) }
| BANG pipeline			{ (DInvert, None, $2) }
| timespec pipeline		{ (DNormal, Some $1, $2) }
| timespec BANG pipeline	{ (DInvert, Some $1, $3) }
| BANG timespec pipeline	{ (DInvert, Some $2, $3) }
| timespec SEMI			{ (DNormal, Some $1, []) }
| timespec %prec HIGH		{ (DNormal, Some $1, []) }	/* see bash? */

pipeline:
  command				{ [$1] }
| command PIPE newlines pipeline	{ $1 :: $4 }

timespec:
  TIME		{ TmNormal }
| TIME TIMEOPT	{ TmPosix }


/* one or more newlines */
newlines:
  %prec LOW		{ () }
| NEWLINE newlines	{ () }
