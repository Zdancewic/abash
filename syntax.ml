(* an abstract syntax for sh *)

(* the most basic of base types *)

type number = int
type ident = string


(* base types for statements *)

type direction = 
  DNormal
| DInvert

type timespec = 
  TmNormal
| TmPosix


(* base types for words *)

(* +/-N not supported in current bash? *)
type dir_shortcut = 
  DHome of string option
| DCurrent
| DOld

type match_len =
  MShortest
| MLongest

type match_count =
  MSingle
| MMultiple


(* base types for arithmetic *)

type compare_op =
  REqual
| RNotEqual
| RLess
| RGreater
| RLessEq
| RGreaterEq

type unary_arith_op = 
  OPostInc
| OPostDec
| OPreInc
| OPreDec
| ONeg
| OLogNot
| OBitNot

type binary_arith_op =
  OExp
| OTimes
| OPlus
| OMinus
| ODiv
| OMod
| OShiftL
| OShiftR
| OBitAnd
| OXor
| OBitOr
| OLogAnd
| OLogOr
| OCmp of compare_op


(* base types for conditionals *)

type unary_file_op = 
  FExists
| FBlock
| FChar
| FDir
| FReg
| FSetGID
| FLink
| FSticky
| FPipe
| FRead
| FSize
| FSetUID
| FWrite
| FExec
| FUserOwn
| FGroupOwn
| FSocket
| FNewness

type binary_file_op =
  FNewer
| FOlder
| FEqual

type unary_cond_op =
  UTerm
| UOption
| UZero
| USize
| UFile of unary_file_op

type binary_cond_op =
  BFile of binary_file_op
| BString of compare_op


(* bash commands *)

type statement =
  Fore of phrase
| Back of phrase

and phrase = 
  PSingle of pipeline
| PAnd of pipeline * phrase
| POr of pipeline * phrase

and pipeline = direction * timespec option * command list

and command =
  CmdSimple of simple_command
| CmdShell of shell_command * redirect list
| CmdFunDef of word * command

and simple_command =
{
  sc_args : word list;
  sc_redir : redirect list;
  sc_vars : assign list
}

and shell_command =
  SFor of word * word list option * statement list
| SCase of word * case list
| SWhile of statement list * statement list
| SUntil of statement list * statement list
| SSelect of word * word list option * statement list
| SIf of statement list * statement list * statement list
| SSub of statement list
| SGroup of statement list
| SArith of arith
| SCond of condition
| SArithFor of (arith * arith * arith) * statement list

and case = pattern list * statement list

(* at least for now...? *)
and pattern = word

(* for later
and pattern =
  ...?
*)

and word = word_piece list

and word_piece =
  WString of string
| WRangeNum of number * number
| WRangeChar of char * char
| WSet of word list
| WDir of dir_shortcut
| WVar of var_ref
| WCmd of statement list
| WArith of arith
(* | WProcess of statement list 	-- currently not supported *)
| WPattern of pattern
| WLit of string
| WQuote of word

and var_id =
  VName of ident
| VSub of ident * arith
| VAllStr of ident	(* [*] *)
| VAllList of ident	(* [@] *)

and var_op =
  VValue
| VIndirect of var_op				(* ! - valid once,
						     no !..*/@ or #,
						     cancels assign *)
| VDefValue of word				(* :-	  *)
| VDefAssign of word				(* :=	  *)
| VDefError of word				(* :?	  *)
| VAlternate of word				(* :+	  *)
| VSubstring of arith * arith option		(* :|::	  *)
| VPrefStr					(* !*	  *)
| VPrefList					(* !@	  *)
| VIndices					(* ![*|@] *)
| VLength					(* #	  *)
| VPreTrunc of match_len * pattern		(* #|##   *)
| VPostTrunc of match_len * pattern		(* %|%%   *)
| VReplace of match_count * pattern * word	(* //|/// *)

and var_ref = var_id * var_op

and redirect = 
  RInput of number * word
| ROutput of number * word
| RAppend of number * word
| RUntil of number * word
| RIndent of number * word
| RString of number * word
| RDupIn of number * word
| RDupOut of number * word
| RMoveIn of number * word
| RMoveOut of number * word
| RInOut of number * word
| RForce of number * word
| RCloseIn of number
| RCloseOut of number
| RErrOut of word
| RAmbig of word

and assign = ident * sh_typed

and sh_typed =
  TyScalar of arith option * word
| TyArray of word list

and arith =
  AWord of word
(*|  ANum of number*)			(* an optimization *)
| ALen of word
| AUn of unary_arith_op * arith
| ABin of binary_arith_op * arith * arith
| ATern of arith * arith * arith
| ASet of word * binary_arith_op option * arith
| ASeq of arith * arith

and condition = 
  CUn of unary_cond_op * word
| CBin of binary_cond_op * word * word
| CArith of compare_op * arith * arith
| CAnd of condition * condition
| COr of condition * condition
| CNot of condition


(* the empty statement *)
let no_statement = Fore (PSingle (DNormal, None, []))

let make_fg c = [Fore (PSingle (DNormal, None, [c]))]
and make_bg c = [Back (PSingle (DNormal, None, [c]))]

let word_of_num n = [WString (string_of_int n)]

(* NOT ACCURATE FOR OCTAL/BINARY STRINGS! *)
let num_of_string = int_of_string
