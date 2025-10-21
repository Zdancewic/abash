open Syntax

(* escaping single-quoted strings - TODO *)

let needs_esc s = false
let esc_single s = s

(* indentations *)
let indent depth = "\n" ^ String.make (2*depth) ' '


(* auxillary printing functions *)
let un_num = string_of_int

let un_pdir = function
  DNormal -> ""
| DInvert -> "! "

let un_tspec = function
  TmNormal -> ""
| TmPosix -> "-p "

let un_dshort = function
  DHome None -> "~/"
| DHome (Some s) -> "~" ^ s ^ "/"
| DCurrent -> "~+"
| DOld -> "~-"

let un_len c l =
  let i = match l with 
    MShortest -> 1
  | MLongest -> 2
  in
  String.make i c

let un_count l =
  let i = match l with 
    MSingle -> 1
  | MMultiple -> 2
  in
  String.make i '/'

let un_comp_sym = function
  REqual -> " == "
| RNotEqual -> " != "
| RLess -> " < "
| RGreater -> " > "
| RLessEq -> " <= "
| RGreaterEq -> " >= "

let un_comp_en = function
  REqual -> " -eq "
| RNotEqual -> " -ne "
| RLess -> " -lt "
| RGreater -> " -gt "
| RLessEq -> " -le "
| RGreaterEq -> " -ge "

let un_un_aop s = function
  OPostInc -> s ^ "++"
| OPostDec -> s ^ "--"
| OPreInc -> "++" ^ s
| OPreDec -> "--" ^ s
| ONeg -> "-" ^ s
| OLogNot -> "!" ^ s
| OBitNot -> "~" ^ s

let un_bin_aop = function
  OExp -> " ** "
| OTimes -> " * "
| OPlus -> " + "
| OMinus -> " - "
| ODiv -> " / "
| OMod -> " % "
| OShiftL -> " << "
| OShiftR -> " >> "
| OBitAnd -> " & "
| OXor -> " ^ "
| OBitOr -> " | "
| OLogAnd -> " && "
| OLogOr -> " || "
| OCmp op -> un_comp_sym op

let un_un_fop = function
  FExists -> "-e "
| FBlock -> "-b "
| FChar -> "-c "
| FDir -> "-d "
| FReg -> "-f "
| FSetGID -> "-g "
| FLink -> "-h "
| FSticky -> "-k "
| FPipe -> "-p "
| FRead -> "-r "
| FSize -> "-s "
| FSetUID -> "-u "
| FWrite -> "-w "
| FExec -> "-x "
| FUserOwn -> "-O "
| FGroupOwn -> "-G "
| FSocket -> "-S "
| FNewness -> "-N "

let un_bin_fop = function
  FNewer -> " -nt "
| FOlder -> " -ot "
| FEqual -> " -ef "

let un_un_cop = function
  UTerm -> "-t "
| UOption -> "-o "
| UZero -> "-z "
| USize -> "-n "
| UFile op -> un_un_fop op

let un_bin_cop = function
  BFile op -> un_bin_fop op
| BString op -> un_comp_sym op


(* main unparse functions *)
let rec un_stmt depth = function
  Fore ph -> un_phrase depth ph
| Back ph -> un_phrase depth ph ^ " &"

and un_stmts depth stmts =
  String.concat (indent depth) (List.map (un_stmt (depth+1)) stmts)

and un_phrase depth = function
  PSingle pi -> un_pipe (depth + 1) pi
| PAnd (pi, ph) -> un_pipe (depth + 1) pi ^ "&& " ^ indent depth 
					        ^ un_phrase depth ph
| POr (pi, ph) -> un_pipe (depth + 1) pi ^ "|| " ^ indent depth
					       ^ un_phrase depth ph

and un_pipe depth (dir, tm, cmds) =
  let d = un_pdir dir and
      t = match tm with
	  None -> ""
	| Some ts -> "time " ^ un_tspec ts and
      c = String.concat " | " (List.map (un_cmd depth) cmds)
  in
  d ^ t ^ c

and un_cmd depth = function
  CmdSimple sc ->
    let v = String.concat " " (List.map (un_assign depth) sc.sc_vars) and
	a = un_words depth sc.sc_args and
	r = String.concat " " (List.map (un_redir depth) sc.sc_redir) in
    v ^ "  " ^ a ^ "  " ^ r
| CmdShell (sh, rs) ->
    let s = un_shell depth sh and
	r = String.concat " " (List.map (un_redir depth) rs) in
    indent (depth - 1) ^ s ^ "  " ^ r ^ indent (depth - 1)
| CmdFunDef (w, cmd) ->
    let i = un_word depth w and
	c = un_cmd depth cmd in
    indent (depth - 1) ^ "function " ^ i ^ " ()" ^ c ^ indent (depth - 1)

and un_shell depth = function
  SFor (w, wso, stmts) ->
  let i = un_word depth w and
      l = match wso with
	  None -> ""
	| Some ws -> " in " ^ un_words depth ws and
      s = un_stmts (depth + 1) stmts in
  "for " ^ i ^ l ^ indent depth ^ "do" ^ indent (depth + 1) ^ s
		 ^ indent depth ^ "done"
| SCase (w, cases) ->
  let i = un_word depth w and
      c = String.concat (indent depth) (List.map (un_case (depth + 1)) cases) in
  "case " ^ i ^ " in " ^ indent depth ^ c ^ indent depth ^ "esac"
| SWhile (gstmts, stmts) ->
  let g = un_stmts depth gstmts and
      s = un_stmts (depth + 1) stmts in
  "while " ^ g ^ indent depth ^ "do" ^ indent (depth + 1) ^ s
	       ^ indent depth ^ "done"
| SUntil (gstmts, stmts) ->
  let g = un_stmts depth gstmts and
      s = un_stmts (depth + 1) stmts in
  "until " ^ g ^ indent depth ^ "do" ^ indent (depth + 1) ^ s
	       ^ indent depth ^ "done"
| SSelect (w, wso, stmts) -> 
  let i = un_word depth w and
      l = match wso with
	  None -> ""
	| Some ws -> " in " ^ un_words depth ws and
      s = un_stmts (depth + 1) stmts in
  "select " ^ i ^ l ^ indent depth ^ "do" ^ indent (depth + 1) ^ s
		    ^ indent depth ^ "done"
| SIf (istmts, tstmts, estmts) -> 
  let i = un_stmts depth istmts and
      t = un_stmts (depth + 1) tstmts and
      e = match estmts with
	  [Fore (PSingle (DNormal, None, [CmdShell (SIf (i', t', e'), [])]))] ->
	  un_elif depth i' t' e'
	| _ -> "else" ^ indent (depth + 1) ^ un_stmts (depth + 1) estmts in
  "if " ^ i ^ indent depth ^ "then" ^ indent (depth + 1) ^ t
	^ indent depth ^ e ^ indent depth ^ "fi"
| SSub stmts -> "( " ^ un_stmts depth stmts ^ " )"
| SGroup stmts -> "{ " ^ un_stmts depth stmts ^ " }"
| SArith a -> "(( " ^ un_arith depth a ^ " ))"
| SCond c -> "[[ " ^ un_cond depth c ^ " ]]"
| SArithFor ((a1, a2, a3), stmts) ->
  let s1 = un_arith depth a1 and
      s2 = un_arith depth a2 and
      s3 = un_arith depth a3 and
      s = un_stmts (depth + 1) stmts in
  "for (( " ^ s1 ^ "; " ^ s2 ^ "; " ^ s3 ^ " ))" ^ indent depth ^ "do"
	    ^ indent (depth + 1) ^ s ^ indent depth ^ "done"

and un_case depth (pats, stmts) =
  let p = String.concat " | " (List.map (un_pat depth) pats) and
      s = un_stmts (depth + 1) stmts
  in
  "(" ^ p ^ ")" ^ indent depth ^ s

and un_elif depth istmts tstmts estmts = 
  let i = un_stmts depth istmts and
      t = un_stmts (depth + 1) tstmts and
      e = match estmts with
	  [Fore (PSingle (DNormal, None, [CmdShell (SIf (i', t', e'), [])]))] ->
	  un_elif depth i' t' e'
	| _ -> "else" ^ indent (depth + 1) ^ un_stmts (depth + 1) estmts in
  "elif " ^ i ^ indent depth ^ "then" ^ indent (depth + 1) ^ t
	  ^ indent depth ^ e ^ indent depth ^ "fi"

and un_pat p = un_word p

and un_word depth w = String.concat "" (List.map (un_wp depth) w)
and un_words depth ws = String.concat " " (List.map (un_word depth) ws)

and un_wp depth = function
  WString s -> s
| WRangeNum (n1, n2) -> Printf.sprintf "{%d..%d}" n1 n2
| WRangeChar (c1, c2) -> Printf.sprintf "{%c..%c}" c1 c2
| WSet ws -> "{" ^ String.concat "," (List.map (un_word depth) ws) ^ "}"
| WDir ds -> un_dshort ds
| WVar v -> un_var depth v
| WCmd stmts -> "$( " ^ un_stmts depth stmts ^ " )"
| WArith a -> "$(( " ^ un_arith depth a ^ " ))"
(* | WProcess stmts -> 			-- currently not supported *)
| WPattern pat -> un_pat depth pat
| WLit s ->
  let d, s = if needs_esc s then ("$", esc_single s) else ("", s)
  in d ^ "'" ^ s ^ "'"
| WQuote w -> "\"" ^ un_word depth w ^ "\""

and un_var depth (vid, op) =
  let i = match vid with
	  VName id -> id
	| VSub (id, a) -> id ^ "[" ^ un_arith depth a ^ "]"
	| VAllStr id -> id ^ "[*]"
	| VAllList id -> id ^ "[@]" and
      pre, post = un_vop depth op
  in
  "${" ^ pre ^ i ^ post ^ "}"

and un_vop depth = function
  VValue -> ("", "")
| VIndirect op ->
  let pre, post = un_vop depth op in
  ("!" ^ pre, post)
| VDefValue w -> ("", ":-" ^ un_word depth w)
| VDefAssign w -> ("", ":=" ^ un_word depth w)
| VDefError w -> ("", ":?" ^ un_word depth w)
| VAlternate w -> ("", ":+" ^ un_word depth w)
| VSubstring (a, ao) ->
  let s1 = ":" ^ un_arith depth a and
      s2 = match ao with
	   None -> ""
	 | Some a' -> ":" ^ un_arith depth a' in
  ("", s1 ^ s2)
| VPrefStr -> ("!", "*")
| VPrefList -> ("!", "@")
| VIndices -> ("!", "")
| VLength -> ("#", "")
| VPreTrunc (l, p) -> ("", un_len '#' l ^ un_pat depth p)
| VPostTrunc (l, p) -> ("", un_len '%' l ^ un_pat depth p)
| VReplace (l, p, w) ->
  ("", un_count l ^ un_pat depth p ^ "/" ^ un_word depth w)

and un_redir depth = function
  RInput (n, w) -> un_num n ^ "<" ^ un_word depth w
| ROutput (n, w) -> un_num n ^ ">" ^ un_word depth w
| RAppend (n, w) -> un_num n ^ ">>" ^ un_word depth w
| RUntil (n, w) -> un_num n ^ "<<" ^ un_word depth w
| RIndent (n, w) -> un_num n ^ "<<-" ^ un_word depth w
| RString (n, w) -> un_num n ^ "<<<" ^ un_word depth w
| RDupIn (n, w) -> un_num n ^ "<&" ^ un_word depth w
| RDupOut (n, w) -> un_num n ^ ">&" ^ un_word depth w
| RMoveIn (n, w) -> un_num n ^ "<&" ^ un_word depth w ^ "-"
| RMoveOut (n, w) -> un_num n ^ ">&" ^ un_word depth w ^ "-"
| RInOut (n, w) -> un_num n ^ "<>" ^ un_word depth w
| RForce (n, w) -> un_num n ^ ">|" ^ un_word depth w
| RCloseIn n -> un_num n ^ "<&-"
| RCloseOut n -> un_num n ^ ">&-"
| RErrOut w -> "&>" ^ un_word depth w
| RAmbig w -> ">&" ^ un_word depth w

and un_assign depth (id, ty) = id ^ un_ty depth ty

and un_ty depth = function
  TyScalar (ao, w) ->
  let pre = match ao with
	    None -> "="
	  | Some w -> "[" ^ un_arith depth w ^ "]=" in
  pre ^ un_word depth w
| TyArray ws -> "=( " ^ un_words depth ws ^ " )"

and un_arith depth = function
  AWord w -> un_word depth w
| ALen w -> "-l " ^ un_word depth w
| AUn (op, a) -> "(" ^ un_un_aop (un_arith depth a) op ^ ")"
| ABin (op, a1, a2) -> "(" ^ un_arith depth a1 ^ un_bin_aop op
			   ^ un_arith depth a2 ^ ")"
| ATern (a1, a2, a3) -> "(" ^ un_arith depth a1 ^ " ? " ^ un_arith depth a2
			    ^ " : " ^ un_arith depth a3 ^ ")"
| ASet (w, opo, a) ->
  let o = match opo with
	  None -> " "
	| Some op ->
	  let s = un_bin_aop op in
	  String.sub s 0 (String.length s - 1)
  in un_word depth w ^ o ^ "= " ^ un_arith depth a
| ASeq (a1, a2) -> "(" ^ un_arith depth a1 ^ ", " ^ un_arith depth a2 ^ ")"

and un_carith depth a =
  let s = un_arith depth a
  in
  match a with
    AWord _
  | ALen _ -> s
  | _ -> "$(( " ^ s ^ " ))"

and un_cond depth = function
  CUn (op, w) -> un_un_cop op ^ un_word depth w
| CBin (op, w1, w2) -> un_word depth w1 ^ un_bin_cop op ^ un_word depth w2
| CArith (op, a1, a2) -> un_carith depth a1 ^ un_comp_en op ^ un_carith depth a2
| CAnd (c1, c2) -> "(" ^ un_cond depth c1 ^ " && " ^ un_cond depth c2 ^ ")"
| COr (c1, c2) -> "(" ^ un_cond depth c1 ^ " || " ^ un_cond depth c2 ^ ")"
| CNot c -> "! " ^ un_cond depth c

(* start unparsing at depth 0 *)
let unparse stmts = un_stmts 0 stmts ^ "\n"
