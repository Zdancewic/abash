open Syntax
open Abstract
open Gnuopts
open Util

type context = (ident, command) Hashtbl.t *
	       (ident, abstract_word) Hashtbl.t *
	       (ident, abstract_word) Hashtbl.t option *
	       (ident, unit) Hashtbl.t list *
	       IDS.t

type var_map = (ident, (trust * IDS.t)) Hashtbl.t *
	       (ident, (expansion * IDS.t)) Hashtbl.t *
	       (ident, IDS.t) Hashtbl.t

(* initial hashtable sizes *)
let guess_function = 8
and guess_global = 16
and guess_local = 4
and guess_scope = 8

(* boring commands *)
let boring_default = ["echo"; "printf"; "tee"; "log_begin_msg"; "log_end_msg";
		      "log_action_begin_msg"; "log_action_end_msg";
		      "log_success_msg"]


(* extremely simple (partial) arithmetic evaluation *)
let power =
  let rec pow acc i = function
    0 -> acc
  | j when j < 0 -> 
    pwarning "exponent less than 0 (evaluating to 0)";
    0
  | j -> pow (i * acc) i (j - 1)
  in
  pow 1

let eval_cmp = function
  REqual -> ( = )
| RNotEqual -> ( <> )
| RLess -> ( < )
| RGreater -> ( > )
| RLessEq -> ( <= )
| RGreaterEq -> ( >= )

let eval_un = function
  OPostInc | OPreInc -> succ
| OPostDec | OPreDec -> pred
| ONeg -> ( ~- )
| OLogNot -> (function 0 -> 1 | _ -> 0)
| OBitNot -> lnot

let eval_bin = function
  OExp -> power
| OTimes -> ( * )
| OPlus -> ( + )
| OMinus -> ( - )
| ODiv -> ( / )
| OMod -> ( mod )
| OShiftL -> ( lsl )
| OShiftR -> ( asr )
| OBitAnd -> ( land )
| OXor -> ( lxor )
| OBitOr -> ( lor )
| OLogAnd -> (fun i j -> match i with 0 -> i | _ -> j)
| OLogOr -> (fun i j -> match i with 0 -> j | _ -> i)
| OCmp cmp -> (fun i j -> if eval_cmp cmp i j then 1 else 0)


(* context functions *)

let empty_ctx () = (Hashtbl.create guess_function,
		    Hashtbl.create guess_global,
		    None, [], make_set boring_default)

let bind_fn (fctx, _, _, _, _) id cmd = Hashtbl.replace fctx id cmd
let bind_var (_, gctx, lctxo, stk, _) id aw =
  let aw' = remove_quotes aw in
  let tbl = match lctxo with
	    None -> gctx
	  | Some lctx ->
	    if Hashtbl.mem lctx id then lctx else gctx
  in
  begin match stk with
    [] -> ()
  | htbl :: _ ->
    if try Hashtbl.find tbl id <> aw with Not_found -> true
    then Hashtbl.replace htbl id ()
  end;
  Hashtbl.replace tbl id aw'

let bind_local (_, _, lctxo, stk, _) id aw = match lctxo with
  None -> pwarning "invalid reference to local %s" id
| Some lctx -> 
  begin match stk with 
    [] -> ()
  | htbl :: _ ->
    if try Hashtbl.find lctx id <> aw with Not_found -> true
    then Hashtbl.replace htbl id ()
  end;
  Hashtbl.replace lctx id (remove_quotes aw)

(* HACKISH USE OF Quote; SHOULD HAVE SEPARATE ARRAY CONTEXTS *)
let bind_array ctx id aws =
  let bind_single aw (i, l) =
    bind_var ctx (id ^ "[" ^ string_of_int i ^ "]") (Quote (aw, Empty));
    (i + 1, join bot (label_word aw))
  and bind_multi aws (_, lprev) =
    let aw = Unknown (List.fold_left (fun l aw -> join l (label_word aw))
				     lprev aws) in
    bind_var ctx (id ^ "[*]") aw;
    bind_var ctx (id ^ "[@]") aw;
    (-1, top)
  in
  ignore (abs_foldl bind_single bind_multi (0, bot) aws)


let get_fn (fctx, _, _, _, _) id = Hashtbl.find fctx id

(* THIS SHOULD BE EXTENDED TO ARRAYS *)
let get_aw (_, gctx, lctxo, stk, _) id = 
  try let idx = int_of_string id in
      if idx <= 0 then raise (Failure "non-positive integer") else
      let tbl = match lctxo with
		None -> gctx
	      | Some lctx -> lctx in
      try Hashtbl.find tbl id
      with Not_found ->
      try let aw = Hashtbl.find tbl "*" in
	  if ambiguous aw then Unknown (label_word aw) else Empty
      with Not_found -> Env (id, Empty)
  with _ ->
  try let aw = match lctxo with
	       None -> Hashtbl.find gctx id
	     | Some lctx ->
	       try Hashtbl.find lctx id
	       with
		 Not_found -> Hashtbl.find gctx id
      in
      if List.exists (fun t -> Hashtbl.mem t id) stk 
      then
	let (t, e, vs) = label_word aw in
	Unknown (t, e, IDS.add id vs)
      else
	aw
  with
    Not_found -> 
    match get_env id with
      Unknown _ -> Env (id, Empty)
    | aw -> aw

let get_var ctx id = split_word (get_aw ctx id)

let get_quoted ctx id aw = Quote (get_aw ctx id, aw)


(* more on arrays *)
let get_arb_elt ctx id =
  let name = id ^ "[*]" in
  let arr_aw = match get_quoted ctx name Empty with
	       Quote (Env (n, Empty), _) when n = name -> Env (id, Empty)
	     | Quote (aw, _) -> aw
	     | _ -> raise (Failure "quote returned non-quote") in
  let (t, (_, evs), vs) = label_word arr_aw in
  Unknown (t, (Any, evs), vs)

(* NEED ELEMENT BINDING FUNCTION MORE CAREFUL WITH */@ (AND VICE-VERSA) *)
let bind_elt ctx array_id idxo aw =
  begin match idxo with
    None -> ()
  | Some idx ->
    let id = array_id ^ "[" ^ (string_of_int idx) ^ "]" in
    bind_var ctx id aw
  end;
  let star_id = array_id ^ "[*]" in
  let array_aw = match get_aw ctx star_id with
		 Env (array_id, Empty) -> Unknown bot
	       | aaw -> aaw in
  let aw' = Unknown (join (label_word aw) (label_word array_aw))
  in
  bind_var ctx star_id aw';
  bind_var ctx (array_id ^ "[@]") aw'


let copy_ctx (fctx, gctx, lctxo, stk, b) =
  let lctxo' = match lctxo with
	       None -> None
	     | Some lctx -> Some (Hashtbl.copy lctx)
  in
  (Hashtbl.copy fctx, Hashtbl.copy gctx, lctxo', List.map Hashtbl.copy stk, b)

let fun_ctx (fctx, gctx, _, stk, b) =
  (fctx, gctx, Some (Hashtbl.create guess_local), stk, b)

let push_ctx (ftbl, gtbl, ltbl, stk, b) =
  (ftbl, gtbl, ltbl, Hashtbl.create guess_scope :: stk, b)

let pop_ctx (_, _, _, stk, _) = match stk with
  [] -> IDS.empty (*raise (Failure "popped empty context")*)
| h :: _ -> Hashtbl.fold (fun id _ s -> IDS.add id s) h IDS.empty

let update_stack (ftbl, gtbl, ltbl, _, b) (_, _, _, stk, _) =
  (ftbl, gtbl, ltbl, stk, b)

let merge_table tbl1 tbl2 err =
  let merge id aw =
    let aw' = try Hashtbl.find tbl1 id
	      with Not_found -> Env (id, Empty) in
    if not (Hashtbl.mem tbl1 id) then err id;
    Hashtbl.replace tbl1 id (join_word aw aw')
  and default id aw =
    if not (Hashtbl.mem tbl2 id)
    then begin
      err id;
      Hashtbl.replace tbl1 id (join_word aw (Env (id, Empty)))
    end
  in
  Hashtbl.iter merge tbl2;
  Hashtbl.iter default tbl1

let merge_ctx (fctx1, gctx1, lctxo1, stk1, _)
	      (fctx2, gctx2, lctxo2, stk2, _)=
  if fctx1 <> fctx2
  then pwarning "can't merge function contexts";
  merge_table gctx1 gctx2 (fun _ -> ());
  begin match lctxo1, lctxo2 with
    Some lctx1, Some lctx2 ->
    merge_table lctx1 lctx2
		(fun s -> pwarning "local %s not on all paths" s)
  | _, _ -> ()
  end;
  try List.iter2 (fun tbl1 tbl2 ->
		  Hashtbl.iter (Hashtbl.replace tbl1) tbl2)
		 stk1 stk2
  with Invalid_argument _ ->
       perror "loop stacks of uneven length"

let update_table ctx tbl = Hashtbl.iter (bind_var ctx) tbl

let update_ctx ((fctx1, _, _, stk1, _) as ctx1)
	       (fctx2, gctx2, lctxo2, stk2, _) =
  if fctx1 <> fctx2
  then pwarning "can't update function contexts";
  update_table ctx1 gctx2;
  begin match lctxo2 with
    None -> ()
  | Some lctx2 -> update_table ctx1 lctx2
  end;
  try List.iter2 (fun tbl1 tbl2 ->
		  Hashtbl.iter (Hashtbl.replace tbl1) tbl2)
		 stk1 stk2
  with Invalid_argument _ ->
       perror "loop stacks of uneven length"

let partial_update_ctx ((fctx1, _, _, stk1, _) as ctx1)
		       ((fctx2, _, _, stk2, _) as ctx2) ids =
  if fctx1 <> fctx2
  then
    pwarning "can't update function contexts, even partially";
  List.iter (fun id -> bind_var ctx1 id (get_aw ctx2 id)) ids;
  try List.iter2 (fun tbl1 tbl2 ->
		  List.iter (fun id ->
			     if Hashtbl.mem tbl2 id
			     then Hashtbl.replace tbl1 id ())
			    ids)
		 stk1 stk2
  with Invalid_argument _ ->
       perror "loop stacks of uneven length"

let unfun_ctx ((_, _, lctxo, _, _) as ctx1) (fctx2, gctx2, _, stk2, b) =
  let ctx2 = (fctx2, gctx2, lctxo, stk2, b)
  in
  update_ctx ctx1 ctx2


(* in reality this would be do actual path lookup *)
let path_lookup ctx s =
  try
    let idx = String.rindex s '/' + 1 in
    String.sub s idx (String.length s - idx)
  with
    _ -> s


(* should we or shouldn't we just ignore this command? *)
let is_boring (_, _, _, _, b) name = IDS.mem name b

let is_boring_cmd ctx = function
  CmdSimple {sc_redir = []; sc_args = exe :: _} ->
  let str = path_lookup ctx (string_of_words [exe])
  in
  is_boring ctx str
| _ -> false

let non_trivial (fctx, gctx, lctx0, stk, _) =
  (fctx, gctx, lctx0, stk, IDS.empty)


(* Variable maps are like contexts, but for labels, not abstract words.
   They are also updated in pieces, hence the structure *)
let empty_vm () =
  (Hashtbl.create guess_scope,	(* trust values *)
   Hashtbl.create guess_scope,	(* expansion values *)
   Hashtbl.create guess_scope	(* fix point variables, (linked to trust) *))

let bind_trust (tmap, _, fmap) id (t, _, vs) =
  Hashtbl.add tmap id t;
  Hashtbl.add fmap id vs

let bind_exp (_, emap, _) id (_, e, _) =
  Hashtbl.add emap id e

let get_label (tmap, emap, vmap) id =
  (Hashtbl.find tmap id, Hashtbl.find emap id, Hashtbl.find vmap id)

let has_trust (tmap, _, _) = Hashtbl.mem tmap
let has_exp (_, emap, _) = Hashtbl.mem emap


(* update contexts with conditional pruning *)
let pipe_failed ctx _ = copy_ctx ctx
let pipe_passed ctx _ = copy_ctx ctx

let stmts_failed ctx _ = copy_ctx ctx
let stmts_passed ctx _ = copy_ctx ctx

let neg_dir = function
  DNormal -> DInvert
| DInvert -> DNormal

let rec neg_phrase = function
  PSingle (d, t, c) -> PSingle (neg_dir d, t, c)
| PAnd ((d, t, c), ph) -> POr ((neg_dir d, t, c), neg_phrase ph)
| POr ((d, t, c), ph) -> PAnd ((neg_dir d, t, c), neg_phrase ph)

let rec negate = function
  [] -> []
| [stmt] -> 
  begin match stmt with
    Fore ph -> [Fore (neg_phrase ph)]
  | Back ph -> [Back (neg_phrase ph)]
  end
| hstmt :: tstmts -> hstmt :: negate tstmts

let spec_ctx_pats ctx aws e pats = ctx


(* simple analysis *)
let rec an_stmt ctx = function
  Fore ph -> an_phrase ctx ph
| Back ph -> an_phrase ctx ph

and an_stmts ctx stmts =
  List.fold_left (fun acs stmt -> acs @ (an_stmt ctx stmt)) [] stmts

and an_phrase ctx = function
  PSingle pi -> an_pipe ctx pi
| PAnd (pi, ph) -> let acs1 = an_pipe ctx pi in
		   let ctx' = pipe_passed ctx pi in
		   let acs2 = an_phrase ctx' ph in
		   merge_ctx ctx ctx';
		   acs1 @ acs2
| POr (pi, ph) -> let acs1 = an_pipe ctx pi in
		  let ctx' = pipe_failed ctx pi in
		  let acs2 = an_phrase ctx' ph in
		  merge_ctx ctx ctx';
		  acs1 @ acs2

and an_pipe ctx (d, t, cmds) = match cmds with
  [] -> []
| hcmd :: tcmds ->
  let ctx' = if List.for_all (is_boring_cmd ctx) tcmds
	     then ctx
	     else non_trivial ctx in
  an_cmd ctx' hcmd @ an_pipe ctx (d, t, tcmds)

and an_cmd ctx = function
  CmdSimple sc ->
  let ctx' = match sc.sc_redir with
	     [] -> ctx
	   | _ -> non_trivial ctx in
  an_simple ctx' sc
| CmdShell (sh, _) -> an_shell ctx sh
| CmdFunDef (w, cmd) ->
  let fid = id_of_word w in
  begin match ctx with
    (_, _, Some _, _, _) ->
    pwarning "function %s not defined globally" fid
  | _ -> ()
  end;
  bind_fn ctx fid cmd;
  []

and an_simple ctx { sc_vars = vars; sc_args = args } = 
  let ctx0 = copy_ctx ctx in
  let acs0 = List.fold_left (fun acs var -> acs @ an_assign ctx0 var) [] vars in
  let acs1, aws = an_words ctx0 args in
  match aws with
    [] -> update_ctx ctx ctx0; acs0 @ acs1
  | awh :: awt ->
    (* ctx, NOT ctx0 - BASH DOES NOT WORK THIS (using ctx0) WAY GOODNIGHT!
       ...BUT CTX0 WOUD BE USED FOR ACTUAL ENVIRONMENT PASSING *)
    let acs2 = match extract_prefix awh with
	       (s, Empty) ->
	       begin
		 try an_fun ctx s awt
		 with Not_found ->
		 try an_builtin ctx s awt ctx
		 with Not_found ->
		   let name = path_lookup ctx s in
		   if is_boring ctx name
		   then []
		   else an_exec ctx (Lit (s, Empty)) awt
	       end
	     | (s, awh') ->
	       if unknown awh' then pwarning "unknown execution: %s"
					      (string_of_words args);
	       an_exec ctx (append_word (Lit (s, Empty)) awh') awt
    in
    acs0 @ acs1 @ acs2

and an_assign ctx (id, ty) =
  match ty with
    TyScalar (ao, w) ->
    let bind, acs0 = match ao with
	       None -> (bind_var ctx id, [])
	     | Some a ->
	       let aacs = an_arith ctx a in
	       let idx = eval_arith ctx a in
	       (bind_elt ctx id idx, aacs)
    in
    let (acs1, aws) = an_quote ctx w in
    let aw = merge_ifs aws in
    bind aw;
    acs0 @ acs1
  | TyArray ws ->
    let (acs, aws) = an_words ctx ws in
    bind_array ctx id aws;
    acs

and an_fun ctx id aws =
  let cmd = get_fn ctx id and
      ctx' = fun_ctx ctx in
  bind_local ctx' ("*") Empty;
  bind_local ctx' ("@") Empty;
  ignore (abs_foldl
	   (fun aw arg -> bind_local ctx' (string_of_int arg) aw; arg + 1)
	   (fun aws arg -> let aw = join_words aws in
			   bind_local ctx' ("*") aw;
			   bind_local ctx' ("@") aw;
			   -1)
	   1 aws);
  let acs = an_cmd ctx' cmd in
  unfun_ctx ctx ctx';
  acs

(* ADD OTHER RELEVANT BUILTINS HERE - FOR EXAMPLE: alias, getopts *)
and an_builtin ctx name aws ctx_orig = match name with
  "builtin" ->
  begin match aws with
    [] -> []
  | awh :: awt ->
    match extract_prefix awh with
      (s, Empty) -> an_builtin ctx s awt ctx_orig	(* approx. *)
    | (_, _) ->
      pwarning "non-constant argument %s to builtin, treating as normal command"
	       (string_of_aw awh);
      an_exec ctx awh awt
  end
| "command" ->
  let is_flag = is_opt_from "pVv" in
  let aws' = ignore_opts (extract_args name is_flag nothing aws) in
  begin match aws' with
    [] -> []
  | awh :: awt ->
    match extract_prefix awh with
      (s, Empty) -> an_builtin ctx s awt ctx_orig	(* approx. *)
    | (_, _) -> 
      pwarning "non-constant argument %s to command builtin" (string_of_aw awh);
      an_exec ctx awh awt
  end
| "declare" | "typeset" ->
  let is_flag = is_opt_from "afFirtxp" in
  let aws' = ignore_opts (extract_args name is_flag nothing aws) in
  begin match ctx_orig with
    (_, _, None, _, _) -> apply_assign_args (bind_var ctx_orig) aws'
  | (_, _, Some _, _, _) ->
    apply_assign_args (bind_local ctx_orig) aws';
    List.iter (fun v -> bind_local ctx_orig v (get_quoted ctx_orig v Empty))
	      (extract_ident_args aws')
  end;
  []
| "enable" ->
  pwarning "`enable' builtin currently unsupported";
  []
| "eval" -> pwarning "`eval' builtin currently unsupported";
  []
| "exec" ->
  let is_flag = is_opt_from "cl" and
      is_carrier = ((=) "-a") in
  let aws' = ignore_opts (extract_args name is_flag is_carrier aws) in
  begin match aws' with
    [] -> []
  | awh :: awt -> an_exec ctx awh awt
  end
| "export" ->
  let is_flag = is_opt_from "fnp" in
  let args = extract_args name is_flag nothing aws in
  let aws' = ignore_opts args in 
  if has_opt "-p" args || has_opt "-f" args || has_opt "-n" args
  then () 						(* approx *)
  else begin
    apply_assign_args (bind_var ctx_orig) aws';
    partial_update_ctx ctx_orig ctx (extract_ident_args aws')
  end;
  []
| "local" ->
  let is_flag = is_opt_from "afFirtxp" in
  let aws' = ignore_opts (extract_args name is_flag nothing aws) in
  apply_assign_args (bind_local ctx_orig) aws';
  List.iter (fun v -> bind_local ctx_orig v (get_quoted ctx_orig v Empty))
	    (extract_ident_args aws');
  []
| "read" ->
  let is_flag = is_opt_from "ers" and
      is_carrier = is_opt_from "utapnd" in
  let args = extract_args name is_flag is_carrier aws in
  begin match get_opt "-a" args with
    None ->
    let aws' = ignore_opts args in
    List.iter (fun v -> bind_var ctx_orig v (Unknown top))
	      (extract_ident_args aws')
  | Some aw ->
    let (array, aw_err) = extract_prefix aw in
    bind_array ctx_orig array [(Unknown top)];
    match aw_err with
      Empty -> ()
    | _ -> pwarning "array `%s' ambiguous in read builtin" (string_of_aw aw)
  end;
  []
| "set" -> pwarning "`set' builtin currently unsupported";
  []
| "shift" -> pwarning "`shift' builtin currently unsupported";
  []
| "unset" ->
  let is_flag = is_opt_from "fv" in
  let aws' = ignore_opts (extract_args name is_flag nothing aws) in
  List.iter (fun v -> bind_var ctx_orig v (Lit ("", Empty)))
	    (extract_ident_args aws');
  []
| _ -> raise Not_found

and an_exec ctx aw aws =
  [(aw, aws)]

and an_shell ctx = function
  SFor (w, wso, stmts) ->
  let id = id_of_word w and
      (acs, aws) = match wso with
		    None -> ([], [Unknown (label_env "@")])
		  | Some ws -> an_words ctx ws in
  acs @ an_for ctx id aws stmts
| SCase (w, cases) ->
  let acs, aws, e = an_word ctx w in
  let acls, ctxs = List.split (List.map (an_case ctx aws e) cases) in
  List.iter (merge_ctx ctx) ctxs;
  acs @ List.flatten acls
| SWhile (gstmts, stmts) -> an_loop ctx gstmts stmts
| SUntil (gstmts, stmts) -> an_loop ctx (negate gstmts) stmts
| SSelect (w, wso, stmts) ->
  let id = id_of_word w and
      (acs, aws) = match wso with
		   None -> ([], [Unknown (label_env "@")])
		 | Some ws -> an_words ctx ws in
  acs @ an_select ctx id aws stmts
| SIf (istmts, tstmts, estmts) ->
  let i = an_stmts ctx istmts and
      ctx' = copy_ctx ctx in
  let t = an_stmts ctx tstmts and
      e = an_stmts ctx' estmts in
  merge_ctx ctx ctx';
  i @ t @ e
| SSub stmts -> an_stmts (copy_ctx ctx) stmts
| SGroup stmts -> an_stmts ctx stmts
| SArith a -> an_arith ctx a
| SCond c -> an_cond ctx c
| SArithFor ((a1, a2, a3), stmts) ->
  let acs1 = an_arith ctx a1 and
      gstmts = make_fg (CmdShell (SArith (AUn (OLogNot, a2)), [])) and
      stmts' = stmts @ make_fg (CmdShell (SArith a3, [])) in
  acs1 @ an_loop ctx gstmts stmts'

(* analyzing to a fix point *)
and create_graph () =
  (Hashtbl.create guess_scope, Hashtbl.create guess_scope)

and populate_graph vars (tgraph, egraph) id aw =
  let rec extract_vars = function
    Empty -> (IDS.empty, IDS.empty)
  | Unknown (_, _, ids) ->
    let vids = IDS.inter vars ids in
    (vids, vids)
  | Lit (_, aw) -> extract_vars aw
  | Env (_, aw) -> extract_vars aw
  | Quote (aw1, aw2) ->
    let (tids1, _) = extract_vars aw1 and
	(tids2, eids) = extract_vars aw2 in
    (IDS.union tids1 tids2, eids)
  in
  if IDS.mem id vars
  then begin
    let (tids, eids) = extract_vars aw in
    Hashtbl.add tgraph id (aw, tids);
    Hashtbl.add egraph id (aw, eids)
  end

and fix_graph vars (tgraph, egraph) =
  let vmap = empty_vm () in
  let rec fix_node (test, set) graph seen node (aw, edges) =
    let fix_edge s edge =
      fix_node (test, set) graph s edge (Hashtbl.find graph edge) in
    if not (test vmap node) then
      if IDS.mem node seen then set vmap node top
      else if IDS.is_empty edges then set vmap node (label_word aw)
      else begin
	IDS.iter (fix_edge (IDS.add node seen)) edges;
	let aw' = fix_word (vars, vmap) aw in
	set vmap node (label_word aw')
      end
  in
  Hashtbl.iter (fix_node (has_trust, bind_trust) tgraph IDS.empty) tgraph;
  Hashtbl.iter (fix_node (has_exp, bind_exp) egraph IDS.empty) egraph;
  vmap

and fix_ctx vars (_, gctx, lctxo, _, _) =
  let graph = create_graph () in
  begin match lctxo with
    None -> ()
  | Some lctx -> Hashtbl.iter (populate_graph vars graph) lctx
  end;
  Hashtbl.iter (populate_graph vars graph) gctx;
  let vmap = fix_graph vars graph in
  let correct tbl id aw =
    Hashtbl.replace tbl id (fix_word (vars, vmap) aw)
  in
  begin match lctxo with
    None -> ()
  | Some lctx -> Hashtbl.iter (correct lctx) lctx
  end;
  Hashtbl.iter (correct gctx) gctx;
  vmap

and fix_label f (vars, vmap) (t, e, ids) =
  let fix_join id (t', e', vs) =
    let vs' = IDS.diff vs vars in
    try f (t', e', vs') (get_label vmap id)
    with Not_found -> (t', e', vs')
  in
  IDS.fold fix_join ids (t, e, IDS.empty)

and fix_word vv = function
  Empty -> Empty
| Unknown l -> Unknown (fix_label join vv l)
| Lit (s, aw) -> Lit (s, fix_word vv aw)
| Env (id, aw) -> Env (id, fix_word vv aw)
| Quote (aw1, aw2) -> Quote (fix_quote vv aw1, fix_word vv aw2)

and fix_quote vv aw =
  let join_left (t1, e, vs1) (t2, _, vs2) =
    (join_trust t1 t2, e, join_set vs1 vs2)
  in match aw with
    Empty -> Empty
  | Unknown l -> Unknown (fix_label join_left vv l)
  | Lit (s, aw) -> Lit (s, fix_quote vv aw)
  | Env (id, aw) -> Env (id, fix_quote vv aw)
  | Quote (aw1, aw2) -> Quote (fix_quote vv aw1, fix_quote vv aw2)

and fix_cmd vv (aw, aws) =
  (fix_word vv aw, List.map (fix_word vv) aws)

and an_fix ctx upkeep stmts =
  let ctx' = push_ctx (copy_ctx ctx) in
  let _ = an_stmts ctx' stmts in
  let ctx'' = update_stack ctx ctx' in
  upkeep ();
  let acs = an_stmts ctx'' stmts in
  let vars = pop_ctx ctx'' in
  let vmap = fix_ctx vars ctx''
  in
  List.map (fix_cmd (vars, vmap)) acs

(* WE CAN _OFTEN_ SET e=exp_one, BUT NOT ALWAYS *)
and an_for ctx id aws stmts = match aws with
  [] -> []
| awh :: awt ->
  let ctx' = copy_ctx ctx in
  let single aw acs =
    bind_var ctx' id aw;
    acs @ an_stmts ctx' stmts
  in
  let multi aws acs = 
    let (t, e, v) = label_word (join_words aws) in
    let awj = Unknown (t, e, v) in
    bind_var ctx' id awj;
    acs @ an_fix ctx' (fun _ -> bind_var ctx' id awj) stmts
  in
  let lh = label_word awh in
  let acs = if List.for_all (fun aw -> label_word aw = lh) awt
	    then multi aws []		(* eliminate boring repetition *)
	    else abs_foldl single multi [] aws in
  merge_ctx ctx ctx';
  acs
 
and an_case ctx aws e (pats, stmts) =
  let ctx' = spec_ctx_pats (copy_ctx ctx) aws e pats
  in
  (an_stmts ctx' stmts, ctx')

and an_loop ctx gstmts stmts =
  let gacs0 = an_stmts ctx gstmts in
  let ctx0 = stmts_passed ctx gstmts in
  let acsn = an_fix ctx0 (fun _ -> ()) (stmts @ gstmts)
  in
  merge_ctx ctx ctx0;
  gacs0 @ acsn

and an_select ctx id aws stmts = 
  let ctx' = copy_ctx ctx and
      awj = join_words aws in
  let acs = an_fix ctx' (fun _ -> bind_var ctx' id awj) stmts
  in
  merge_ctx ctx ctx';
  acs 

(* THESE FUNCTIONS SHOULD BE MERGED OR SOMETHING *)
and an_arith ctx = function
  AWord w -> let acs, _, _ = an_word ctx w in acs
| ALen w -> let acs, _, _ = an_word ctx w in acs

(* INC/DEC HANDLING NEEDED *)
| AUn (_, a) -> an_arith ctx a

(* SHORT CIRCUIT EVALUATION NEEDED *)
| ABin (_, a1, a2) -> an_arith ctx a1 @ an_arith ctx a2
| ATern (a1, a2, a3) -> an_arith ctx a1 @ an_arith ctx a2 @ an_arith ctx a3

| ASet (w, op, a) ->
  let wacs, aws, _ = an_word ctx w and
      aacs = an_arith ctx a in
  begin match aws with
    [aw] -> 
    begin match extract_prefix aw with
      id, Empty ->
      let rhs = eval_arith ctx a in
      let ans_opt = match op, rhs with
		    None, _ -> rhs
		  | _, _ -> None in
      let ans_aw = match ans_opt with
		   None -> Unknown uone
		 | Some i -> Lit (string_of_int i, Empty) in
      bind_var ctx id ans_aw
    | _, _ -> 
      pwarning "arith expression assigns to non-constant `%s'" (string_of_aw aw)
    end
  | _ ->
    pwarning "arith expression assigns to non-singleton `%s'"
	     (String.concat " " (List.map string_of_aw aws))
  end;
  wacs @ aacs
| ASeq (a1, a2) -> an_arith ctx a1 @ an_arith ctx a2

and eval_arith ctx = function
  AWord w ->
  let _, aws, _ = an_word ctx w in
  begin match aws with
    [aw] -> 
    begin match extract_prefix aw with
      s, Empty ->
      begin try Some (num_of_string s)
	    with _ -> None
      end
    | _, _ -> None
    end
  | _ -> None
  end
| ALen w ->
  let _, aws, _ = an_word ctx w in
  begin match aws with
    [aw] -> 
    begin match extract_prefix aw with
      s, Empty -> Some (String.length s)
    | _, _ -> None
    end
  | _ -> None
  end
| AUn (op, a) ->
  begin match eval_arith ctx a with
    Some i -> Some (eval_un op i)
  | None -> None
  end
| ABin (op, a1, a2) ->
  begin match eval_arith ctx a1, eval_arith ctx a2 with
    Some i1, Some i2 -> Some (eval_bin op i1 i2)
  | _, _ -> None
  end
| ATern (ia, ta, ea) ->
  begin match eval_arith ctx ia with
    Some 0 -> eval_arith ctx ea
  | Some _ -> eval_arith ctx ta
  | _ -> None
  end
| ASet (_, op, a) ->
  begin match op with
    None -> eval_arith ctx a
  | Some _ -> None
  end
| ASeq (a1, a2) ->
  let _ = eval_arith ctx a1 in
  eval_arith ctx a2

and an_cond ctx = function
  CUn (_, w) -> let acs, _, _ = an_word ctx w in acs
| CBin (_, w1, w2) -> let acs, _ = an_words ctx [w1; w2] in acs
| CArith (_, a1, a2) ->
  let acs1 = an_arith ctx a1 and
      acs2 = an_arith ctx a2 in
  acs1 @ acs2
| CAnd (c1, c2) ->
  let ctx' = copy_ctx ctx and
      acs1 = an_cond ctx c1 in
  let acs2 = an_cond ctx' c2 in
  merge_ctx ctx ctx';
  acs1 @ acs2
| COr (c1, c2) -> 
  let ctx' = copy_ctx ctx and
      acs1 = an_cond ctx c1 in
  let acs2 = an_cond ctx' c2 in
  merge_ctx ctx ctx';
  acs1 @ acs2
| CNot c -> an_cond ctx c


(* analysis of words and their constituent parts *)
and an_words ctx ws =
  let an_w (acs1, aws1) w =
    let (acs2, aws2, e_guess) = an_word ctx w in 
    begin match aws2 with
      [aw] ->
      let (_, (e_safe, _), _) = label_word aw in
      if join_exp e_safe e_guess <> e_guess
      then pwarning
	     "`%s' (as `%s') looks more expansive than intended [%s vs. %s]"
	     (string_of_words [w]) (string_of_aw aw)
	     (string_of_exp (e_guess, IDS.empty))
	     (string_of_exp (e_safe, IDS.empty))
    | _ -> ()
    end;
    (acs1 @ acs2, aws1 @ aws2)
  in
  List.fold_left an_w ([], []) ws

and an_word ctx wps =
  an_wp (fun aws -> List.flatten
		    (List.map (fun aw -> split_word (remove_quotes aw))
		     (List.flatten aws))) ctx wps

and an_quote ctx wps = 
  let acs, aws, _ =
    an_wp (List.map (fun aws -> merge_ifs (List.map remove_quotes aws)))
	  ctx wps
  in
  let aws' = match aws with
    [] -> [Quote (Empty, Empty)]
  | _ -> List.map (fun aw -> Quote (aw, Empty)) aws in
  (acs, aws')

and an_wp merge ctx = function
  [] -> ([], [], Zero)
| wp :: rest ->
  let next aws eh =
    let (acs, aws, et) = an_wp merge ctx aws in
    let aw', aws' = match aws with
		    [] -> (Empty, [])
		  | h :: t -> (h, t) and
	e = heuristic_merge eh et in
    (acs, aw', aws', e)
  in match wp with
    WString s ->
    let tacs, taw, taws, e = next rest One in
    (tacs, Lit (s, taw) :: taws, e)
  | WLit s -> 
    let tacs, taw, taws, e = next rest One in
    (tacs, Lit (s, taw) :: taws, e)
  | WRangeNum _
  | WRangeChar _
  | WSet _ ->
    pwarning "pre-processor missed set construct";
    let tacs, taw, taws, e = next rest Many in
    (tacs, taw :: taws, e)
  | WDir (DHome None) ->  
    let tacs, taw, taws, e = next rest One in
    (tacs, append_last (get_var ctx "HOME") taw @ taws, e)
  | WDir _ ->  
    let tacs, taw, taws, e = next rest One in
    (tacs, Unknown (append_label tone (label_word taw)) :: taws, e)
  | WVar v ->
    let acs, awss = an_var ctx v in
    let aws' = merge awss in
    let tacs, taw, taws, e = next rest Any in
    let aws = append_last aws' taw in
    (acs @ tacs, aws @ taws, e)
  | WCmd stmts ->
    let acs = an_stmts (non_trivial ctx) stmts in  
    let tacs, taw, taws, e = next rest Any in
    (acs @ tacs,
     Unknown (append_label (label_cmds acs) (label_word taw)) :: taws, e)
  | WArith a ->
    let acs = an_arith ctx a in  
    let tacs, taw, taws, e = next rest One in
    (acs @ tacs, Unknown (append_label uone (label_word taw)) :: taws, e)
  | WPattern p ->
    raise (Failure "patterns not yet implemented")
  | WQuote w ->
    let acs, aws' = an_quote ctx w in  
    let tacs, taw, taws, e = next rest One in
    let aws = append_last aws' taw in
    (acs @ tacs, aws @ taws, e)

(* not yet fully implemented *)
and an_var ctx (vid, vop) = 
  let vacs, vawss = get_vid ctx vid in
  match vop, vawss with
    VValue, _ -> (vacs, vawss)
  | VIndirect vop', [vaws] ->
    let vaw = merge_ifs vaws in
    let (s, aw) = extract_prefix vaw in
    begin match aw with
      Empty -> ()
    | _ -> pwarning "dynamic variable lookup: approximating `%s' with `%s'"
		    (string_of_aw vaw) s
    end;
    let (vacs', vawss') = an_var ctx (vid_of_string s, vop') in
    (vacs @ vacs', vawss')
  | VIndirect _, _ ->
    perror "indirect variable lookup on @-array";
    ([], [])
  (*| VDefValue aw
    let (acs, aws, _) = an_word aw in
    let aw = Quote (merge_ifs aws, Empty)*)

and get_vid ctx = function
  VName id -> ([], [get_var ctx id])
| VSub (id, a) ->
  let acs = an_arith ctx a and
      aval = eval_arith ctx a in
  begin match aval with
    None -> (acs, [ [get_arb_elt ctx id] ])
  | Some idx ->
    let name = id ^ "[" ^ string_of_int idx ^ "]" in
    match get_quoted ctx name Empty with
      Quote (Env (n, Empty), _) when n = name -> (acs, [ [get_arb_elt ctx id] ])
    | Quote (aw, _) -> (acs, [split_word aw])
    | _ -> raise (Failure "quote returned non-quote")
  end
| VAllStr id ->
  let name = id ^ "[*]" in
  begin match get_quoted ctx name Empty with
    Quote (Env (n, Empty), _) when n = name -> ([], [ [Env (id, Empty)] ])
  | Quote (aw, _) -> ([], [split_word aw])
  | _ -> raise (Failure "quote returned non-quote")
  end
| VAllList id ->
  let name = id ^ "[@]" in
  begin match get_quoted ctx name Empty with
    Quote (Env (n, Empty), _) when n = name -> ([], [ [Env (id, Empty)] ])
  | Quote (aw, _) -> ([], List.map (fun x -> [x]) (split_word aw))
  | _ -> raise (Failure "quote returned non-quote")
  end


(* top-level *)
let analyze stmts =
  let ctx = empty_ctx ()
  in
  an_stmts ctx stmts
