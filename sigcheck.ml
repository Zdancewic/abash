open Abstract
open Gnuopts
open Util

(* apparently I like -rectypes... *)
type arg_labeler = unit -> label * arg_labeler

type cmd_signature = 
 {
  is_flag : string -> bool;
  is_carrier : string -> bool;
  carried_by : string -> label;
  next_arg : arg_labeler;
  usages : (IDS.t * int * int option) list
 }

type sig_db = (string, (string -> bool) * (string -> bool) * (string -> label)
	               * label list * label option)
	      Hashtbl.t

let sig_suffix = ".sig"
let guess_sigs = 32

let keys m = IDM.fold (fun k _ s -> IDS.add k s) m IDS.empty

(* signature operations *)
let empty_sigs () = Hashtbl.create guess_sigs

let rec permissive_sig = 
 {
  is_flag = everything;
  is_carrier = everything;
  carried_by = (fun _ -> tone);
  next_arg = (fun _ -> (top, permissive_sig.next_arg));
  usages = []
 }

let make_sig flags carriers fixed_labels multi_label uses =
  let last = match multi_label with
    None -> fun _ -> raise Not_found
  | Some l ->
    let rec next = fun _ -> (l, next)
    in next
  in
  {
   is_flag = (fun s -> IDS.mem s flags);
   is_carrier = (fun s -> IDM.mem s carriers);
   carried_by = (fun s -> IDM.find s carriers);
   next_arg = List.fold_right (fun l f _ -> (l, f)) fixed_labels last;
   usages = uses
  }

let get_sig sigs cmd =
  try Hashtbl.find sigs cmd
  with Not_found -> permissive_sig

let get_arg csig =
  let l, next = csig.next_arg ()
  in
  (l, { csig with next_arg = next })

let parse_sigs filename =
  let file = open_in filename in
  let lexbuf = Lexing.from_channel file
  in
  Sigparse.main Siglex.token lexbuf

let add_sigs sigs = 
  let load (name, fs, cs, fls, ml) = 
    Hashtbl.add sigs name (make_sig fs cs fls ml [])
  in
  List.iter load

let load_sigs sigs dirname =
  let load f =
    if Filename.check_suffix f sig_suffix
    then let f' = Filename.concat dirname f in
	 add_sigs sigs (parse_sigs f')
  in
  let files = Sys.readdir dirname in
  Array.iter load files

let new_sigs dirname =
  let sigs = empty_sigs ()
  in
  load_sigs sigs dirname;
  sigs


(* argument processing *)
let with_args sigs (cmd_aw, arg_aws) = 
  let (cmd_str, cmd_rest) = extract_prefix cmd_aw in
  match cmd_rest with
    Empty ->
    let cmd_sig = get_sig sigs cmd_str in
    let args = extract_args cmd_str cmd_sig.is_flag cmd_sig.is_carrier arg_aws
    in
    (cmd_str, cmd_sig, args)
  | _ ->
    (* redundant warning *)
    (* pwarning "%s is not a fixed command; can't analyze arguments"
	     (string_of_aw cmd_aw); *)
    (string_of_aw cmd_aw, permissive_sig, List.map (fun aw -> Arg aw) arg_aws)

let check_arg name csig arg =
  try match arg with 
    Arg aw ->
    begin try
      let l, csig' = get_arg csig in
      if not (label_word aw <<= l)
      then pwarning "argument `%s' to `%s' incompatible with constraint: %s"
		    (string_of_aw aw) name (string_of_label l);
      csig'
    with
      Not_found ->
      pwarning "additional argument `%s' not expected by `%s'"
	       (string_of_aw aw) name;
      csig
    end
  | Opt (s, awo) ->
    begin match awo with 
      None ->
      if not (csig.is_flag s)
      then
	if csig.is_carrier s
	then pwarning "option %s to `%s' lacking expected argument" s name
	else pwarning "unrecognized option %s given to `%s'" s name
    | Some aw ->
      if csig.is_carrier s
      then begin try
        let l = csig.carried_by s in
        if not (label_word aw <<= l)
        then pwarning "option %s to `%s' incompatible with constraint: %s"
		      (string_of_opt (s, awo)) name (string_of_label l)
      with
        Not_found -> perror "%s wrongly denoted as carrier for `%s')"
		     s name
      end else
	if csig.is_flag s 
        then pwarning "option %s to `%s' given unexpected argument `%s'"
	         s name (string_of_aw aw)
	else pwarning "unrecognized option %s with argument %s given to `%s'"
		      s (string_of_aw aw) name
    end;
    csig
  with Not_found ->
    perror "confusing lookup failure while checking `%s' (argument to `%s')"
	   (string_of_arg arg) name;
    csig

let check_args name csig args =
  ignore (List.fold_left (check_arg name) csig args)

let check_cmd sigs acmd =
  let name, csig, args = with_args sigs acmd
  in
  check_args name csig args

let check_all sigs = List.iter (check_cmd sigs)
