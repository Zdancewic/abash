(* testing for bash parsing *)

let todo = ref []
let parsed = ref []
let missing = ref []
let fail = ref []
let hang = ref []
let res = ref []

let checked = Hashtbl.create 144
let sigs = Sigcheck.new_sigs "sigs"

let cat file =
  let inp = open_in file
  in
  try while true do print_endline (input_line inp) done
  with End_of_file -> ()

let is_reg file =
  let fstats = Unix.stat file in
  fstats.Unix.st_kind = Unix.S_REG

let parse' f lexbuf =
  try 
    Some (f Scanner.command lexbuf)
  with
      Scanner.Unexpected (s, l) ->
	Printf.printf "Unexpected %s.\n" s;
	print_endline (Scanner.string_of_loc l);
	None
    | Parsing.Parse_error ->
	print_endline "mysterious parse error";
	None 

let parse f lexbuf = f Scanner.command lexbuf


let test string = 
  let lexbuf = Lexing.from_string string
  in
  parse Grammar.input_unit lexbuf

let test' string = 
  let lexbuf = Lexing.from_string string
  in
  parse' Grammar.input_unit lexbuf


let read filename =
  let file = open_in filename in
  let lexbuf = Lexing.from_channel file
  in
  parse Grammar.input_script lexbuf

let read' filename =
  let file = open_in filename in
  let lexbuf = Lexing.from_channel file
  in
  parse' Grammar.input_script lexbuf


let display acs =
  let to_string (aw, aws) =
    let cmd = Abstract.string_of_aw aw and
        args = List.map Abstract.string_of_aw aws in
    String.concat " " (cmd :: args)
  in
  List.map to_string acs

let disp_interest acs =
  display (List.filter Abstract.interesting acs)


let rec read_multi () = match !todo with
    [] -> ()
  | file :: rest ->
    todo := rest;
    hang := file :: !hang;
    begin try match read' file with
      None -> fail := file :: !fail
    | Some stmts ->
      parsed := file :: !parsed;
      let chan = Abstract.open_output_chan (Filename.concat "auto.out" file) in
      begin try
	let acs = Simple.analyze stmts in
	Sigcheck.check_all sigs acs;
	Hashtbl.replace checked file acs;
	match acs with
	  [] -> ()
	| _ ->
	  output_char chan '\n';
	  List.iter (Printf.fprintf chan "%s\n") (disp_interest acs)
      with _ -> missing := file :: !missing
      end;
      Abstract.reset_output_chan ()
    with
      Failure _ -> fail := file :: !fail
    end;
    hang := List.tl !hang;
    read_multi ()

let test_dir dirname = 
  Sys.chdir dirname;
  begin try
    let dstats = Unix.stat "auto.out" in
    if dstats.Unix.st_kind <> Unix.S_DIR
    then raise (Failure (dirname ^ "/auto.out is not a directory"))
  with 
    Unix.Unix_error (Unix.ENOENT, _, _) ->
    Unix.mkdir "auto.out" 0o750
  end;
  todo := List.filter is_reg (Array.to_list (Sys.readdir "."));
  read_multi ()


let pretty file =
  let stmts = read file in
  let acs = Simple.analyze stmts
  in
  Sigcheck.check_all sigs acs;
  disp_interest acs


let show file =
  cat (Filename.concat "auto.out" file)

let all_cmds file =
  display (Hashtbl.find checked file)


let count_all () =
  let op filename acs ps =
    let acs' = List.filter Abstract.interesting acs in
    (filename, List.length acs') :: ps
  in
  Hashtbl.fold op checked []


let next () = match !res with
  [] -> ()
| f :: t ->
  res := t;
  print_endline f;
  print_newline ();
  show f
 
let first () =
  res := Hashtbl.fold (fun f _ fs -> f :: fs) checked [];
  next ()


let sigtest s =
  let lexbuf = Lexing.from_string s
  in
  Sigparse.main Siglex.token lexbuf
