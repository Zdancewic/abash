/* a parser for the very simple signature file format */

%token <string> NAME OPTION
%token <Abstract.trust> ONE MANY
%token EOF

%start main
%type <(string * Util.IDS.t * Abstract.label Util.IDM.t * Abstract.label list * Abstract.label option) list> main

%%

main:
  EOF				{ [] }
| signature main		{ $1 :: $2 }
;

signature:
  NAME labels labelstar options	{ let flags, carriers = $4 in
				  ($1, flags, carriers, $2, $3) }
;

labels:
				{ [] }
| ONE labels			{ (($1, Util.IDS.empty),
				   (Abstract.One, Util.IDS.empty),
				   Util.IDS.empty)
				  :: $2 }
;
labelstar:
				{ None }
| MANY				{ Some (($1, Util.IDS.empty),
					(Abstract.Any, Util.IDS.empty),
					Util.IDS.empty) }
;

options:
				{ (Util.IDS.empty, Util.IDM.empty) }
| flag options			{ let flags, carriers = $2 in
				  (Util.IDS.add $1 flags, carriers) }
| carrier options		{ let key, t = $1 in
				  let l = (t, (Abstract.One, Util.IDS.empty),
					   Util.IDS.empty) in
				  let flags, carriers = $2 in
				  (flags, Util.IDM.add key l carriers) }
;
flag:
  OPTION			{ $1 }
;
carrier:
  OPTION ONE			{ ($1, ($2, Util.IDS.empty)) }
;
