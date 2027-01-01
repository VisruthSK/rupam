%{
open Syntax
let at start finish form = { form; span = start, finish }
let parameters ps body =
  List.fold_right (fun (p : parameter) body -> match p.annotation with None -> body | Some annotation ->
    let var = {body with form=Name (Bare,p.name)} in
    {body with form=Local (p.name,{body with form=Annotated (var,annotation)},body)}) ps body
let unpacked = List.map (fun (p : parameter) ->
  if p.pack then Diagnostic.fail Unsupported_feature ("`..." ^ p.name ^ "` is a pack, but this function has no name, and only a table function with a name takes one. Define it with `f(t, ..." ^ p.name ^ ") := ...`") else p.name)
let result_annotation t body = match t with None -> body | Some a -> {body with form=Annotated (body,a)}
let negative = function Int s -> Int ("-" ^ s) | Float s -> Float ("-" ^ s) | l -> l
let alternatives a b = match a with Palt ps -> Palt (ps @ [b]) | a -> Palt [a; b]
let product = function [p] -> p | ps -> Ptuple ps
let ascending = function Less | Less_equal -> Some true | Greater | Greater_equal -> Some false | _ -> None
let bare start (x : expr) = fst x.span = start
let compare start finish op (a : expr) (b : expr) =
  let reject message = Diagnostic.fail ~span:(start, finish) Syntax_error message in
  let extend first links =
    if ascending op <> None && ascending op = ascending (fst (List.hd links))
    then at start finish (Chain (first, links @ [ op, b ]))
    else reject "Only <, <= or >, >= chain, all in one direction"
  in
  match a.form with
  | Binary (first, x, y) when bare start a && ascending first <> None -> extend x [ first, y ]
  | Chain (x, links) when bare start a -> extend x links
  | (Binary ((Equal | Not_equal | Approx), _, _) | Member _) when bare start a ->
    reject "Equality and membership do not chain"
  | _ -> at start finish (Binary (op, a, b))
let keyword start finish expected found =
  if found <> expected then Diagnostic.fail ~span:(start, finish) Syntax_error ("Expected " ^ expected ^ ", found " ^ found)
let subject start finish = function [x] -> x | xs -> at start finish (Tuple xs)
let plain = { closed = true; marked = false }
let asserted start finish (x : expr) rest = match x.form with
  | Call ({ form = Name (Bare, "assert"); _ }, [ (None, condition); (None, message) ]) ->
    at start finish (Assert (condition, message, rest))
  | Call ({ form = Name (Bare, "assert"); _ }, _) ->
    Diagnostic.fail ~span:x.span Syntax_error "`assert` takes a condition and a message, but this call gives something else. Write `assert(n > 0, \"n is not positive\")`"
  | _ -> Diagnostic.fail ~span:x.span Syntax_error "The value of this expression is not used, because it comes before the result of the block. Bind it with `name := ...`, or remove it"
let open_end start finish edge =
  if edge <> plain then Diagnostic.fail ~span:(start, finish) Syntax_error "An open range has no bound on its open side"
%}
%token DOTDOT ELLIPSIS TYPEARROW IMPORT TYPE MATCH BAR QUESTION AT
%token SET FALLBACK MATCH_PRESENT LAST
%token <Syntax.edge * Syntax.edge> RANGE
%token BIND CONTRACT AS FN IF ELSE
%token <string> NAME QUOTED INT FLOAT STRING TAP DATE TIME REGEX COMMENT TYPE_ARG
%token TEMPLATE PATH_TEMPLATE TEMPLATE_END SLOT COLONS
%token <string> PATH PIECE FORMAT ECHO SLOT_END
%token TRUE FALSE NONE
%token IN LB RB LC RC
%token WALRUS LP RP COMMA EQ DOT PIPE DOLLAR CARET ARROW END SEMI EOF
%token PLUS MINUS TIMES DIV GT LT GE LE NE EQUAL APPROX AND OR NOT COLON MOD TILDE
%nonassoc NAMED
%right TYPEARROW
%nonassoc QUESTION
%right ELSE ARROW
%left PIPE
%nonassoc TILDE
%left OR
%left AND
%right NOT
%left GT LT GE LE NE EQUAL APPROX IN
%nonassoc GENERIC
%right FALLBACK
%nonassoc COLON DOTDOT RANGE
%left PLUS MINUS
%left TIMES DIV MOD
%nonassoc UNARY
%right CARET
%left LP DOT LB
%start program
%type <Syntax.item list> program
%%
%inline binder: BIND {};
%inline gets: WALRUS {};
%inline trailing: /* empty */ {} | COMMA {};
%inline dots: DOTDOT { plain, plain } | RANGE { $1 };
from: dots { open_end $startpos $endpos (snd $1); fst $1 };
upto: dots { open_end $startpos $endpos (fst $1); snd $1 };
program: items EOF { List.rev $1 };
items: /* empty */ { [] } | items separator { $1 } | items decl separator { { declaration = $2; span = $startpos($2), $endpos($2) } :: $1 };
separator: END {} | SEMI {};
decl: IMPORT ident { Import ($2,$2) } | IMPORT ident AS ident { Import ($2,$4) }
 | TYPE ident type_params EQ annotation { Alias ($2,$3,$5) }
 | TYPE ident type_params EQ variants deriving { Type ($2,$3,List.rev $5,$6) }
 | TYPE ident type_params EQ NAME annotation deriving {
     keyword $startpos($5) $endpos($5) "new" $5;
     if $3 <> [] then Diagnostic.fail ~span:($startpos($3), $endpos($3)) Syntax_error "A newtype takes no type parameters";
     Newtype ($2,$6,$7) }
 | IMPORT CONTRACT STRING AS ident { Contract ($3,$5) }
 | SET ident EQ ident { Setting ($2,$4) }
 | binder ident return_type gets expr { Let ($2,None,result_annotation $3 $5) }
 | binder ident LP params RP return_type gets expr { Let ($2,Some $4,result_annotation $6 $8) }
 | expr { Evaluate $1 };
deriving: /* empty */ { [] } | NAME LP names trailing RP { keyword $startpos($1) $endpos($1) "deriving" $1; List.rev $3 };
type_params: /* empty */ { [] } | LT names trailing GT { List.rev $2 };
annotation: ident { Named ($1,[]) } | ident LT annotations trailing GT { Named ($1,List.rev $3) }
 | annotation QUESTION { Optional $1 }
 | annotation IN range { Refined ($1,Within $3) }
 | annotation GT signed { Refined ($1,Compared (Above,$3)) }
 | annotation GE signed { Refined ($1,Compared (At_least,$3)) }
 | ident LT signed { Refined (Named ($1,[]),Compared (Below,$3)) }
 | annotation QUESTION LT signed { Refined (Optional $1,Compared (Below,$4)) }
 | annotation LE signed { Refined ($1,Compared (At_most,$3)) }
 | annotation NE signed { Refined ($1,Excludes $3) }
 | annotation TYPEARROW annotation { Aarrow ($1,$3) }
 | LP annotations trailing RP { match List.rev $2 with [t] -> t | ts -> Atuple ts }
 | LB annotation RB { Alist $2 }
 | LC RC { Arow ([],None) }
 | LC typed_fields trailing RC { Arow (List.rev $2,None) }
 | LC ELLIPSIS ident RC { Arow ([],Some $3) }
 | LC typed_fields COMMA ELLIPSIS ident RC { Arow (List.rev $2,Some $5) };
annotations: annotation %prec GENERIC { [$1] } | annotations COMMA annotation %prec GENERIC { $3 :: $1 };
variants: BAR variant { [$2] } | variants BAR variant { $3 :: $1 };
variant: ident { { constructor = $1; fields = []; stored = None } }
 | ident LP typed_fields trailing RP { { constructor = $1; fields = List.rev $3; stored = None } }
 | ident EQ stored { { constructor = $1; fields = []; stored = Some $3 } };
stored: signed { $1 } | STRING { Text $1 } | TRUE { Bool true } | FALSE { Bool false };
typed_fields: ident COLON annotation { [$1,$3] } | typed_fields COMMA ident COLON annotation { ($3,$5) :: $1 };
arms: arm { [$1] } | arms COMMA arm { $3 :: $1 };
arm: patterns ARROW expr { { pattern = product (List.rev $1); guard = None; body = $3 } }
 | patterns IF expr ARROW expr { { pattern = product (List.rev $1); guard = Some $3; body = $5 } };
pattern: alternative { $1 } | pattern BAR alternative { alternatives $1 $3 };
alternative: ident { if $1="_" then Wildcard else if Identifier.capitalized $1 then Tag ({ owner = None; tag = $1 },[]) else Bind $1 }
 | ident DOT ident { Tag ({ owner = Some $1; tag = $3 },[]) }
 | ident DOT ident LP patterns trailing RP { Tag ({ owner = Some $1; tag = $3 },List.rev $5) }
 | ident AT alternative { Pas ($1,$3) }
 | ident LP patterns trailing RP { Tag ({ owner = None; tag = $1 },List.rev $3) }
 | LC names trailing RC { Precord (List.rev $2) }
 | LC names COMMA ELLIPSIS RC { Precord (List.rev $2) }
 | literal { Pliteral $1 }
 | MINUS bound { Pliteral (negative $2) }
 | range { Prange $1 }
 | LP pattern COMMA patterns trailing RP { Ptuple ($2 :: List.rev $4) };
range: signed dots signed { { low = Some { value = $1; edge = fst $2 }; high = Some { value = $3; edge = snd $2 } } }
 | upto signed { { low = None; high = Some { value = $2; edge = $1 } } }
 | signed from { { low = Some { value = $1; edge = $2 }; high = None } };
bound: INT { Int $1 } | FLOAT { Float $1 };
signed: bound { $1 } | MINUS bound { negative $2 };
patterns: pattern { [$1] } | patterns COMMA pattern { $3 :: $1 };
literal: INT { Int $1 } | FLOAT { Float $1 } | STRING { Text $1 } | DATE { Date $1 } | TIME { Time $1 } | REGEX { Regex $1 }
 | TRUE { Bool true } | FALSE { Bool false } | NONE { Absent };
return_type: /* empty */ { None } | COLON annotation { Some $2 };
param: ident { { name = $1; annotation = None; pack = false } }
 | ident COLON annotation { { name = $1; annotation = Some $3; pack = false } }
 | ELLIPSIS ident { { name = $2; annotation = None; pack = true } }
 | ELLIPSIS ident COLON annotation { { name = $2; annotation = Some $4; pack = true } };
params: /* empty */ { [] } | param_list trailing { List.rev $1 };
param_list: param { [$1] } | param_list COMMA param { $3 :: $1 };
names: ident { [$1] } | names COMMA ident { $3 :: $1 };
args: /* empty */ { [] } | arguments { List.rev $1 } | arguments COMMA { List.rev $1 };
arguments: arg { [$1] } | arguments COMMA arg { $3 :: $1 };
arg: expr { None,$1 }
 | ELLIPSIS ident { None,at $startpos $endpos (Spread $2) }
 | ELLIPSIS { None,at $startpos $endpos Others }
 | NAME EQ expr { Some (Configures (Plain $1)),$3 } | QUOTED EQ expr { Some (Configures (Quoted $1)),$3 }
 | NAME WALRUS expr { Some (Defines (Plain $1)),$3 } | QUOTED WALRUS expr { Some (Defines (Quoted $1)),$3 }
 | NAME EQ LC typed_fields trailing RC { Some (Configures (Plain $1)),at $startpos($3) $endpos (Type_literal (Arow (List.rev $4,None))) }
 | TYPE_ARG EQ annotation { Some (Configures (Plain $1)),at $startpos($3) $endpos (Type_literal $3) };
values: expr { [$1] } | values COMMA expr { $3 :: $1 };
fields: field { [$1] } | fields COMMA field { $3 :: $1 };
field: ident EQ expr { $1,$3 } | ident { $1,at $startpos $endpos (Name (Bare,$1)) };
rest: expr { $1 } | expr separator { $1 } | block { $1 };
block: binder ident gets expr separator rest { at $startpos $endpos (Local ($2,$4,$6)) }
 | SET ident EQ ident separator rest { at $startpos $endpos (Set ($2,$4,$6)) }
 | expr separator rest { asserted $startpos $endpos $1 $3 }
 | binder ident LP params RP gets expr separator rest
   { at $startpos $endpos (Local ($2,at $startpos($7) $endpos($7) (Lambda (unpacked $4,parameters $4 $7)),$9)) };
expr: MATCH_PRESENT expr LC arms RC { at $startpos $endpos (Match_present ($2,List.rev $4)) }
 | MATCH_PRESENT expr LC arms COMMA RC { at $startpos $endpos (Match_present ($2,List.rev $4)) }
 | MATCH values LC arms RC { at $startpos $endpos (Match (subject $startpos($2) $endpos($2) (List.rev $2),List.rev $4)) }
 | MATCH values LC arms COMMA RC { at $startpos $endpos (Match (subject $startpos($2) $endpos($2) (List.rev $2),List.rev $4)) }
 | LB RB { at $startpos $endpos (List []) }
 | LB values RB { at $startpos $endpos (List (List.rev $2)) }
 | LB values COMMA RB { at $startpos $endpos (List (List.rev $2)) }
 | LC RC { at $startpos $endpos (Record []) }
 | LC fields RC { at $startpos $endpos (Record (List.rev $2)) }
 | LC fields COMMA RC { at $startpos $endpos (Record (List.rev $2)) }
 | LC block RC { $2 }
 | LP expr COMMA values trailing RP { at $startpos $endpos (Tuple ($2 :: List.rev $4)) }
 | ident %prec NAMED { at $startpos $endpos (Name (Bare,$1)) } | DOLLAR ident { at $startpos $endpos (Name (Column,$2)) }
 | CARET ident { at $startpos $endpos (Name (Lexical,$2)) } | literal { at $startpos $endpos (Literal $1) }
 | TEMPLATE pieces TEMPLATE_END { at $startpos $endpos (Interpolate (List.rev $2)) }
 | PATH { at $startpos $endpos (Path (if $1 = "" then [] else [Text_piece $1])) }
 | PATH_TEMPLATE pieces TEMPLATE_END { at $startpos $endpos (Path (List.rev $2)) }
 | LP expr RP { $2 } | expr DOT ident { at $startpos $endpos (Field ($1,$3)) }
 | expr LP args RP {
     let callee = match $1.form with
       | Name (r, n) -> { $1 with form = Name (r, american n) }
       | _ -> $1 in
     at $startpos $endpos (Call (callee,$3)) }
 | expr LB expr RB { at $startpos $endpos (Index ($1,Element $3)) }
 | expr LB expr from RB { at $startpos $endpos (Index ($1,From ($3,$4))) }
 | expr LB upto expr RB { at $startpos $endpos (Index ($1,Upto ($4,$3))) }
 | expr dots expr { at $startpos $endpos (Sequence { first = $1; first_edge = fst $2; last = $3; last_edge = snd $2 }) }
 | LAST { at $startpos $endpos Last }
 | TAP LP args RP
   { let tap = match List.assoc_opt $1 taps with
       | Some tap -> tap
       | None ->
         Diagnostic.fail ~span:($startpos, $endpos) Syntax_error
           ("Unknown inspection !" ^ $1 ^ ". Use " ^ String.concat ", " (List.map (fun (n, _) -> "!" ^ n) taps))
     in
     at $startpos $endpos (Tap (tap,$3)) }
 | IF LP expr RP expr ELSE expr { at $startpos $endpos (If ($3,$5,$7)) }
 | FN LP params RP expr %prec ARROW { at $startpos $endpos (Lambda (unpacked $3,parameters $3 $5)) }
 | MINUS expr %prec UNARY
   { (match $2.form with Binary (Power,_,_) when $startpos($2) = fst $2.span -> Diagnostic.fail ~span:($startpos, $endpos) Syntax_error "Write -(x ^ y) or (-x) ^ y" | _ -> ());
     at $startpos $endpos (Unary (Negate,$2)) }
 | NOT expr { at $startpos $endpos (Unary (Not,$2)) }
 | expr PLUS expr { at $startpos $endpos (Binary (Add,$1,$3)) }
 | expr MINUS expr { at $startpos $endpos (Binary (Sub,$1,$3)) }
 | expr TIMES expr { at $startpos $endpos (Binary (Mul,$1,$3)) }
 | expr DIV expr { at $startpos $endpos (Binary (Div,$1,$3)) }
 | expr MOD expr { at $startpos $endpos (Binary (Mod,$1,$3)) }
 | expr CARET expr { at $startpos $endpos (Binary (Power,$1,$3)) }
 | expr GT expr { compare $startpos $endpos Greater $1 $3 }
 | expr LT expr { compare $startpos $endpos Less $1 $3 }
 | expr GE expr { compare $startpos $endpos Greater_equal $1 $3 }
 | expr LE expr { compare $startpos $endpos Less_equal $1 $3 }
 | expr EQUAL expr { compare $startpos $endpos Equal $1 $3 }
 | expr NE expr { compare $startpos $endpos Not_equal $1 $3 }
 | expr APPROX expr { compare $startpos $endpos Approx $1 $3 }
 | expr FALLBACK expr { at $startpos $endpos (Fallback ($1,$3)) }
 | expr NOT IN expr %prec IN
   { at $startpos $endpos (Unary (Not, at $startpos $endpos (Member ($1,$4)))) }
 | expr IN expr
   { (match $1.form with
      | Binary ((Less | Less_equal | Greater | Greater_equal | Equal | Not_equal | Approx), _, _) | Member _ | Chain _
        when bare $startpos $1 -> Diagnostic.fail ~span:($startpos, $endpos) Syntax_error "Membership does not chain"
      | _ -> ());
     at $startpos $endpos (Member ($1,$3)) }
 | expr PIPE expr { at $startpos $endpos (Pipe ($1,$3)) }
 | expr TILDE expr { at $startpos $endpos (Formula (Some $1,$3)) }
 | TILDE expr %prec TILDE { at $startpos $endpos (Formula (None,$2)) }
 | expr AND expr { at $startpos $endpos (Binary (And,$1,$3)) }
 | expr OR expr { at $startpos $endpos (Binary (Or,$1,$3)) }
 | expr COLON expr { at $startpos $endpos (Range ($1,$3)) }
;
pieces: /* empty */ { [] } | pieces PIECE { Text_piece $2 :: $1 } | pieces slot { $2 :: $1 };
slot: SLOT expr FORMAT SLOT_END { Slot { value = $2; format = Some $3; echo = None; written = $4 } }
 | SLOT expr ECHO SLOT_END { Slot { value = $2; format = None; echo = Some $3; written = $4 } }
 | SLOT expr SLOT_END { Slot { value = $2; format = None; echo = None; written = $3 } }
 | SLOT FN SLOT_END { Placeholder { at = $startpos($2), $endpos($2); name = Identifier.spelling Fn } };
ident: NAME { $1 } | QUOTED { $1 };
