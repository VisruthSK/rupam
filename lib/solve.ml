type shape =
  | Scalar
  | Vector
  | Column

type span = Lexing.position * Lexing.position

type use =
  { at : span
  ; allowed : shape list
  }

type width =
  | Exact
  | Binary64

type order =
  { enum : string
  ; listing : string list
  ; ordered : bool
  ; reordered : span option
  }

type comparison =
  | Whole
  | Item_by_item of Syntax.binary

type value =
  | Shape of shape
  | Presence of bool
  | Width of width
  | Order of order

type index = state ref

and state =
  | Free of
      { level : int
      ; domain : value list
      ; uses : use list
      ; rules : rule list
      ; stamp : int
      }
  | Known of
      { value : value
      ; origin : use list
      }
  | Linked of index

and rule =
  { constraint_ : constraint_
  ; mutable settled : bool
  ; stamp : int
  }

and constraint_ =
  | Join of
      { into : index
      ; from : index list
      }
  | Select of
      { into : index
      ; by : index
      ; column : index
      ; other : index
      }
  | Follow of
      { into : index
      ; from : index list
      }
  | Compare of compare

and compare =
  { comparison : comparison
  ; into : index
  ; presence : index
  ; items : index
  ; left : index
  ; right : index
  }

exception Mismatch
exception Both_vectors of Syntax.binary
exception Shapes of use * use
exception Orders of order * order

let every = [ Scalar; Vector; Column ]

let rec root (i : index) =
  match !i with
  | Linked next ->
    let r = root next in
    i := Linked r;
    r
  | _ -> i
;;

let now i =
  match !(root i) with
  | Known { value; _ } -> Some value
  | Free _ | Linked _ -> None
;;

let shape_now s =
  match now s with
  | Some (Shape k) -> Some k
  | Some (Presence _ | Width _ | Order _) | None -> None
;;

let presence_now p =
  match now p with
  | Some (Presence b) -> Some b
  | Some (Shape _ | Width _ | Order _) | None -> None
;;

let width_now w =
  match now w with
  | Some (Width w) -> Some w
  | Some (Shape _ | Presence _ | Order _) | None -> None
;;

let order_now i =
  match now i with
  | Some (Order o) -> Some o
  | Some (Shape _ | Presence _ | Width _) | None -> None
;;

let stamps = Atomic.make 0
let stamp () = Atomic.fetch_and_add stamps 1

let free level domain =
  ref (Free { level; domain; uses = []; rules = []; stamp = stamp () })
;;

let known value = ref (Known { value; origin = [] })

let fresh_shape ?(allowed = every) level =
  free level (List.map (fun k -> Shape k) allowed)
;;

let known_shape k = known (Shape k)
let fresh_presence level = free level [ Presence false; Presence true ]
let known_presence b = known (Presence b)
let fresh_width level = free level [ Width Exact; Width Binary64 ]
let known_width w = known (Width w)
let fresh_order level = free level []
let known_order o = known (Order o)

let uses i =
  match !(root i) with
  | Free { uses; _ } -> uses
  | Known { origin; _ } -> origin
  | Linked _ -> []
;;

let domain i =
  match !(root i) with
  | Free { domain; _ } -> domain
  | Known { value; _ } -> [ value ]
  | Linked _ -> []
;;

let allows s k = List.mem (Shape k) (domain s)

let shapes s =
  List.filter_map
    (function
      | Shape k -> Some k
      | Presence _ | Width _ | Order _ -> None)
    (domain s)
;;

let bottom = function
  | Shape _ -> Shape Scalar
  | Presence _ -> Presence false
  | Width _ -> Width Exact
  | Order _ as order -> order
;;

let is_bottom v = v = bottom v

let conflict earlier later =
  let disjoint ((a : use), (b : use)) =
    not (List.exists (fun k -> List.mem k b.allowed) a.allowed)
  in
  let pairs = List.concat_map (fun a -> List.map (fun b -> a, b) later) earlier in
  match List.find_opt disjoint pairs, List.rev earlier, List.rev later with
  | Some (a, b), _, _ | None, a :: _, b :: _ -> raise (Shapes (a, b))
  | None, _, _ -> raise Mismatch
;;

let distinct indices =
  List.fold_left
    (fun acc i ->
       let i = root i in
       if List.memq i acc then acc else i :: acc)
    []
    indices
  |> List.rev
;;

let members rule =
  match rule.constraint_ with
  | Join { into; from } | Follow { into; from } -> into :: from
  | Select { into; by; column; other } -> [ into; by; column; other ]
  | Compare { into; presence; items; left; right; _ } ->
    [ into; presence; items; left; right ]
;;

let agree value other =
  match value, other with
  | Order a, Order b -> a.listing = b.listing || not (a.ordered && b.ordered)
  | _ -> value = other
;;

let part_ways earlier value because later =
  match value, later with
  | Order a, Order b -> raise (Orders (a, b))
  | _ -> conflict earlier because
;;

let rec settle rule =
  if not rule.settled
  then (
    match rule.constraint_ with
    | Join { into; from } -> settle_join rule into from
    | Select { into; by; column; other } -> settle_select rule into by column other
    | Follow { into; from } -> settle_follow rule into from
    | Compare compare -> settle_compare rule compare)

and settle_join rule into from =
  let operands = distinct from in
  let raised =
    List.filter_map
      (fun i ->
         match now i with
         | Some v when not (is_bottom v) -> Some (v, i)
         | Some _ | None -> None)
      operands
  in
  let free = List.filter (fun i -> now i = None) operands in
  let close () = rule.settled <- true in
  match raised, free, now into with
  | (v, i) :: rest, _, _ ->
    (match List.find_opt (fun (w, _) -> w <> v) rest with
     | Some (_, j) -> conflict (uses i) (uses j)
     | None ->
       close ();
       List.iter (fun s -> narrow s [ bottom v; v ] (uses i)) free;
       narrow into [ v ] (uses i))
  | [], [], _ ->
    close ();
    narrow into [ bottom (List.hd (domain into)) ] []
  | [], [ i ], _ ->
    close ();
    merge into i
  | [], _, Some v when is_bottom v ->
    close ();
    List.iter (fun s -> narrow s [ v ] (uses into)) free
  | [], _, Some v -> List.iter (fun s -> narrow s [ bottom v; v ] (uses into)) free
  | [], _, None -> ()

and settle_select rule into by column other =
  let take branch =
    rule.settled <- true;
    merge into branch
  in
  match !(root by) with
  | Known { value = Shape Column; _ } -> take column
  | Known _ -> take other
  | Free { domain; _ } when not (List.mem (Shape Column) domain) -> take other
  | Free _ | Linked _ ->
    (match now column, now other with
     | Some a, Some b when a = b ->
       rule.settled <- true;
       narrow into [ a ] []
     | _ -> ())

and settle_follow rule into from =
  let operands = distinct from in
  let take order =
    rule.settled <- true;
    List.iter (fun i -> narrow i [ order ] []) (operands @ [ into ])
  in
  match List.find_map order_now operands, now (List.hd operands) with
  | Some ({ ordered = true; _ } as order), _ -> take (Order order)
  | _, Some order -> take order
  | _, None -> ()

and settle_compare rule { comparison; into; presence; items; left; right } =
  let only allowed because i =
    narrow i (List.map (fun k -> Shape k) allowed) (uses because)
  in
  match shape_now left, shape_now right with
  | Some Vector, Some Vector ->
    rule.settled <- true;
    (match comparison with
     | Item_by_item op -> raise (Both_vectors op)
     | Whole ->
       only [ Scalar ] left into;
       narrow presence [ Presence false ] [])
  | _ when not (allows left Vector && allows right Vector) ->
    rule.settled <- true;
    merge presence items;
    attach (Join { into; from = [ left; right ] })
  | Some Vector, _ -> beside_vector comparison ~only:(fun k -> only k left) into right
  | _, Some Vector -> beside_vector comparison ~only:(fun k -> only k right) into left
  | _ ->
    (match comparison, shape_now into with
     | _, Some ((Vector | Column) as k) | Item_by_item _, Some (Scalar as k) ->
       List.iter (only [ Scalar; k ] into) [ left; right ]
     | Whole, Some Scalar | _, None -> ())

and beside_vector comparison ~only into other =
  match comparison, shape_now into with
  | Whole, Some Vector -> only [ Scalar ] other
  | Whole, Some Scalar -> only [ Vector ] other
  | Whole, _ | Item_by_item _, _ -> List.iter (only [ Scalar; Vector ]) [ other; into ]

and attach constraint_ =
  let rule = { constraint_; settled = false; stamp = stamp () } in
  List.iter
    (fun i ->
       let i = root i in
       match !i with
       | Free f -> i := Free { f with rules = rule :: f.rules }
       | Known _ | Linked _ -> ())
    (members rule);
  settle rule

and narrow i allowed because =
  let i = root i in
  match !i with
  | Known { value; origin } ->
    if not (List.exists (agree value) allowed)
    then part_ways origin value because (List.hd allowed)
  | Free f ->
    let narrowed =
      if f.domain = []
      then allowed
      else List.filter (fun v -> List.mem v allowed) f.domain
    in
    let uses = f.uses @ List.filter (fun u -> not (List.mem u f.uses)) because in
    (match narrowed with
     | [] -> conflict f.uses because
     | [ value ] ->
       i := Known { value; origin = uses };
       List.iter settle f.rules
     | _ ->
       i := Free { f with domain = narrowed; uses };
       if List.length narrowed < List.length f.domain then List.iter settle f.rules)
  | Linked _ -> assert false

and merge a b =
  let a = root a
  and b = root b in
  if a != b
  then (
    match !a, !b with
    | Known { value; origin }, _ -> narrow b [ value ] origin
    | _, Known { value; origin } -> narrow a [ value ] origin
    | Free x, Free y ->
      let domain = List.filter (fun v -> List.mem v y.domain) x.domain in
      if domain = [] && x.domain <> [] then conflict x.uses y.uses;
      let rules = x.rules @ y.rules in
      a := Free { x with level = min x.level y.level; rules };
      b := Linked a;
      if domain <> [] then narrow a domain y.uses;
      List.iter settle rules
    | Linked _, _ | _, Linked _ -> assert false)
;;

let restrict ?at allowed s =
  narrow
    s
    (List.map (fun k -> Shape k) allowed)
    (Option.to_list (Option.map (fun at -> { at; allowed }) at))
;;

let set_presence p b = narrow p [ Presence b ] []
let set_width i w = narrow i [ Width w ] []
let join into from = attach (Join { into; from })

let follow into = function
  | [] -> ()
  | [ only ] -> merge into only
  | from -> attach (Follow { into; from })
;;

let at_most lower upper = join upper [ upper; lower ]
let select into ~by ~column ~other = attach (Select { into; by; column; other })

let relate comparison ~into ~presence ~items left right =
  attach (Compare { comparison; into; presence; items; left; right })
;;

let lower_level level i =
  match !i with
  | Free f when f.level > level -> i := Free { f with level }
  | Free _ | Known _ | Linked _ -> ()
;;

let above level i =
  match !(root i) with
  | Free f -> f.level > level
  | Known _ | Linked _ -> false
;;

let default ~shapes ~presences =
  let free i = now i = None in
  let collections, rest =
    List.partition (fun s -> not (allows s Scalar)) (List.filter free shapes)
  in
  List.iter (fun s -> if free s then narrow s [ List.hd (domain s) ] []) collections;
  List.iter (fun s -> if free s then restrict [ Scalar ] s) rest;
  List.iter (fun p -> if free p then set_presence p false) presences
;;

let default_order i declared =
  let i = root i in
  match !i with
  | Free f ->
    let followed =
      List.find_map
        (fun rule ->
           match rule.constraint_ with
           | Follow { into; from } when (not rule.settled) && root into == i ->
             List.find_map order_now from
           | Follow _ | Join _ | Select _ | Compare _ -> None)
        f.rules
    in
    narrow i [ Order (Option.value followed ~default:declared) ] []
  | Known _ | Linked _ -> ()
;;

let reachable level indices =
  let found = ref [] in
  let seen = Hashtbl.create 64 in
  let rec visit i =
    let i = root i in
    match !i with
    | Free { level = l; stamp; rules; _ } when l > level && not (Hashtbl.mem seen stamp)
      ->
      Hashtbl.add seen stamp ();
      found := i :: !found;
      List.iter
        (fun rule -> if not rule.settled then List.iter visit (members rule))
        rules
    | Free _ | Known _ | Linked _ -> ()
  in
  List.iter visit indices;
  List.rev !found
;;

let same a b =
  root a == root b
  ||
  match now a with
  | Some v -> now b = Some v
  | None -> false
;;

let pending i =
  match !(root i) with
  | Free { rules; _ } -> List.filter (fun rule -> not rule.settled) rules
  | Known _ | Linked _ -> []
;;

let compares_whole indices =
  List.exists
    (fun i ->
       List.exists
         (fun rule ->
            match rule.constraint_ with
            | Compare { comparison = Whole; _ } -> true
            | Compare { comparison = Item_by_item _; _ } | Join _ | Select _ | Follow _ ->
              false)
         (pending i))
    (reachable min_int indices)
;;

let merge_repeated_selection rule =
  match rule.constraint_ with
  | Join _ | Follow _ | Compare _ -> ()
  | Select { into; by; column; other } ->
    let selects_the_same earlier =
      match earlier.constraint_ with
      | Join _ | Follow _ | Compare _ -> false
      | Select s -> same s.into other && same s.by by && same s.column column
    in
    if List.exists selects_the_same (pending other)
    then (
      rule.settled <- true;
      merge other into)
;;

let sole_lower_bound i =
  let rules = pending i in
  let is_bound rule =
    match rule.constraint_ with
    | Join { into; from } -> List.exists (same into) from
    | Select _ | Follow _ | Compare _ -> false
  in
  let below rule =
    match rule.constraint_ with
    | Join { into; from } when same into i -> List.filter (fun j -> not (same i j)) from
    | Join _ | Select _ | Follow _ | Compare _ -> []
  in
  match distinct (List.concat_map below rules) with
  | [ lower ] when List.for_all is_bound rules -> Some lower
  | _ -> None
;;

let simplify_presences level ~kept =
  let is_presence i = List.mem (Presence false) (domain i) in
  let simplify i =
    if is_presence i
    then (
      List.iter merge_repeated_selection (pending i);
      match sole_lower_bound i with
      | Some lower when not (List.exists (same i) kept) -> merge lower i
      | Some _ | None -> ())
  in
  List.iter simplify (reachable level kept)
;;

let copy level indices =
  let copies = Hashtbl.create (List.length indices) in
  let originals =
    List.filter_map
      (fun i ->
         let i = root i in
         match !i with
         | Free f when not (Hashtbl.mem copies f.stamp) ->
           Hashtbl.add
             copies
             f.stamp
             (ref (Free { f with level; rules = []; stamp = stamp () }));
           Some f.rules
         | Free _ | Known _ | Linked _ -> None)
      indices
  in
  let index i =
    let i = root i in
    match !i with
    | Free { stamp; _ } -> Option.value (Hashtbl.find_opt copies stamp) ~default:i
    | Known _ | Linked _ -> i
  in
  let queued = Hashtbl.create 16 in
  let pending =
    List.fold_left
      (List.fold_left (fun pending rule ->
         if rule.settled || Hashtbl.mem queued rule.stamp
         then pending
         else (
           Hashtbl.add queued rule.stamp ();
           rule :: pending)))
      []
      originals
  in
  List.iter
    (fun rule ->
       attach
         (match rule.constraint_ with
          | Join { into; from } -> Join { into = index into; from = List.map index from }
          | Follow { into; from } ->
            Follow { into = index into; from = List.map index from }
          | Select { into; by; column; other } ->
            Select
              { into = index into
              ; by = index by
              ; column = index column
              ; other = index other
              }
          | Compare { comparison; into; presence; items; left; right } ->
            Compare
              { comparison
              ; into = index into
              ; presence = index presence
              ; items = index items
              ; left = index left
              ; right = index right
              }))
    (List.rev pending);
  if Hashtbl.length copies = 0 then None else Some index
;;

let displays_column by =
  match shape_now by with
  | Some k -> k = Column
  | None -> allows by Column && not (allows by Scalar)
;;

let rec missing_from ~visible seen p =
  let p = root p in
  match !p with
  | Known { value; _ } -> value = Presence true
  | Linked _ -> false
  | Free _ when List.memq p visible || List.memq p seen -> false
  | Free { rules; _ } ->
    let seen = p :: seen in
    let defining =
      List.filter
        (fun rule ->
           (not rule.settled)
           &&
           match rule.constraint_ with
           | Join { into; _ } | Select { into; _ } | Follow { into; _ } -> root into == p
           | Compare { presence; _ } -> root presence == p)
        rules
    in
    let sources rule =
      match rule.constraint_ with
      | Join { from; _ } | Follow { from; _ } -> from
      | Compare { items; _ } -> [ items ]
      | Select { by; column; other; _ } ->
        if shape_now by = None && allows by Scalar
        then [ column; other ]
        else [ (if displays_column by then column else other) ]
    in
    defining = []
    || List.exists
         (fun rule -> List.exists (missing_from ~visible seen) (sources rule))
         defining
;;

let possibly_missing ~visible p = missing_from ~visible [] p
