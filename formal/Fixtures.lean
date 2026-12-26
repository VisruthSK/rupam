import Rupam
import Lean.Data.Json
import Lean.Elab.Command
import Lean.Util.CollectAxioms

open Rupam

private def integer (n : Int) (h : Portable n := by decide) : RInt := ⟨n, h⟩

private def boolLit (b : Option Bool) : Expr .scalar (.optional .bool) := .literal b

private def renderOption (render : α → String) : Option α → String
  | some value => render value
  | none => "None"

private def tuple (cells : List String) : String :=
  "(" ++ String.intercalate ", " cells ++ ")"

private def kleeneLogic : Outcome String := do
  let missing := boolLit none
  let falsity := boolLit (some false)
  let truth := boolLit (some true)
  let exprs := [Expr.and falsity missing, .or truth missing, .and truth missing,
    .or falsity missing, .not missing]
  let values ← exprs.mapM (·.eval ())
  pure (tuple (values.map (renderOption (fun b => if b then "TRUE" else "FALSE"))))

private def c53 : Outcome String := do
  let scope := EvaluationScope.vector 2
  let values : ScopedCalculation scope (Option RInt) :=
    ScopedCalculation.ofCore (t := .optional .int) (.vector #v[some (integer 1), none])
  let present ← (values.map (fun value => .ok value.isSome)).run scope.members
  let absent ← (values.map (fun value => .ok value.isNone)).run scope.members
  let render (cells : List Bool) :=
    "[" ++ String.intercalate ", " (cells.map (fun b => if b then "TRUE" else "FALSE")) ++ "]"
  pure (tuple [render present.toList, render absent.toList])

private def c55 : Outcome RInt :=
  matchOptionalScalar (.ok none) (fun x => addInt x (integer 1)) (fun _ => .ok (integer 0))

private def c56 : Outcome String := do
  let inputs := [[], [none, none], [some (integer 0), some (integer 0)]]
  let values ← inputs.mapM (sumInt .skip)
  pure (tuple (values.map (renderOption (fun n => toString n.val))))

-- These fixtures use exactly representable inputs and means.
private def fixtureMean (values : List Float) : Outcome (Option Float) :=
  if values.isEmpty then .ok none
  else .ok (some (values.sum / values.length.toFloat))

private def renderFloat (value : Float) : String :=
  let text := toString value
  if text.endsWith ".000000" then (text.dropEnd 5).toString else text

private def renderFloatColumn (header : String) (cells : List (Option Float)) : String :=
  String.intercalate "\n" (header :: cells.map (renderOption renderFloat))

private def c08 : Option String := do
  let names := ["region", "revenue", "cost", "id"]
  let fields ← selectorRange names "revenue" "id"
  let sales := [
    ["\"North\"", "100.0", "60.0", "1"], ["\"South\"", "200.0", "None", "2"],
    ["\"North\"", "300.0", "250.0", "3"], ["\"East\"", "50.0", "-5.0", "4"]]
  let rows ← sales.mapM fun row => fields.mapM fun field => row[names.idxOf field]?
  pure (String.intercalate "\n" ((fields :: rows).map (String.intercalate ",")))

private def c14 : Outcome String := do
  let result ← summarizeUngrouped ⟨21, 0⟩ (fun group => countRows group.rows)
  pure ("n\n" ++ toString (result.get 0).val)

private def c38 : Outcome String :=
  let names := ["b", "B", "a", "A"].mergeSort utf8Before
  .ok (String.intercalate "\n" ("name" :: names.map fun name => (Lean.Json.str name).compress))

open Std.Time in
private def renderDate (date : PlainDate) : String :=
  let padded (value : Int) := if value < 10 then s!"0{value}" else toString value
  s!"d\"{date.year.toInt}-{padded date.month.val}-{padded date.day.val}\""

open Std.Time in
private def c32 : Outcome String :=
  let date : PlainDate := ⟨2026, 1, 31, by decide⟩
  .ok (renderDate (addCalendarMonths date 1))

open Std.Time in
private def c152 : Outcome String :=
  let leap : PlainDate := ⟨2024, 2, 29, by decide⟩
  let march : PlainDate := ⟨2026, 3, 31, by decide⟩
  let marchFirst : PlainDate := ⟨2026, 3, 1, by decide⟩
  .ok (tuple ([
        addCalendarYears leap 1, addCalendarMonths march (-1), marchFirst.subDays (.ofInt 1)
      ].map renderDate))

example :
    let column : Row ⟨22, 3⟩ → Option Nat := (#v[none, some 7, none]).get
    checkRequired column = false ∧ checkUniquePresent column = true ∧
      checkPresentAssertion (fun value => 0 < value) column = true := ⟨rfl, rfl, rfl⟩

example :
    let column : Row ⟨23, 3⟩ → Option Nat := (#v[some 7, none, some 7]).get
    checkPrimaryKey column = false ∧ checkUniquePresent column = false := ⟨rfl, rfl⟩

example :
    let keys : JoinKeys ⟨24, 1⟩ ⟨25, 2⟩ Nat := ⟨fun _ => some 7, (#v[some 9, some 7]).get⟩
    checkRequiredForeignKey keys = true := rfl

example :
    let keys : JoinKeys ⟨24, 1⟩ ⟨25, 2⟩ Nat := ⟨fun _ => some 7, fun _ => some 7⟩
    checkRequiredForeignKey keys = false := rfl

example (partition : Grouping ⟨26, 0⟩ Nat) :
    Vector.toList <$> partition.summarize (fun _ _ => (.error .missingValue : Outcome Unit)) =
      .ok [] :=
  partition.summarize_without_groups _ (fun row => Fin.elim0 row)

example : selectorRange ["a", "b", "c"] "c" "a" = none := rfl
example : selectorRange ["a", "b", "c"] "b" "b" = some ["b"] := rfl
example : sliceAtPositions #v[1, 2, 3, 4] 1 2 = [2, 3] := rfl
example : sliceAtPositions #v[1, 2, 3, 4] 3 1 = ([] : List Nat) := rfl
example : indexVectorEnd #v[10, 20] = some (20 : Nat) := rfl
example : memberOfVector (some 2) [none, some 2] = some true := rfl
example : memberOfVector (some 2) [none, some 3] = none := rfl
example : reduceVector #v[1, 2, 3] (0 : Nat) (fun acc x => .ok (10 * acc + x)) = .ok 123 := rfl

private def c17 : Outcome String := do
  let keys : Vector (Option String) 3 := #v[some "A", none, some "A"]
  let result ← distinctKeys (domain := ⟨12, 3⟩) .keep keys.get Option.isNone
  pure (String.intercalate "\n" ("g" ::
    result.map (renderOption (fun key => (Lean.Json.str key).compress))))

private def salesDomain : Domain := ⟨14, 4⟩
private def salesRevenue (row : Row salesDomain) : Nat := (#v[100, 200, 300, 50]).get row
private def salesBefore (a b : Row salesDomain) : Bool :=
  decide (salesRevenue a > salesRevenue b ∨ salesRevenue a = salesRevenue b ∧ a.val ≤ b.val)

private def c18 : Outcome String :=
  let source : Group salesDomain := ⟨List.finRange 4, List.nodup_finRange 4⟩
  let sorted := source.arrange salesBefore
  have order := source.arrange_strict_of_unique salesBefore
    (by intro a b c ab bc; simp only [salesBefore, decide_eq_true_eq] at ab bc ⊢; omega)
    (by intro a b; simp only [salesBefore, Bool.or_eq_true, decide_eq_true_eq]; omega)
    (by intro a b ab ba; apply Fin.ext
        simp only [salesBefore, decide_eq_true_eq] at ab ba; omega)
  let top := sorted.sliceHead order 2
  .ok (String.intercalate "\n" ("id" :: top.rows.map (fun row => toString (row.val + 1))))

private def c70 : Outcome String := do
  let keys : Vector Nat 3 := #v[1, 1, 2]
  let result ← distinctKeys (domain := ⟨13, 3⟩) .skip keys.get (fun _ => false)
  pure (String.intercalate "\n" ("id" :: result.map toString))

private def c36 : Outcome String :=
  let render (values : List RInt) :=
    "[" ++ String.intercalate ", " (values.map fun value => toString value.val) ++ "]"
  .ok (tuple [
    render (integerRangeValues (integer 1) (integer 5) true true).reverse,
    render (integerSequence (integer 1) (integer 5) (integer 2) (by decide)),
    render (integerSequence (integer 5) (integer 1) (integer 1) (by decide))])

example : (integerSequence (integer 5) (integer 0) (integer (-2)) (by decide)).map
    Subtype.val = [5, 3, 1] := rfl
example : (integerRangeValues (integer 1) (integer 3) false false).map Subtype.val = [2] := rfl
example : integerRangeValues (integer intMax) (integer intMax) false true = [] := rfl
example : integerRangeValues (integer (-intMax)) (integer (-intMax)) true false = [] := rfl
example : indexVector #v[10, 20, 30] (integer 1) = some (10 : Nat) := rfl
example : indexVector #v[10, 20, 30] (integer 0) = (none : Option Nat) := rfl
example : indexVector (#v[] : Vector Nat 0) (integer 1) = none := rfl

private def groupMeasurements : Vector Nat 3 := #v[2, 9, 4]
private def groupKeys : Vector (Option String) 3 := #v[some "A", none, some "A"]

private def groupedMeans : Outcome (List (Option Float)) := do
  let partition ← Grouping.start (domain := ⟨10, 3⟩) groupKeys.get Option.isNone .skip
  let summary ← partition.summarize fun _ group =>
    fixtureMean (group.rows.map fun row => (groupMeasurements.get row).toFloat)
  pure ((List.finRange 3).map fun row => (partition.broadcastSummary summary row).join)

private def groupedMeanRows : Outcome (List String) := do
  let means ← groupedMeans
  pure ((List.finRange 3).zipWith (fun row mean =>
    let key := renderOption (fun value => (Lean.Json.str value).compress) (groupKeys.get row)
    s!"{key},{groupMeasurements.get row},{renderOption renderFloat mean}") means)

private def c105 : Outcome String := do
  let rows ← groupedMeanRows
  pure (String.intercalate "\n" ("g,x,m" :: rows))

private def c57 : Outcome String := do
  let rows ← groupedMeanRows
  let changes := groupMeasurements.toList.map (· + 1)
  pure (String.intercalate "\n" ("g,x,m,y" :: rows.zipWith (fun row change => s!"{row},{change}") changes))

private def c107 : Outcome String := do
  let before : Vector String 3 := #v["A", "A", "B"]
  let measurements : Vector Float 3 := #v[1.0, 3.0, 5.0]
  let partition ← Grouping.start (domain := ⟨11, 3⟩) before.get (fun _ => false) .skip
  let after : Vector String 3 := Vector.replicate 3 "Z"
  let summary ← partition.summarize fun _ group => fixtureMean (group.rows.map measurements.get)
  let rows := (List.finRange 3).map fun row =>
    let label := (Lean.Json.str (after.get row)).compress
    let mean := (partition.broadcastSummary summary row).join
    s!"{renderFloat (measurements.get row)},{label},{renderOption renderFloat mean}"
  pure (String.intercalate "\n" ("value,group,m" :: rows))

private def c54 : Outcome String := do
  let cells : Vector (Option RInt) 3 := #v[none, some (integer (-1)), some (integer 2)]
  let retained ← selectRows
    (fun row => filterDecision .keep ((cells.get row).map fun value => decide (value.val > 0)))
    (List.finRange 3)
  pure (String.intercalate "\n" ("x" :: retained.rows.map fun row =>
    renderOption (fun value => toString value.val) (cells.get row)))

private def ordersCustomers : JoinKeys ⟨7, 3⟩ ⟨8, 2⟩ Nat where
  leftKey := (#v[some 1, none, some 3]).get
  rightKey := (#v[some 1, some 2]).get

private def c15 : Option String := do
  let origins ← ordersCustomers.run .left .manyToOne .skip false
  let orders : Vector Nat 3 := #v[10, 11, 12]
  let names : Vector String 2 := #v["Ann", "Bo"]
  let observations ← origins.mapM fun origin => do
    let order ← origin.leftRow
    let name := origin.rightRow.map names.get
    pure (orders.get order, name)
  let rendered := observations.mergeSort (fun a b => a.1 ≤ b.1)
  pure (String.intercalate "\n" ("order,name" :: rendered.map fun (order, name) =>
    s!"{order},{renderOption (fun name => (Lean.Json.str name).compress) name}"))

example : ordersCustomers.run .left .manyToOne .skip true = none := rfl
example : ordersCustomers.run .left .manyToOne .error false = none := rfl

-- Coverage on a left join allows unused right rows.
example :
    let keys : JoinKeys ⟨7, 1⟩ ⟨8, 2⟩ Nat :=
      { leftKey := fun _ => some 1, rightKey := ordersCustomers.rightKey }
    keys.run .left .manyToOne .skip true = some [.matched 0 0] ∧
      keys.run .inner .manyToOne .skip true = none := ⟨rfl, rfl⟩

-- Two observations with the same key are distinct even when they match one row.
example :
    let keys : JoinKeys ⟨7, 2⟩ ⟨8, 1⟩ Nat :=
      { leftKey := fun _ => some 1, rightKey := fun _ => some 1 }
    keys.run .inner .manyToOne .skip true = some [.matched 0 0, .matched 1 0] ∧
      keys.run .inner .oneToOne .skip true = none ∧
      keys.filterLeft true = [0, 1] := ⟨rfl, rfl, rfl⟩

example :
    let keys : JoinKeys ⟨7, 1⟩ ⟨8, 1⟩ Nat := ⟨fun _ => none, fun _ => none⟩
    keys.run .full .manyToMany .skip false = some [.leftOnly 0, .rightOnly 0] ∧
      keys.filterLeft false = [0] := ⟨rfl, rfl⟩

example : (JoinKeys.Origin.rightOnly 1).coalescedKey ordersCustomers = some 2 := rfl

example : (divInt (integer (-7)) (integer 3) (by decide)).val = -2 := rfl
example : (modInt (integer (-7)) (integer 3) (by decide)).val = 2 := rfl
example : (modInt (integer 7) (integer (-3)) (by decide)).val = -2 := rfl
example : (divInt (integer (-intMax)) (integer (-1)) (by decide)).val = intMax := rfl
example : subtractInt (integer intMax) (integer (-1)) = .error .arithmeticOverflow := rfl
example : subtractInt (integer (-intMax)) (integer 1) = .error .arithmeticOverflow := rfl
example : subtractInt (integer (-intMax)) (integer (-intMax)) = .ok (integer 0) := rfl
example : (absInt (integer (-intMax))).val = intMax := rfl
example : sumBool .skip [some true, none, some false, some true] = .ok (some (integer 2)) := rfl
example : sumBool .keep [some true, none] = .ok none := rfl
example : minInt .skip [none, some (integer 4), some (integer (-2))] = .ok (some (integer (-2))) := rfl
example : maxInt .keep [some (integer 4), none] = .ok none := rfl
example : minInt .error [some (integer 4), none] = .error .missingValue := rfl
example : maxInt .skip [none] = .ok none := rfl

example :
    let keys : JoinKeys ⟨7, 2⟩ ⟨8, 2⟩ Nat :=
      ⟨(#v[some 1, some 2]).get, (#v[some 2, some 3]).get⟩
    (keys.run .full .oneToOne .error false).map
      (fun rows => rows.map (fun origin => origin.coalescedKey keys)) =
      some [some 2, some 1, some 3] := rfl

example :
    ordersCustomers.runFilterLeft true .skip = some [0] ∧
      ordersCustomers.runFilterLeft false .skip = some [1, 2] ∧
      ordersCustomers.runFilterLeft false .error = none := ⟨rfl, rfl, rfl⟩

example : anyWithPolicy .skip [none] = .ok (some false) := rfl
example : allWithPolicy .skip [] = .ok (some true) := rfl
example : anyWithPolicy .keep [none, some true] = .ok (some true) := rfl
example : allWithPolicy .keep [none, some true] = .ok none := rfl
example : allWithPolicy .error [some false, none] = .error .missingValue := rfl

private def reverseGroup : Group ⟨9, 2⟩ := ⟨[0, 1], by decide⟩
private def reverseScope := EvaluationScope.group reverseGroup

private def reverseOrder : OrderedScope reverseScope where
  member slot := ⟨slot.rev, by
    change slot.rev ∈ ([0, 1] : List (Fin 2))
    have bound : slot.rev.val < 2 := slot.rev.isLt
    have value : slot.rev.val = 0 ∨ slot.rev.val = 1 := by omega
    rcases value with zero | one
    · exact List.mem_cons.mpr (.inl (Fin.ext zero))
    · exact List.mem_cons.mpr (.inr (List.mem_cons.mpr (.inl (Fin.ext one))))⟩
  position row := row.val.rev
  member_position row := Subtype.ext (Fin.rev_rev row.val)
  position_member slot := Fin.rev_rev slot

private def reverseValues : ScopedCalculation reverseScope (Option Nat) :=
  .pointwise (fun row => .ok (if row.val = 0 then some 42 else none))

-- With local order [1, 0], only row 1 uses the default for lag.
example : ValuesAt.toList <$>
    (reverseOrder.shift .lag 1 (some 99) reverseValues).run reverseScope.members =
      .ok [none, some 99] := rfl

-- Demand for row 1 alone can still read row 0 through the checked local order.
example : ValuesAt.toList <$>
    (reverseOrder.shift .lead 1 (some 99) reverseValues).run (reverseScope.members.drop 1) =
      .ok [some 42] := rfl

private def optionalFloatType : ContextType Unit := .calculation ()

private def forwardedMean (demand : PolicyDemand) (policy : PolicyContext)
    {domain : Domain} (group : Group domain) (cells : Vector (Option Float) domain.size) :
    Outcome (Option Float) := do
  let context : ConsumptionContext := { scope := .group group, policy }
  let needs : List Requirement := [.collection .group, .missing demand]
  let mean : ContextTerm (fun _ : Unit => Option Float) [optionalFloatType]
      (.function needs optionalFloatType optionalFloatType) [] :=
    .reducer .group demand fun selected values =>
      match selected, values.any Option.isNone with
      | .keep, true => .ok none
      | .error, true => .error .missingValue
      | _, _ => fixtureMean (values.filterMap id)
  let call := ContextTerm.apply
    (.apply (.forward needs optionalFloatType optionalFloatType) mean) (.variable .first)
  let environment : ContextEnvironment (fun _ : Unit => Option Float) context [optionalFloatType]
    | _, .first => .pointwise fun row => .ok (cells.get row)
  match call.run context environment with
  | .error _ => .error .missingValue
  | .ok calculation =>
    let result ← calculation.run (context.scope.members.take 1)
    pure result.toList.head?.join

private def c100 : Outcome String := do
  let group : Group ⟨0, 3⟩ := ⟨[0, 1, 2], by decide⟩
  let cells := #v[some 1.0, none, some 3.0]
  let caller : PolicyContext := { verb := some .keep }
  let fixed ← forwardedMean (PolicyDemand.capture none (some .skip)) caller group cells
  let inherited ← forwardedMean (PolicyDemand.capture none none) caller group cells
  if inherited.isSome then .error .missingValue
  else pure (renderFloatColumn "m" [fixed])

private def c101 : Outcome String := do
  let cells := #v[none, some 5.0, some 2.0]
  let groupA : Group ⟨0, 3⟩ := ⟨[0, 1], by decide⟩
  let groupB : Group ⟨0, 3⟩ := ⟨[2], by decide⟩
  let caller : PolicyContext := { verb := some .skip }
  let a ← forwardedMean .unresolved caller groupA cells
  let b ← forwardedMean .unresolved caller groupB cells
  pure (String.intercalate "\n" ["g,m", "\"A\"," ++ renderOption renderFloat a,
    "\"B\"," ++ renderOption renderFloat b])

private def c110 : Outcome String := do
  let x : Vector RInt 3 := #v[integer intMax, integer 1, integer 1]
  let groupA : Group ⟨3, 3⟩ := ⟨[0, 1], by decide⟩
  let groupB : Group ⟨3, 3⟩ := ⟨[2], by decide⟩
  let evaluate (group : Group ⟨3, 3⟩) : Outcome (List (Option RInt)) := do
    let scope := EvaluationScope.group group
    let test : ScopedCalculation scope Bool := .pointwise (fun row => .ok (decide ((x.get row).val < 0)))
    let values : ScopedCalculation scope (Option RInt) := .pointwise (fun row => .ok (some (x.get row)))
    let zero : ScopedCalculation scope (Option RInt) := .broadcast (fun _ => .ok (some (integer 0)))
    let result ← (test.ifThenElse (values.reduce (sumInt .skip)) zero).run scope.members
    pure result.toList
  let a ← evaluate groupA
  let b ← evaluate groupB
  let render (label : String) (rows : List (Row ⟨3, 3⟩)) (results : List (Option RInt)) :=
    rows.zipWith (fun row value =>
      s!"{(Lean.Json.str label).compress},{(x.get row).val},{renderOption (fun n => toString n.val) value}") results
  pure (String.intercalate "\n" ("g,x,r" :: (render "A" groupA.rows a ++ render "B" groupB.rows b)))

private def renderBool (value : Bool) : String := if value then "TRUE" else "FALSE"

private def quote (text : String) : String := "\"" ++ text ++ "\""

private def renderTable (header : List String) (rows : List (List String)) : String :=
  String.intercalate "\n" ((header :: rows).map (String.intercalate ","))

private def reductionInsideConditional : Outcome String := do
  let group : Group ⟨0, 2⟩ := ⟨[0, 1], by decide⟩
  let scope := EvaluationScope.group group
  let g := ["A", "A"]
  let x : Vector Float 2 := #v[2.0, 4.0]
  let flag : Vector Bool 2 := #v[true, false]
  let flags : ScopedCalculation scope Bool := .pointwise (fun row => .ok (flag.get row))
  let values : ScopedCalculation scope Float := .pointwise (fun row => .ok (x.get row))
  let zero : ScopedCalculation scope (Option Float) := .broadcast (fun _ => .ok (some 0.0))
  let result ← (flags.ifThenElse (values.reduce fixtureMean) zero).run scope.members
  let rows := ((g.zip x.toList).zip (flag.toList.zip result.toList)).map
    fun ((label, value), (bit, r)) =>
      [quote label, renderFloat value, renderBool bit, renderOption renderFloat r]
  pure (renderTable ["g", "x", "flag", "r"] rows)

private def reductionInsideCoalesce : Outcome String := do
  let x : Vector (Option Float) 3 := #v[none, some 5.0, some 2.0]
  let y : Vector Float 3 := #v[1.0, 3.0, 7.0]
  let groupA : Group ⟨1, 3⟩ := ⟨[0, 1], by decide⟩
  let groupB : Group ⟨1, 3⟩ := ⟨[2], by decide⟩
  let evaluate (group : Group ⟨1, 3⟩) : Outcome (List (Option Float)) := do
    let scope := EvaluationScope.group group
    let left : ScopedCalculation scope (Option Float) :=
      .pointwise (fun row => .ok (x.get row))
    let values : ScopedCalculation scope Float := .pointwise (fun row => .ok (y.get row))
    let cells ← (left.coalesce (values.reduce fixtureMean) some).run scope.members
    pure cells.toList
  let a ← evaluate groupA
  let b ← evaluate groupB
  let g := ["A", "A", "B"]
  let rows := ((g.zip x.toList).zip (y.toList.zip (a ++ b))).map
    fun ((label, left), (value, r)) =>
      [quote label, renderOption renderFloat left, renderFloat value,
        renderOption renderFloat r]
  pure (renderTable ["g", "x", "y", "r"] rows)

private def floatType : ContextType Unit := .calculation ()
private def centerNeeds := [Requirement.collection .group, .missing (.fixed .skip)]

private def centerHelper :
    ContextTerm (fun _ : Unit => Float) [floatType] (.function centerNeeds floatType floatType) [] :=
  .lambda (.combine (fun value mean => .ok (value - mean))
    (.variable .first)
    (.apply (.reducer (output := ()) .group (.fixed .skip) fun _ values =>
      if values.isEmpty then .error .missingValue else .ok (values.sum / values.length.toFloat))
      (.variable .first)))

private def contextualHigherOrderHelper : Outcome String := do
  let cells : Vector Float 3 := #v[1.0, 3.0, 5.0]
  let groupA : Group ⟨2, 3⟩ := ⟨[0, 1], by decide⟩
  let groupB : Group ⟨2, 3⟩ := ⟨[2], by decide⟩
  let applyCenter : ContextTerm (fun _ : Unit => Float) [floatType] floatType centerNeeds :=
    .apply (.apply (.forward centerNeeds floatType floatType) centerHelper) (.variable .first)
  let evaluate (group : Group ⟨2, 3⟩) : Outcome (List Float) := do
    let context : ConsumptionContext := { scope := .group group }
    let environment : ContextEnvironment (fun _ : Unit => Float) context [floatType]
      | _, .first => .pointwise (fun row => .ok (cells.get row))
    match applyCenter.run context environment with
    | .error _ => .error .missingValue
    | .ok calculation => ValuesAt.toList <$> calculation.run context.scope.members
  let a ← evaluate groupA
  let b ← evaluate groupB
  let render (label : String) (rows : List (Row ⟨2, 3⟩)) (results : List Float) :=
    rows.zipWith (fun row value =>
      s!"{(Lean.Json.str label).compress},{renderFloat (cells.get row)},{renderFloat value}") results
  pure (String.intercalate "\n" ("group,value,z" :: (render "A" groupA.rows a ++ render "B" groupB.rows b)))

private def c139 : Outcome String := do
  let scope := EvaluationScope.vector 3
  let missingFirst : ScopedCalculation scope (Option RInt) :=
    ScopedCalculation.ofCore (t := .optional .int) (.vector #v[none, some (integer 10), some (integer 20)])
  let missingLast : ScopedCalculation scope (Option RInt) :=
    ScopedCalculation.ofCore (t := .optional .int) (.vector #v[some (integer 10), some (integer 20), none])
  let results ← [missingFirst.reduceWhole (firstWithPolicy .keep),
    missingFirst.reduceWhole (firstWithPolicy .skip),
    missingLast.reduceWhole (lastWithPolicy .keep),
    missingLast.reduceWhole (lastWithPolicy .skip)].mapM id
  pure (tuple (results.map (renderOption (fun value => toString value.val))))

private def c138 : Outcome String := do
  let scope := EvaluationScope.vector 4
  let values : ScopedCalculation scope (Option RInt) :=
    ScopedCalculation.ofCore (t := .optional .int) (.vector #v[some (integer 1), some (integer 2), none, none])
  let kept ← values.reduceWhole (distinctCount .keep)
  let skipped ← values.reduceWhole (distinctCount .skip)
  pure (tuple [toString kept.val, toString skipped.val])

-- inactive-branch-overflow exercises both paths with the same overflowing group.
private def group : Group ⟨0, 2⟩ := ⟨[0, 1], by decide⟩

private def groupSum (rows : List (Row ⟨0, 2⟩)) : Outcome (Option RInt) :=
  sumInt .skip (rows.map fun row => some (if row.val = 0 then integer intMax else integer 1))

example : guardedReduction group (fun _ => false) groupSum = .ok [] := rfl

example : guardedReduction group (fun row => row.val = 0) groupSum =
    .error .arithmeticOverflow := rfl

-- int-sum-overflow-any-order: the magnitudes sum past the Int range, so the sum overflows in any order.
example : sumInt .skip [some (integer intMax), some (integer 1), some (integer (-intMax))] =
    .error .arithmeticOverflow := rfl

example : sumInt .keep [some (integer 2), none] = .ok none := rfl
example : sumInt .error [some (integer 2), none] = .error .missingValue := rfl

-- lexical-policy-against-verb-policy's two helpers share a caller but differ in lexical capture.
private def caller : PolicyContext := { verb := some .keep }

example : (PolicyDemand.capture none (some .skip)).resolve caller = .ok .skip := rfl
example : (PolicyDemand.capture none none).resolve caller = .ok .keep := rfl

-- A missing left cell on an inactive row cannot demand the fallback.
private def leftCell (row : Row ⟨0, 2⟩) : Outcome (Option RInt) :=
  .ok (if row.val = 0 then some (integer 2) else none)

example : group.coalesce (fun row => row.val = 0) leftCell groupSum =
    .ok [(0, some (integer 2))] := rfl

-- Activating the missing cell demands the sum over both rows, which overflows.
example : group.coalesce (fun row => row.val = 1) leftCell groupSum =
    .error .arithmeticOverflow := rfl

-- The failing row is inactive in the lifted choice and the fallback succeeds.
private def guardedAdd : Expr (.column ⟨0, 2⟩) (.required .int) :=
  .ifThenElse (.column fun row => row.val = 1)
    (.add .right (.column fun row => if row.val = 0 then integer intMax else integer 2)
      (.literal (integer 1)))
    (.broadcast (.literal (integer 0)))

example : guardedAdd.eval 0 = .ok (integer 0) := rfl
example : guardedAdd.eval 1 = .ok (integer 3) := rfl

private def plus : ScalarBody [.required .int, .required .int] (.required .int) :=
  .add (.arg .first) (.arg (.next .first))

private def vectorArguments {t : Ty} :
    Parameter [.required .int, .required .int] t → LiftArgument t (.vector 2)
  | .first => .vector #v[integer 2, integer intMax]
  | .next .first => .scalar (integer 1)

private def vectorAdd := plus.lower (fun param => (vectorArguments param).toCore)

example : vectorAdd.eval 0 = .ok (integer 3) := rfl
example : vectorAdd.eval 1 = .error .arithmeticOverflow := rfl

example : Align.infer (.vector 1) (.vector 2) = none := rfl
example : Align.infer (.vector 2) (.column ⟨0, 2⟩) = none := rfl
example : Align.infer (.column ⟨0, 2⟩) (.column ⟨1, 2⟩) = none := rfl
example : AlignArguments.infer [.vector 2, .scalar, .vector 3] = none := rfl
example : AlignArguments.infer [.column ⟨0, 2⟩, .scalar, .column ⟨1, 2⟩] = none := rfl

private def groupScope := EvaluationScope.group group

private def groupedFallback : ScopedCalculation groupScope (Option RInt) :=
  let source : ScopedCalculation groupScope (Row ⟨0, 2⟩) := .pointwise (.ok ·)
  (ScopedCalculation.pointwise leftCell).coalesce (source.reduce groupSum) some

private def guardedGroupSum (select : Row ⟨0, 2⟩ → Bool) :
    ScopedCalculation groupScope (Option RInt) :=
  let input : ScopedCalculation groupScope (Row ⟨0, 2⟩) := .pointwise (.ok ·)
  (ScopedCalculation.pointwise (fun row => .ok (select row))).guard (input.reduce groupSum) id

example : ValuesAt.toList <$> (guardedGroupSum (fun _ => false)).run groupScope.members =
    .ok [none, none] := rfl

example : ValuesAt.toList <$> (guardedGroupSum (fun row => row.val == 0)).run groupScope.members =
    .error .arithmeticOverflow := rfl

example : ValuesAt.toList <$> groupedFallback.run (groupScope.members.filter (·.val.val == 0)) =
    .ok [some (integer 2)] := rfl

example : ValuesAt.toList <$> groupedFallback.run (groupScope.members.filter (·.val.val == 1)) =
    .error .arithmeticOverflow := rfl

private def vectorScope := EvaluationScope.vector 2

private def vectorValues : ScopedCalculation vectorScope (Option RInt) :=
  ScopedCalculation.ofCore (t := .optional .int) (.vector #v[some (integer 3), some (integer 4)])

private def vectorReduction : ScopedCalculation vectorScope (Option RInt) :=
  vectorValues.reduce (sumInt .skip)

example : ValuesAt.toList <$>
    vectorReduction.run (vectorScope.members.filter (·.val.val == 1)) =
    .ok [some (integer 7)] := rfl

example :
    let empty : ScopedCalculation (.vector 0) (Option RInt) := .pointwise (fun _ => .ok none)
    empty.reduceWhole (sumInt .skip) = .ok none := rfl

example :
    let shifted := vectorValues.zipWith vectorReduction (lift₂ addInt)
    shifted.reduceWhole (sumInt .skip) = .ok (some (integer 21)) := rfl

example :
    let body : ScalarBody [.optional .int, .optional .int] (.optional .int) :=
      .addOptional (.arg .first) (.arg (.next .first))
    let shifted := ScopedCalculation.call body (.cons vectorValues (.cons vectorReduction .nil))
    shifted.reduceWhole (sumInt .skip) = .ok (some (integer 21)) := rfl

example :
    let body : ScalarBody [.required .int] (.required .int) := .literal (integer 0)
    let failing : ScopedCalculation vectorScope RInt := .broadcast (fun _ => .error .arithmeticOverflow)
    ValuesAt.toList <$> (ScopedCalculation.call body (.cons failing .nil)).run vectorScope.members =
      .error .arithmeticOverflow := rfl

example :
    let body : ScalarBody [.required .int] (.required .int) := .literal (integer 0)
    let arguments : OrdinaryArguments (.vector 0) [.required .int] :=
      .cons (fun _ => .error .arithmeticOverflow) .nil
    (body.callOrdinary arguments []) = .error .arithmeticOverflow := rfl

example :
    let left : ScopedCalculation vectorScope (Option Bool) :=
      .pointwise (fun _ => .ok (some false))
    let right : ScopedCalculation vectorScope (Option Bool) :=
      .broadcast (fun _ => .error .arithmeticOverflow)
    ValuesAt.toList <$> (ScopedCalculation.boolean false left right).run vectorScope.members =
      .ok [some false, some false] := rfl

private def amountStage (stamp : Nat) (cells : Vector RInt 2) : Stage where
  domain := ⟨stamp, 2⟩
  schema name := if name = "amount" then some (.required .int) else none
  read := fun name t found row => by
    change (if name = "amount" then some (.required .int) else none) = some t at found
    split at found
    · cases found
      exact cells.get row
    · cases found

private def addCapturedOffset : DeferredColumn (.required .int) where
  captured := [.required .int]
  lexical := fun {_} param => match param with
    | .first => integer 1
  parameters := [.required .int, .required .int]
  inputs := .cons (.column "amount") (.cons (.lexical .first) .nil)
  body := plus

example :
    (addCapturedOffset.lower (amountStage 2 #v[integer 10, integer 20])).map
      (fun expression => expression.eval (0 : Fin 2)) = .ok (.ok (integer 11)) := rfl

example :
    (addCapturedOffset.lower (amountStage 3 #v[integer 30, integer 40])).map
      (fun expression => expression.eval (0 : Fin 2)) = .ok (.ok (integer 31)) := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    let inclusion : RowInclusion source.domain ⟨4, 1⟩ :=
      ⟨fun _ => (1 : Fin 2), by
        intro a b order
        have oneRow := b.isLt
        change b.val < 1 at oneRow
        omega, by decide⟩
    (addCapturedOffset.lower (source.restrict inclusion)).map
      (fun expression => expression.eval (0 : Fin 1)) = .ok (.ok (integer 21)) := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    let predicate : Expr (.column source.domain) (.optional .bool) :=
      .column (fun row => if row.val = 0 then none else some true)
    (source.filter 4 (by decide) predicate .skip).map
      (fun result => result.selected.rows.map Fin.val) = .ok [1] := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    let predicate : Expr (.column source.domain) (.optional .bool) :=
      .column (fun row => if row.val = 0 then none else some true)
    source.filter 4 (by decide) predicate .error = .error .missingValue := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    let updated := source.withColumn "amount" (.required .int) (fun _ => integer 30)
    (addCapturedOffset.lower updated).map (fun expression => expression.eval (0 : Fin 2)) =
      .ok (.ok (integer 31)) := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    (source.resolveSelector []).map (fun selected => selected.project.domain.size) = .ok 2 := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    source.resolveSelector ["missing"] = .error (.absent "missing") := rfl

private def optionalKey (row : Row ⟨8, 3⟩) : Option Nat :=
  if row.val = 1 then none else some 4

example :
    (Grouping.start optionalKey Option.isNone .skip).map (fun partition => partition.keys) =
      .ok [some 4] := rfl

example :
    (Grouping.start optionalKey Option.isNone .keep).map (fun partition => partition.keys) =
      .ok [some 4, none] := rfl

example : Grouping.start optionalKey Option.isNone .error = .error .missingValue := rfl

example :
    let source := amountStage 2 #v[integer 10, integer 20]
    let predicate : Expr (.column source.domain) (.optional .bool) :=
      .column (fun row => if row.val = 0 then none else some true)
    (do
      let filtered ← source.filter 4 (by decide) predicate .skip
      match addCapturedOffset.lower filtered.stage with
      | .error _ => .error .missingValue
      | .ok measure =>
        let partition ← Grouping.start (domain := filtered.stage.domain) (fun _ => true)
          (fun _ => false) .skip
        let scope := EvaluationScope.group (partition.group true)
        let values := ScopedCalculation.ofCore (scope := scope) (t := .required .int) measure
        values.reduceWhole (fun measured => sumInt .skip (measured.map some))) =
      .ok (some (integer 21)) := rfl

private def optionalInt := ContextType.calculation (Ty.optional .int)
private def sumNeeds := [Requirement.collection .group, .missing .unresolved]

private def forwardedSum : ContextTerm Ty.denote [optionalInt] optionalInt sumNeeds :=
  .apply (.apply (.forward sumNeeds optionalInt optionalInt) (.reducer .group .unresolved sumInt))
    (.variable .first)

private def sumEnvironment (context : ConsumptionContext) :
    ContextEnvironment Ty.denote context [optionalInt]
  | _, .first => .broadcast (fun _ => .ok (some (integer 2)))

private def qualifiedSumEnvironment (context : ConsumptionContext) :
    QualifiedLocals context [optionalInt]
  | _, .first => .broadcast (fun _ => .ok (some (integer 2)))

private def acceptedContext : ConsumptionContext :=
  { scope := groupScope, policy := { verb := some .skip } }

example :
    (forwardedSum.run acceptedContext (sumEnvironment acceptedContext)).map
      (fun plan => ValuesAt.toList <$> plan.run groupScope.members) =
      .ok (.ok [some (integer 4), some (integer 4)]) := rfl

example :
    let context : ConsumptionContext := { scope := groupScope }
    forwardedSum.run context (sumEnvironment context) = .error (.missing .unresolved) := rfl

example :
    let context : ConsumptionContext := { scope := vectorScope, policy := { verb := some .skip } }
    forwardedSum.run context (sumEnvironment context) = .error (.collection .group) := rfl

private def sourceContext : SourceContext :=
  { lexical := fun name =>
      if name = "amount" then some ⟨.scalar, .required .int, .literal (integer 5)⟩ else none
    stage := some (amountStage 2 #v[integer 10, integer 20]) }

example :
    (SourceExpr.reference (.bare "amount")).infer sourceContext =
      .error (.ambiguousName "amount") := rfl

example :
    let source := SourceExpr.add (.reference (.column "amount")) (.missing .int)
    (source.infer sourceContext).map (fun result => (result.shape, result.type)) =
      .ok (.column ⟨2, 2⟩, .optional .int) := rfl

example :
    let source := SourceExpr.conditional (.boolean true) (.reference (.lexical "amount"))
      (.add (.integer intMax) (.integer 1))
    (match source.infer sourceContext with
     | .ok ⟨.scalar, .required .int, proof⟩ => some (proof.core.eval ())
     | _ => none) = some (.ok (integer 5)) := rfl

example :
    let unsolved := Monotype.variable 0
    let identity := Scheme.generalise [] (.arrow unsolved unsolved) []
    let boolean := Monotype.cell (.required .bool)
    let integer := Monotype.cell (.required .int)
    let first := identity.allocateInstance 1
    let second := identity.allocateInstance first.next
    let equations := [⟨first.type, Monotype.arrow boolean boolean⟩,
      ⟨second.type, Monotype.arrow integer integer⟩]
    (solveTypeEquations 12 equations).map (fun solved => (solved.assignment 1, solved.assignment 2)) =
      .ok (boolean, integer) := rfl

example :
    let a := Monotype.variable 0
    solveTypeEquations 4 [⟨a, .arrow a a⟩] = .error (.infiniteType 0) := rfl

example :
    let identity := OrdinarySource.lambda (.reference 0)
    let value := OrdinarySource.literal (.required .int) (integer 7)
    ((OrdinarySource.apply identity value).infer [] 12).map OrdinaryInferred.type =
      .ok (.cell (.required .int)) := rfl

example :
    let selfApplication := OrdinarySource.lambda (.apply (.reference 0) (.reference 0))
    selfApplication.infer [] 12 = .error (.unification (.infiniteType 0)) := rfl

private def identityType := Monotype.arrow (.variable 0) (.variable 0)
private def identityCore : OrdinaryCore [] identityType := .lambda (.reference 0 rfl)

example :
    let scheme := Scheme.generalise [] identityType []
    let identity := identityCore.closedSchemeValue (fun _ => Unit)
    let atBool : Bool → Bool := scheme.specialise identity (fun _ => .cell (.required .bool))
    atBool true = true := rfl

example :
    let scheme := Scheme.generalise [] identityType []
    let identity := identityCore.closedSchemeValue (fun _ => Unit)
    let atInt : RInt → RInt := scheme.specialise identity (fun _ => .cell (.required .int))
    atInt (integer 9) = integer 9 := rfl

private def capturedTypeCore :
    OrdinaryCore [.variable 0] (.arrow (.variable 1) (.variable 0)) :=
  .lambda (.reference 1 rfl)

example :
    let specialized : OrdinaryCore [.variable 0] (.arrow (.cell (.required .bool)) (.variable 0)) :=
      capturedTypeCore.specialiseDefinition (fun _ => .cell (.required .bool))
    specialized.erase = capturedTypeCore.erase :=
  capturedTypeCore.specialiseDefinition_erases _

example :
    let ty := Monotype.cell (.required .bool)
    (identityCore.checkInstance (.arrow ty ty) 12).map (·.core.erase) =
      .ok identityCore.erase := rfl

example :
    let ty := Monotype.cell (.required .bool)
    capturedTypeCore.checkInstance (.arrow ty ty) 12 = .error .unsolved := rfl

example :
    let source := NamedOrdinary.lambda "x" (.lambda "x" (.reference "x"))
    (source.resolve []).map Sigma.fst = .ok (.lambda (.lambda (.reference 0))) := rfl

example :
    let identity := NamedOrdinary.lambda "x" (.reference "x")
    let value := NamedOrdinary.literal (.required .int) (integer 7)
    ((NamedOrdinary.apply identity value).infer [] 12).map (·.inferred.type) =
      .ok (.cell (.required .int)) := rfl

example : (encodeIntegerExactly (integer intMax)).isSome = true := by decide
example : (encodeIntegerExactly (integer (-intMax))).isSome = true := by decide
example : ¬ Portable 9007199254740992 := by decide

-- Moving a guarded expression into an ordinary argument can expose failure.
private def overflowingConstant : Expr .scalar (.required .int) :=
  .add .scalar (.literal (integer intMax)) (.literal (integer 1))

example :
    let guarded : Expr (.vector 2) (.required .int) :=
      .ifThenElse (.broadcastVector (.literal false)) (.broadcastVector overflowingConstant)
        (.broadcastVector (.literal (integer 0)))
    guarded.eval 0 = .ok (integer 0) := rfl

example :
    let body : ScalarBody [.required .int] (.required .int) :=
      .ifThenElse (.literal false) (.arg .first) (.literal (integer 0))
    let arguments : OrdinaryArguments vectorScope [.required .int] :=
      .cons (fun _ => LiftArgument.scalar <$> overflowingConstant.eval ()) .nil
    body.callOrdinary arguments vectorScope.members = .error .arithmeticOverflow := rfl

private def permittedReduction (result : Outcome RInt) : Prop :=
  result = .ok (integer 0) ∨ result = .ok (integer 1)

private def divisorSite : EvidenceSite :=
  { snapshot := 4, stage := 7, target := 1, scope := groupScope, active := groupScope.members }

-- The observed nonzero sum cannot discharge a check when another permitted
-- evaluation of the same reduction yields zero.
example : ¬ CheckEvidence divisorSite permittedReduction (fun value => value.val != 0) :=
  CheckEvidence.counterexample divisorSite permittedReduction _ (integer 0) (Or.inl rfl) rfl

example :
    let functionType := ContextType.function sumNeeds optionalInt optionalInt
    let forward := ContextualSource.lambda functionType
      (.lambda optionalInt (.apply (.reference 1) (.reference 0)))
    let source := ContextualSource.apply (.apply forward (.sum .group .unresolved))
      (.literal (.optional .int) (some (integer 2)))
    (source.infer []).map (fun inferred => (inferred.type, inferred.needs)) =
      .ok (optionalInt, sumNeeds) := rfl

private def guardedSource : ContextualSource :=
  .conditional (.literal (.required .bool) false)
    (.apply (.sum .group (.fixed .error)) (.literal (.optional .int) none))
    (.literal (.required .int) (integer 0))

example :
    (guardedSource.infer []).map (fun inferred => (inferred.type, inferred.needs)) =
      .ok (optionalInt, [.collection .group, .missing (.fixed .error)]) := rfl

example :
    (match guardedSource.infer [] with
     | .ok ⟨.calculation (.optional .int), _, proof⟩ =>
       match proof.core.run acceptedContext (fun {_} binding => nomatch binding) with
       | .ok plan => some (ValuesAt.toList <$> plan.run groupScope.members)
       | .error _ => none
     | _ => none) = some (.ok [some (integer 0), some (integer 0)]) := rfl

private def vectorSumSource (size : Nat) : ContextualSource :=
  .apply (.sumVector size .unresolved)
    (.vector (.optional .int) 3 #v[some (integer 2), some (integer 3), some (integer 4)])

example :
    ((vectorSumSource 3).infer []).map (·.needs) = .ok [.missing .unresolved] := rfl

example :
    (vectorSumSource 2).infer [] =
      .error (.incompatibleArgument (.vectorValue 2 (.optional .int)) (.vectorValue 3 (.optional .int))) := rfl

example :
    (match (vectorSumSource 3).infer [] with
     | .ok ⟨.calculation (.optional .int), _, proof⟩ =>
       match proof.core.run acceptedContext (fun {_} binding => nomatch binding) with
       | .ok plan => some (ValuesAt.toList <$> plan.run groupScope.members)
       | .error _ => none
     | _ => none) = some (.ok [some (integer 9), some (integer 9)]) := rfl

private def mixedScopeResult : Option (Outcome (List (Option RInt))) :=
  let grouped := ContextualSource.apply (.sum .group .unresolved)
    (.literal (.optional .int) (some (integer 2)))
  let source := ContextualSource.add grouped (vectorSumSource 3)
  match source.infer [] with
  | .ok ⟨.calculation (.optional .int), _, proof⟩ =>
    match proof.core.run acceptedContext (fun {_} binding => nomatch binding) with
    | .ok plan => some (ValuesAt.toList <$> plan.run groupScope.members)
    | .error _ => none
  | _ => none

private def firstSource := ContextualSource.apply (.first .group .unresolved)
  (.literal (.optional .int) (some (integer 2)))

private def orderedContext : ConsumptionContext :=
  { acceptedContext with order := some ⟨Fin.val, by decide⟩ }

example :
    (firstSource.infer []).map (·.needs) =
      .ok [.collection .group, .order, .missing .unresolved] := rfl

example :
    (match firstSource.infer [] with
     | .ok ⟨.calculation (.optional .int), _, proof⟩ =>
       match proof.core.run acceptedContext (fun {_} binding => nomatch binding) with
       | .error .order => true
       | _ => false
     | _ => false) = true := rfl

example :
    (match firstSource.infer [] with
     | .ok ⟨.calculation (.optional .int), _, proof⟩ =>
       match proof.core.run orderedContext (fun {_} binding => nomatch binding) with
       | .ok plan => some (ValuesAt.toList <$> plan.run groupScope.members)
       | .error _ => none
     | _ => none) = some (.ok [some (integer 2), some (integer 2)]) := rfl

example : firstWithPolicy .skip [none, some (integer 2)] = .ok (some (integer 2)) := rfl
example : firstWithPolicy .keep [none, some (integer 2)] = .ok none := rfl
example : firstWithPolicy .error [some (integer 2), none] = .error .missingValue := rfl

example :
    let subject : ScopedCalculation vectorScope (Option RInt) :=
      .pointwise (fun row => .ok (if row.val == 0 then none else some (integer 4)))
    let fallback : ScopedCalculation vectorScope RInt :=
      .broadcast (fun _ => .ok (integer 0))
    ValuesAt.toList <$> (subject.matchOptional (fun value => addInt value (integer 1)) fallback).run
      vectorScope.members = .ok [integer 0, integer 5] := rfl

private def vectorArithmeticSource : SourceExpr :=
  .add (.integerVector [1, 2, 3]) (.integerVector [1, 2])

private def emptySourceContext : SourceContext := { lexical := fun _ => none }

private def observeIntVector : (shape : Shape) → (type : Ty) →
    (List (Position shape) → Outcome (List type.denote)) → Option (Outcome (List Int))
  | .vector size, .required .int, run => some (List.map Subtype.val <$> run (List.finRange size))
  | _, _, _ => none

private def c165 : Except String String := do
  let square : PointwiseFunction := ⟨1, .multiply (.parameter 0) (.parameter 0)⟩
  let .ok inferred := square.inferCall emptySourceContext [.integerVector [1, 2, 3]]
    | .error "square call failed to infer"
  let some (.ok squared) := observeIntVector inferred.shape inferred.type inferred.run
    | .error "square call failed to produce an integer vector"
  let addition : SourceExpr := .add (.integerVector [1, 2]) (.integerVector [3, 4])
  let .ok inferred := addition.infer emptySourceContext
    | .error "vector addition failed to infer"
  let some (.ok added) := observeIntVector inferred.shape inferred.type
      (fun positions => positions.mapM inferred.derivation.core.eval)
    | .error "addition failed to produce an integer vector"
  let render := fun values : List Int => "[" ++ String.intercalate ", " (values.map toString) ++ "]"
  pure (tuple [render squared, render added])

private def mixedLiftingContext : SourceContext :=
  { lexical := fun name => if name = "flags" then
      some ⟨.vector 2, .required .bool, .vector #v[true, false]⟩
    else none }

example :
    let helper : PointwiseFunction := ⟨2, .conditional (.parameter 1) (.parameter 0) (.parameter 0)⟩
    let inferred := helper.inferCall mixedLiftingContext
      [.integerVector [1, 2, 3], .reference (.lexical "flags")]
    inferred.toOption.map (fun call => (call.shape, call.parameters)) =
      some (.vector 2, [.vector 3 (.required .int), .required .bool]) := by decide

example :
    let helper : PointwiseFunction := ⟨2, .parameter 0⟩
    helper.inferCall emptySourceContext [.integer 1] = .error (.arity 2 1) := rfl

example :
    let helper : PointwiseFunction := ⟨2, .add (.parameter 0) (.parameter 1)⟩
    let inferred := helper.inferCall emptySourceContext [.integerVector [1, 2], .missing .int]
    inferred.toOption.map (fun call => (call.shape, call.type)) =
      some (.vector 2, .optional .int) := by decide

private def pointwiseFunctionContext : SourceContext :=
  { lexical := fun _ => some ⟨.scalar, .function (.required .int) (.required .int),
      .literal (fun value => multiplyInt value value)⟩ }

private def liftedHigherOrder : Option (List Int) := do
  let helper : PointwiseFunction := ⟨2, .apply (.parameter 0) (.parameter 1)⟩
  let inferred ← (helper.inferCall pointwiseFunctionContext
    [.reference (.lexical "square"), .integerVector [1, 2, 3]]).toOption
  let result ← observeIntVector inferred.shape inferred.type inferred.run
  result.toOption

example :
    CheckedVectorCall.infer [.lifted (.known 2), .lifted (.known 3)] = none := rfl

example :
    let sources : VectorCallSources [.required .int, .required .int]
        [.lifted (.known 2), .lifted .runtime] :=
      .lifted (.known 2) (fun _ => .ok #v[integer 1, integer 2])
        (.lifted .runtime (fun _ => .ok ⟨3, #v[integer 3, integer 4, integer 5]⟩) .nil)
    let body : ScalarBody [.required .int, .required .int] (.required .int) :=
      .add (.arg .first) (.arg (.next .first))
    (CheckedVectorCall.infer [.lifted (.known 2), .lifted .runtime]).map
      (fun call => call.run body sources (fun _ => [])) =
      some (.error .vectorLengthMismatch) := rfl

private def squareCertificate (input output : Ty) : QualificationCertificate :=
  let parameter := QualifiedType.data .scalar input
  let operand := QualifiedJudgment.value parameter
  let reference := QualificationCertificate.type parameter (.both .fact .fact)
  .type parameter (.judgment (.value (.data .scalar output))
    (.both (.judgment operand (.judgment operand (.both reference (.both reference .fact)))) .fact))

private def checkSquareQualification (input output : Ty) : Bool :=
  QualifiedSource.square.verify [] (.value (.pointwise input output)) (squareCertificate input output)

example : checkSquareQualification (.optional .int) (.optional .int) = true := by decide
example : checkSquareQualification (.optional .int) (.required .int) = false := by decide

example :
    let function : ContextTerm Ty.denote [optionalInt] (.function sumNeeds optionalInt optionalInt) [] :=
      .apply (.forward sumNeeds optionalInt optionalInt) (.reducer .group .unresolved sumInt)
    let argument : ContextTerm Ty.denote [optionalInt] optionalInt [] := .variable .first
    (Supplies.discharge acceptedContext sumNeeds).map (fun supplies =>
      function.runQualifiedApplication argument acceptedContext (qualifiedSumEnvironment acceptedContext)
        supplies groupScope.members) = .ok (.ok [some (integer 4), some (integer 4)]) := rfl

example :
    let cell := Ty.required .int
    let checked : CheckedCall [.vector 2 cell] [cell] (.vector 2) :=
      ⟨[.vector 2], .cons .vector .nil, .cons .vectorRight .nil⟩
    let call : QualifiedApplies (.pointwise cell cell) (.data (.vector 2) cell)
        (.data (.vector 2) cell) [] true := .pointwise checked
    let square := fun value => multiplyInt value value
    let input := #v[integer 1, integer intMax]
    let context : ConsumptionContext := { scope := vectorScope }
    let body : ScalarBody [cell] cell := .apply (.literal (t := .function cell cell) square) (.arg .first)
    let forwarded := QualifiedApplies.contextual
      (input := .data (.vector 2) cell) (output := .calculation cell) (latent := [])
    call.run acceptedContext square input .nil [0] = .ok [integer 1] ∧
      (List.take 1 <$> call.run acceptedContext square input .nil [0, 1]) =
        .error .arithmeticOverflow ∧
      forwarded.run context (fun _ values =>
        .ok (checked.asCalculation body (ArgumentValues.cons values ArgumentValues.nil)))
        input .nil (vectorScope.members.take 1) = .ok [integer 1] :=
  ⟨rfl, rfl, rfl⟩

example :
    let cell := Ty.required .int
    let call := QualifiedApplies.contextual (latent := []) (input := .data .scalar cell)
      (output := .calculation cell)
    let fail := fun (_ : Supplies acceptedContext []) (_ : RInt) =>
      (Except.error Failure.arithmeticOverflow : Outcome (ScopedCalculation groupScope RInt))
    call.run acceptedContext fail (integer 1) .nil [] = .ok [] ∧
    call.run acceptedContext fail (integer 1) .nil groupScope.members = .error .arithmeticOverflow :=
  ⟨rfl, rfl⟩

private def rowField (label : String) (type : Monotype) (tail : Option Nat) : RowExpression :=
  ⟨⟨fun name => if name = label then some type else none, [label], by
      intro name present
      by_cases same : name = label <;> simp [same] at *⟩, tail⟩

private def checkRows : IO Unit := do
  let int := Monotype.cell (.required .int)
  let bool := Monotype.cell (.required .bool)
  let tail : RowExpression := ⟨⟨fun _ => none, [], by simp⟩, some 0⟩
  let field := rowField "x" (.variable 0) none
  let system : List (IndexedRowEquation 1 0) :=
    [⟨[], ⟨tail, field⟩⟩,
     ⟨[.allows 0 [.vector]], ⟨tail, rowField "x" bool none⟩⟩,
     ⟨[.allows 0 [.scalar]], ⟨rowField "x" int (some 0), field⟩⟩]
  let problem : IndexedTypeProblem 1 0 := ⟨[], [⟨[], ⟨.variable 0, int⟩⟩]⟩
  match IndexedRowEquation.solve system problem {} with
  | [(values, raw)] =>
    let active := IndexedRowEquation.active system {} values
    let rows := RowEquation.extend active raw (fun _ _ => none)
    unless values.shape 0 = .column ∧ rows 0 "x" = some int ∧
        RowEquation.projectTypes active raw 0 = int do
      throw (IO.userError "incorrect row, index or shared type substitution")
  | _ => throw (IO.userError "shared tail must reject conflicting fields and duplicate labels")

def main : IO Unit := do
  checkRows
  let typeVar := Monotype.variable 0
  let expected := Monotype.cell (.required .int)
  match solveTypeEquationsTotal [⟨.arrow typeVar typeVar, .arrow expected expected⟩] with
  | .ok result =>
    unless result.assignment 0 = expected do
      throw (IO.userError "total unification returned the wrong substitution")
  | .error _ => throw (IO.userError "total unification failed to solve an arrow equation")
  match solveTypeEquationsTotal [⟨typeVar, .arrow typeVar typeVar⟩] with
  | .error (.infiniteType 0) => pure ()
  | _ => throw (IO.userError "total unification failed to reject a recursive type")
  match c08 with
  | some value => IO.println (Lean.Json.arr #[.str "select-column-range", .str "value", .str value]).compress
  | none => throw (IO.userError "select-column-range: could not project the resolved column range")
  let orderColumns := ["order", "customer_id", "amount"]
  if JoinKeys.checkOutputNames orderColumns orderColumns ["order"] .coalesced then
    throw (IO.userError "join-duplicated-non-key: self-join accepted duplicate non-key columns")
  else
    IO.println (Lean.Json.arr #[.str "join-duplicated-non-key", .str "diagnostic", .str "join-collision"]).compress
  let optional := ([none, some 1, none, some 3] : List (Option Nat))
  unless optional.mergeSort (optionalBefore (fun a b => a ≤ b) true) ==
      [some 3, some 1, none, none] do
    throw (IO.userError "descending arrangement failed to sort missing values last")
  match c15 with
  | some value => IO.println (Lean.Json.arr #[.str "left-join-missing-keys", .str "value", .str value]).compress
  | none => throw (IO.userError "left-join-missing-keys: left join did not produce a left source for every result")
  if ordersCustomers.checkRelationship .manyToOne && !ordersCustomers.checkCoverage .left &&
      (ordersCustomers.run .left .manyToOne .skip true).isNone then
    IO.println (Lean.Json.arr #[.str "left-join-coverage", .str "diagnostic", .str "join-keys"]).compress
  else
    throw (IO.userError "left-join-coverage: left join accepted an uncovered left input")
  unless liftedHigherOrder == some [1, 4, 9] do
    throw (IO.userError "pointwise forwarding failed to lift the vector argument")
  match mixedScopeResult with
  | some (.ok values) =>
    unless values.map (Option.map Subtype.val) == [some 13, some 13] do
      throw (IO.userError "group and materialized vector reductions used the wrong scopes")
  | _ => throw (IO.userError "group and materialized vector reductions failed")
  match vectorArithmeticSource.infer emptySourceContext with
  | .error (.misaligned (.vector 3) (.vector 2)) =>
    IO.println (Lean.Json.arr #[.str "vectors-different-lengths", .str "diagnostic", .str "type-mismatch"]).compress
  | _ => throw (IO.userError "vectors-different-lengths: expected rejection of unequal vector lengths")
  match c55 with
  | .ok value =>
    IO.println (Lean.Json.arr #[.str "presence-test-refines-branch", .str "type", .str "Int"]).compress
    IO.println (Lean.Json.arr #[.str "presence-test-refines-branch", .str "value", .str (toString value.val)]).compress
  | .error failure => throw (IO.userError s!"presence-test-refines-branch: {repr failure}")
  match c165 with
  | .ok value => IO.println (Lean.Json.arr #[.str "lifting-over-vectors", .str "value", .str value]).compress
  | .error failure => throw (IO.userError s!"lifting-over-vectors: {failure}")
  for (id, result) in [("count-empty-table", c14), ("distinct-keeps-one-missing-row", c17), ("sort-then-head", c18), ("month-arithmetic-clamps", c32),
      ("empty-and-reversed-ranges", c36), ("text-order-by-bytes", c38), ("kleene-logic", kleeneLogic), ("presence-predicates", c53),
      ("filter-optional-condition", c54), ("sums-empty-and-missing-vectors", c56), ("grouped-mutate-missing-key", c57), ("distinct-keeps-only-columns", c70),
      ("lexical-policy-against-verb-policy", c100), ("helper-through-higher-order-helper", c101), ("skipping-missing-group", c105), ("groups-fixed-at-verb-entry", c107), ("inactive-branch-overflow", c110), ("reduction-inside-conditional", reductionInsideConditional),
      ("reduction-inside-coalesce", reductionInsideCoalesce), ("contextual-higher-order-helper", contextualHigherOrderHelper), ("distinct-count-with-missing", c138), ("first-and-last-with-missing", c139), ("calendar-arithmetic", c152)] do
    match result with
    | .ok value => IO.println (Lean.Json.arr #[.str id, .str "value", .str value]).compress
    | .error failure => throw (IO.userError s!"{id}: {repr failure}")

run_cmd do
  let env ← Lean.getEnv
  let allowed := #[`propext, `Quot.sound, `Classical.choice]
  for (name, _) in env.constants do
    let check := match env.getModuleIdxFor? name with
      | none => true
      | some moduleId => (`Rupam : Lean.Name).isPrefixOf env.header.moduleNames[moduleId]!
    if check then
      for axiomName in ← Lean.collectAxioms name do
        unless allowed.contains axiomName do
          throwError "{name} depends on unapproved axiom {axiomName}"
