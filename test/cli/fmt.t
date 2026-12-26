  $ cat > tidy.rp <<'RP'
  > # Inputs
  > rate:   Float := 0.5
  > 
  > 
  > # Helpers
  > scale(x) := x *   rate
  > rounded := round(_, 2)
  > band(v) := match v { ..<0 => "low", # negative
  >   0.. => "high" }
  > total := [1.0, 2.0]
  >     # add up
  >     |> sum() # one value
  >     |> scale()
  > noted := [1.0,2.0] |> sum() # after the item
  > picked := round(
  >   total, # the value
  >   2
  >   # before the bracket
  > )
  > kept := 1 +
  >   # inside a binary expression
  >     2
  > summary := {first = 1.0, second = 2.0, third = 3.0, fourth = 4.0, fifth = 5.0, sixth = 6.0}
  > RP
  $ rupam fmt tidy.rp > tidy.fmt.rp
  $ cat tidy.fmt.rp
  # Inputs
  rate: Float := 0.5
  
  # Helpers
  scale(x) := x * rate
  rounded := round(_, 2)
  
  band(v) := match v {
    ..<0 => "low", # negative
    0.. => "high",
  }
  
  total := [1.0, 2.0] |>
    # add up
    sum() |> # one value
    scale()
  
  noted := [1.0, 2.0] |> sum() # after the item
  
  picked := round(
    total, # the value
    2
    # before the bracket
  )
  
  kept := 1 +
    # inside a binary expression
      2
  
  summary := {
    first = 1.0,
    second = 2.0,
    third = 3.0,
    fourth = 4.0,
    fifth = 5.0,
    sixth = 6.0
  }
  $ rupam fmt tidy.fmt.rp | diff tidy.fmt.rp -
  $ printf 'let x = 1\n' > old.rp
  $ rupam fmt old.rp
  old.rp:1:1  syntax-error
    Rupam has no `let`. Bind with name := value
  [123]
  $ printf 'f := fn(x) => x\n' > arrow.rp
  $ rupam fmt arrow.rp
  arrow.rp:1:12  syntax-error
    Unexpected =>
  [123]

Every reserved word stays quoted where it names a field.

  $ printf 'x := {`end` = 1, `set` = 2, `import` = 3}\ny := x.`end`\n' > reserved.rp
  $ rupam fmt reserved.rp
  x := {`end` = 1, `set` = 2, `import` = 3}
  y := x.`end`

Quoted names stay quoted in types, patterns, variants and parameters.

  $ cat > quoted.rp <<'RP'
  > type Cost = {`total cost`: Float, `end`: Int}
  > type Shape = | `Big box`(`side length`: Float) | Point
  > area(`side length`: Float) := `side length` * `side length`
  > pick(x) := match x { {`end`} => `end` }
  > RP
  $ rupam fmt quoted.rp > formatted.rp
  $ cat formatted.rp
  type Cost = {`total cost`: Float, `end`: Int}
  type Shape = | `Big box`(`side length`: Float) | Point
  
  area(`side length`: Float) := `side length` * `side length`
  
  pick(x) := match x {
    {`end`} => `end`,
  }
  $ rupam fmt formatted.rp | diff formatted.rp -

Contract paths use Rupam string escapes and round-trip through the formatter.

  $ cat > contract.rp <<'RP'
  > import contract "caf\u{e9}\{set\}.toml" as schema
  > RP
  $ rupam fmt contract.rp > contract.fmt.rp
  $ cat contract.fmt.rp
  import contract "café\{set\}.toml" as schema
  $ rupam fmt contract.fmt.rp | diff contract.fmt.rp -

Newtype declarations keep their refinement and deriving clause. `new` and
`deriving` stay ordinary names elsewhere.

  $ cat > newtypes.rp <<'RP'
  > type PatientId=new Int deriving(comparable)
  > type Price = new   Float>0
  > new := 1
  > deriving := new + 1
  > PatientId(n) := PatientId(deriving)
  > RP
  $ rupam fmt newtypes.rp > newtypes.fmt.rp
  $ cat newtypes.fmt.rp
  type PatientId = new Int deriving (comparable)
  type Price = new Float > 0
  
  new := 1
  deriving := new + 1
  PatientId(n) := PatientId(deriving)
  $ rupam fmt newtypes.fmt.rp | diff newtypes.fmt.rp -
