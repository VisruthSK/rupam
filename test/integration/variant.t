Variants and the largest Int survive both dialects.

  $ cat > variant.rp <<'RP'
  > type Maybe<a> = | Empty | Just(value: a)
  > get(x) := match x { Empty => 0, Just(n) => n }
  > largest := get(Just(9007199254740991))
  > "{largest}"
  > RP
  $ rupam compile --target r-dplyr variant.rp > variant.R && Rscript variant.R
  [1] "9007199254740991"
  $ rupam compile --target python-polars variant.rp > variant.py && python variant.py
  9007199254740991

Variant fields retain their types through polymorphic helpers and nesting.

  $ rupam-dev eval 'type Box<a> = | Boxed(value: a)
  > box(x) := Boxed(x)
  > (box(r"^a"), box("^a"), box(d"2026-03-14"), box(box(t"09:30")), box(("Title", 1)))'
  reference
  (Boxed(r"^a"), Boxed("^a"), Boxed(d"2026-03-14"), Boxed(Boxed(t"09:30:00")), Boxed(("Title", 1)))
