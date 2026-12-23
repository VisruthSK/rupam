# Control interpolation allocation

Review of closed pull request
[55](https://github.com/VisruthSK/rupam/pull/55) at `376490d`, which
implements the [format grammar](numeric-format-grammar.md). This is a resource
risk identified by inspection. Establish the intended limits before changing
accepted programs.

## Problem

`Value_format.count` accepts widths and precisions through 2,147,483,647.
Formatting a single digit with `2147483647d` requests over two billion
output characters. A four-byte fill can multiply the byte count by four.
For `.2147483647f`, the R helper caps the precision passed to `sprintf`
but constructs the remaining zeros with `strrep`. The OCaml reference
and Python target also have allocation paths proportional to requested output.

## Author decision

Choose between explicit portable limits on format fields and a runtime
budget based on rendered size. I recommend checker limits for literal width
and precision as the first step. They give a consistent source diagnostic
across targets. They also reject some compact results, especially with
`g`, and cannot bound the aggregate size of a column. Decide the values,
the treatment of `g` and whether aggregate budgets belong in scope.

## Verification

- Use parser and checker tests only for the billion-character examples.
  Never materialize them. Measure allocations at safe sizes for one value
  and a column, separating reference execution from each target.
- Once agreed, specify the rule in `docs/spec/syntax.md`. Test below, at
  and above each boundary, including leading zeros and overflowing literals.
  Verify the structured diagnostic and source span before host execution.
- Cover string and numeric padding, multibyte fill, grouped zero padding,
  and precision for `f`, `e`, `g` and `%`. Compare permitted results across
  the reference, Python and R, including missing values.
- Run development checks and interpolation conformance. Record any remaining
  aggregate allocation risk separately from the per-value guarantee.
