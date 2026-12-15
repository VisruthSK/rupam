# Portable numeric interpolation formats

Stack this work on `typed-ir` (PR #54). The `::` separator is already a
syntax rule. This brief proposes the grammar and behavior for the text that
follows it.

## Problem

The typed IR carries numeric formats as strings. Python passes them to
`format`, while R parses them in the compiler and can parse them again in the
runtime. The checker also looks for numeric type letters anywhere in a string
format, so it can mistake a fill character for a type. The reference evaluator
cannot evaluate numeric formats. A program can check successfully and then
format differently or fail according to the target.

## Proposed language rule

Use the documented Python-style numeric subset as the portable grammar:

```text
spec      = [[fill] align] [sign] ["0"] [width] [","] ["." precision] [kind]
align     = "<" | ">" | "^" | "="
sign      = "+" | "-" | " "
kind      = "d" | "f" | "e" | "g" | "%"
width     = digit+
precision = digit+
```

A fill is one Unicode scalar admitted by interpolation syntax. Check syntax
and per-type validity in Rupam. For example, `d` requires `Int` and takes no
precision. `f`, `e`, `g` and `%` take either numeric type. Width is a minimum
field width. `=` pads after the sign. A zero flag with no explicit alignment
requests sign-aware zero padding. Use the documented Python meanings for
precision, sign, grouping and alignment.

An omitted kind retains the value's ordinary interpolation display when no
precision is given. An explicit precision with no kind on `Float` is
shorthand for `g`. An `Int` requires an explicit fractional kind to use
precision. Date pictures still go to the date parser. Text takes fill,
alignment and width, with its own checked variant.

For example, `{42::+06d}` is `+00042`, `{1.25::.2f}` is `1.25`, and
`{1.25::,d}` fails during checking. Reject format extensions outside the
grammar even if a host would accept them.

## Implementation

- Parse once in the checker. Store a checked format in typed Core, with
  variants for alignment, sign and kind and checked width and precision.
  Report malformed syntax and type incompatibility at the format span.
- Make the reference evaluator implement the specified behavior. Generate
  Python format strings from the parsed value. Lower R from the same fields
  and pass fields directly to a runtime helper where native calls cannot
  express the behavior. Remove the R compiler and runtime format parsers.
- Exercise scalars and columns on every target. Compare sign handling, padding,
  grouping, rounding, negative zero, exponent boundaries, Unicode fill and
  missing values with the reference. Add checker cases for malformed specs and
  unsupported combinations. Record any unresolved conformance obligations.

## Author decision

Allow `{x::.3}` as shorthand for `{x::.3g}` when `x` is a Float, or require
an explicit kind whenever precision is present. The proposal above keeps the
shorter Float form and requires an explicit kind to format an Int with
precision.
