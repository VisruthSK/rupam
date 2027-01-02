# Fast property testing of definitions

**Status:** Accepted for `0.0.0-alpha.3`, beside the
[self-defining language](self-defining-language.md). Steps 1 and 2 of the
[order of work](#order-of-work) are built. The author
settled the [decisions](#decisions) on 2026-12-25.

## Objective

A library function is defined in Rupam and carries the name of its native
operation on each host. Every such name claims that the host gives the
definition's answer. Test each claim on every small input, automatically, fast
enough to run on every pull request.

## Where it stands

Measured on the nightly run of 24 December 2026 (scale 25):

- The target half took 200 seconds for about 1,900 programs, each with its own
  small table of at most eight rows.
- The generator for tables (`test/property/generated.mli`) has no `var`, `sd`,
  `mad`, `first` or `last`. The vector generator reaches them through a
  handwritten list of source strings, so a new function is tested only when
  someone adds it there.

## The idea

**Make each group a test case.** One table holds every small column, numbered
by `case`, and one program summarizes them all:

```rupam
t := read_csv(p"cases.csv", schema = {case: Int, x: Float?}) |>
  summarize(m := mean(x, missing = skip), s := sd(x, missing = skip), by = case)
```

The host runs one vectorized query instead of thousands of programs.

### Trial

All 19,607 columns of one to five values from `None`, -1, 0, 1, 2.5, 0.1 and
1e300, compared for 19 pairs of a definition and a native form, written directly
in Python Polars:

| Method | Comparisons per second |
|---|---|
| One query for all columns | about 660,000 |
| One query per column, same process | about 320 |

Five pairs were correct and agreed everywhere. The other 14 were planted errors,
such as `sd` dividing by n, a sum of no values giving 0, and a median taking the
lower middle. A column of at most three values exposed every one. The planted
errors were chosen by hand, so they show that the method works, not how many
real errors it would find.

Through Rupam itself, on all 258 columns of one to three values from the same
list without 1e300, nine reductions agreed on missingness in every engine. The
numbers differed only by rounding, and that led to a real error:
`standardize` of 0.1, 0.1, 0.1 is -0.816 on the reference and both Polars
targets, and `None` on `r-dplyr`. The specification says `None`. The rounded
`sd` is about 1e-17, so `nonzero(sd(x))` keeps it.

Not yet known: how fast the reference evaluator and the R targets are on the full
table. A run of 9,330 columns through every engine passed 80 seconds on a laptop
that was also building other branches. Profile this first.

## Design

1. **Enumerate, smallest first.** For each type, a short list of awkward values
   (`None`, zero, a negative, a repeat, a value with no exact binary form, text
   that differs by case or accent) and every column of those values up to a fixed
   length. The empty column needs the whole-table and vector forms, since a
   group is never empty. The first failure is already the smallest, so nothing
   needs shrinking.
2. **Take the functions from the library.** The suite reads the same table of
   native names the backends read. A new definition is tested on every host, type
   and missing policy without writing a test.
3. **Use every form.** Grouped, whole table, window in `mutate`, and vector. A
   function of two columns takes every pair of short columns.
4. **Compare twice.** The reference runs the definition and the host runs the
   native form, which are independent. Within one host, the definition lowered
   structurally is compared with the native form, which is the fast check.
5. **Separate the errors.** One overflowing column stops the whole query. Run the
   reference first, put the columns that succeed in one table, and run one small
   program for each kind of error.
6. **Compare numbers by an error bound.** Missingness, integers, text and order
   compare exactly. A sum of n floats may differ by about `n * u * sum(abs(x))`,
   where u is the unit roundoff, and each mapping states its own multiple. A
   relative tolerance fails near zero: `sd` of 0.1, 0.1, 0.1 was 1.7e-17 on one
   engine and 0 on another.
7. **Test the comparisons with zero.** A definition that branches on a rounded
   result can turn a rounding difference into a different answer. Constant
   columns are always included. `mean`, `median`, `var` and `sd` of one compare
   exactly; `sum`, `prod` and `cumsum` keep their bound.
8. **Vary the number of Polars threads.** Polars rounds differently with
   `POLARS_MAX_THREADS` at 1, 4 and 20, and the constant-column fixtures passed at
   20 and failed at 4. Run the Polars targets at one thread and at several.
9. **Keep random data for what enumeration cannot reach:** long columns, mixed
   magnitudes, many groups, and whole pipelines, as now.
10. **Plant errors.** A few wrong mappings stay in the suite, and it fails if it
   does not catch each one.

A definition with no native form has nothing to compare with. It gets fixtures
whose values were worked out independently, and laws checked on the same table:

| Law | Holds for |
|---|---|
| Reordering the column changes nothing | `mean`, `sd`, `mad` |
| Adding `None` changes nothing under `skip` | every reduction that ignores missing values |
| Splitting the column and combining the parts gives the whole | every fold |
| Adding a constant moves the result by it, or not at all | `mean`; `sd`, `standardize` |

Laws with float arithmetic hold up to the error bound.

## What others found

- [ETNA](https://arxiv.org/pdf/2603.27002) plants errors and times how long each
  strategy takes to find them. LeanCheck, which enumerates small inputs first,
  solved 82% of its tasks, and SmallCheck, which reaches large inputs early,
  35%. Larger inputs were sometimes worse.
- [Fail Faster](https://arxiv.org/html/2503.19797v1) makes OCaml generators
  several times faster. It helps when generating is the slow part. In the trial,
  building the table took 0.10 seconds and the query 0.56, so batching comes
  first.
- [Velox](https://facebookincubator.github.io/velox/develop/testing/fuzzer.html)
  checks each aggregate against another engine and against equivalent plans,
  such as partial then final aggregation. Splitting and combining is the same
  idea.
- [Hallman and Ipsen](https://arxiv.org/pdf/2107.01604) bound the error of a
  sum by the height of its summation tree, the unit roundoff and the sum of
  absolute values.

## Decisions

1. **Lowering a definition structurally.** A switch in the test library, never in
   `rupam`, generates code that ignores the native name. It also tests structural
   lowering, which user helpers depend on.
2. **What runs when.** Every column of up to four values on each pull request, and
   five each night with the random data, if profiling shows that it fits beside
   the present suite.
3. **The numerical limit.** The error bound above, with a stated multiple for each
   mapping. The present tolerances (`rtol = 1e-8`, `atol = 1e-12`) hide an error in
   small numbers and reject a correct result when large values cancel.
   [Conformance](../spec/conformance.md) changes for these tests when they are
   built.

## Order of work

1. Profile the grouped program on each engine, and fix what makes the reference
   slow if it is slow.
2. The enumerated table, the comparison and the planted errors, for `mean` and
   `sd`.
3. Every reduction, then windows and row functions, read from the library.
4. The laws and the structural check.

## Done

- Every native name in the library is covered on every host, and adding a
  definition adds its tests.
- Every planted error is caught.
- The suite reports columns, comparisons and seconds for each engine.
- `standardize` of a constant column is `None` everywhere.
