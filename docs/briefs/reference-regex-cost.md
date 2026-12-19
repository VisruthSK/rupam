# Bound reference regex matching

Review of PR #50 at stack tip `376490d`. Scope this to boolean detection in
`reference/reference.ml` and `Regex.search` in `lib/regex.ml`.

## Problem

The matcher tries each alternative with the remaining match as a continuation.
For `^(a|aa)*b$` on a string of only `a` characters, each decomposition into
ones and twos reaches the same failing suffix. The parser's 1,000-atom
expansion check bounds pattern size but leaves those repeated visits unchecked.

## Establish the baseline

Measure a native build on lengths 8, 12, 16, 20 and 24 with a per-case
timeout. Record time and allocation separately. Compare a final `b` and a
missing one. Include an unanchored search and a long successful repetition
to distinguish repeated search starts from stack growth.

## Author decision

Compare memoizing equivalent matcher states with simulating a set of active
automaton states. I recommend the latter for boolean search, where capture
histories are unnecessary. Agree on the approach before changing the matcher.
Position and subexpression alone do not identify the remaining continuation
or the outstanding repetition count.

## Acceptance

- Document the work and memory bounds in terms of input scalars and pattern
  states, including counted repetitions and unanchored starts.
- Show bounded growth on the failing family using deterministic work counts
  or an equivalent invariant. Report native measurements separately.
- Differentially test small generated patterns and inputs against the old
  matcher within a bounded test domain. Include empty alternatives, nullable
  loops, anchors, lazy repeats, Unicode and a final newline.
- Run development checks and regex conformance across the reference and
  targets. Preserve accepted syntax, diagnostics and boolean results.
