# Keep sibling inputs portable

Review of PR #52 at stack tip `376490d`. Reproduce on that stack. Apply the
resolution rule agreed in [checked input paths](checked-input-paths.md).

## Problem

`docs/spec/tables.md` requires root-relative input paths in locks.
`Location.relative` strips a complete root prefix or returns the supplied
path with forward slashes. For a sibling input, `Source.read` has already
joined the spelling to an absolute directory. The fallback can therefore
retain the original machine's directory in both the lock and exported code.

## Reproduction

Create `A/project/rupam.toml` and `A/shared/data.csv`. Read
`p"../shared/data.csv"` from the project. Lock and export, then copy the
whole tree to B. Change the row in A only. Verify B using its copied lock
and run its copied scripts from inside B's project. Inspect the input and
schema paths as well as the actual returned row. Repeat with A unavailable.

## Scope and decision

For ordinary same-volume paths, compute the path from the common ancestor,
including one `..` per unmatched root component. Check all callers in
`lib/source.ml` and `lib/native/lock.ml`, including contracted tables.
Keep the distinction between explicitly absolute source literals and
relative literals visible when checking export behavior.

Different drives or UNC shares have no relative spelling. Ask the author
whether to reject these inputs at lock creation or document an absolute
exception. I recommend a diagnostic at lock creation to preserve portability.
Agree on handling existing absolute lock entries before changing validation.

## Acceptance

- Both lock fields use `../shared/data.csv`. B verifies without rewriting
  the lock. Both R and Python exports read B even while A still exists.
- Editing B's input invalidates B's lock. Cover nested siblings, a shared
  string prefix that ends mid-component, and ordinary in-project inputs.
- Test Windows drive and UNC roots against the approved rule. Run development
  checks, lock integration tests and generated-script tests.
