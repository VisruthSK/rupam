# Read the file that was checked

Review of PR #52 at stack tip `376490d`. Reproduce on the stack before
changing code. Coordinate with [sibling inputs](relative-input-paths.md).

## Problem

`Source.read` passes the joined path to the filesystem for discovery,
schema inspection and hashing. `Location.relative` removes directory
components before `..` when building the file location for code generation.
`Host.file` also normalizes paths. On POSIX, traversing a symbolic link
before ascending can select a different parent from the lexical one.

## Reproduction

Create a project with `data` pointing to `other/child` as a directory
symlink. Put a CSV with column `id` and row 1 at `sales.csv`, and another
with row 2 at `other/sales.csv`. Read `p"data/../sales.csv"`. The OS
lookup reaches row 2 and lexical reduction reaches row 1. Compare the
digest recorded by `lib/native/lock.ml` with the file supplying the row.
Repeat with different schemas to expose the check/run mismatch directly.

## Author decision

Choose whether readers normalize before any filesystem access or preserve
OS traversal throughout. I recommend lexical resolution throughout for
consistency with `absolute` in `docs/spec/tables.md`. This would change
which file discovery sees in the example. Confirm that rule first, including
the case where an eliminated directory does not exist.

## Acceptance

- Specify the approved rule. Keep the original spelling for diagnostics.
- Check that discovery, schema, digest, managed execution and both generated
  languages agree on the selected file. Exercise a POSIX symlink in CI.
- Changing only the selected file must invalidate managed lock verification.
  Changing only the other file must leave it valid. Keep standalone exports
  free of lock checks.
- Test an ordinary directory, a missing component and an absolute input.
  Run the development checks and native and target integration suites.
