Pattern types are checked before any backend sees them.

  $ printf 'str_detect("abc", 42)\n' > invalid.rp
  $ rupam check invalid.rp
  invalid.rp:1:19  type-mismatch
    str_detect needs a Regex or a constant String
  [123]

The differential runner also executes the compile-only target.

  $ rupam-dev eval '(str_detect("x", r""), str_detect("", r"(?:)"))'
  reference
  (TRUE, TRUE)
