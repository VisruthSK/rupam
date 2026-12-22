suppressPackageStartupMessages(library(dplyr))
invisible(requireNamespace("arrow", quietly = TRUE))

rp_unexpected_key <- function() {
  rp_fail("pivot-shape", "A pivot key is not one of the levels")
}

rp_duplicate_cell <- function() {
  rp_fail("duplicate-pivot-cell", "Two rows produce the same pivot cell")
}

rp_unmatched <- function(key, kind) {
  rp_fail(
    "join-keys",
    paste0(
      kind,
      "_join with unmatched = error found rows with no match on ",
      key
    )
  )
}

rp_repeated_matches <- function(key, relationship) {
  rp_fail(
    "join-relationship",
    paste0(
      "Rows match more than once on ",
      key,
      ", which relationship = ",
      relationship,
      " does not allow"
    )
  )
}

rp_key_missing <- function(columns) {
  rp_fail(
    "not-a-key",
    paste0(
      paste(columns, collapse = ", "),
      " is not a key: some rows are missing it"
    )
  )
}

rp_missing_key <- function(columns) {
  rp_fail(
    "missing-under-error",
    paste0(
      "Some rows are missing ",
      paste(columns, collapse = ", "),
      " and missing = error"
    )
  )
}

rp_cutoff_tied <- function(columns) {
  rp_fail(
    "unordered-slice",
    paste0(
      "Rows tie on ",
      paste(columns, collapse = ", "),
      " where the slice ends, so which to keep is not decided. ",
      "Break the tie with order_by =, or keep them all with ties = keep"
    )
  )
}

rp_order_tied <- function(columns) {
  rp_fail(
    "unordered-slice",
    paste0(
      "Some rows tie on ",
      paste(columns, collapse = ", "),
      ", so their order is not decided. ",
      "Add columns to the sort until no two rows tie"
    )
  )
}

rp_key_repeated <- function(columns) {
  rp_fail(
    "not-a-key",
    paste0(
      paste(columns, collapse = ", "),
      " is not a key: some rows repeat it"
    )
  )
}

rp_missing <- function() {
  rp_fail("missing-under-error", "A condition is missing and missing = error")
}

rp_present <- function(x) {
  if (anyNA(x)) {
    rp_missing()
  }
  x
}
