suppressPackageStartupMessages(library(dplyr))
invisible(requireNamespace("arrow", quietly = TRUE))

rp_unexpected_key <- function() {
  rp_fail("pivot-shape", "A pivot key is not one of the levels")
}

rp_duplicate_cell <- function() {
  rp_fail("duplicate-pivot-cell", "Two rows produce the same pivot cell")
}

rp_pivot_keys <- function(data, ids, key, labels) {
  if (!all(data[[key]] %in% labels)) {
    rp_unexpected_key()
  }
  if (anyDuplicated(data[c(ids, key)])) {
    rp_duplicate_cell()
  }
  data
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

rp_relationship <- function(left, right, key, relationship) {
  repeats <- function(keys, other) {
    anyDuplicated(keys[!is.na(keys) & keys %in% other]) > 0
  }
  once_per_left <- relationship %in% c("one_to_one", "many_to_one")
  once_per_right <- relationship %in% c("one_to_one", "one_to_many")
  if (
    (once_per_left && repeats(right[[key]], left[[key]])) ||
      (once_per_right && repeats(left[[key]], right[[key]]))
  ) {
    rp_repeated_matches(key, relationship)
  }
  left
}

rp_covered <- function(left, right, key, kind) {
  sides <- switch(
    kind,
    left = list(list(left, right)),
    right = list(list(right, left)),
    list(list(left, right), list(right, left))
  )
  for (side in sides) {
    if (
      nrow(dplyr::anti_join(
        side[[1]],
        side[[2]],
        by = key,
        na_matches = "never"
      )) >
        0
    ) {
      rp_unmatched(key, kind)
    }
  }
  left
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

rp_key_repeated <- function(columns) {
  rp_fail(
    "not-a-key",
    paste0(
      paste(columns, collapse = ", "),
      " is not a key: some rows repeat it"
    )
  )
}

rp_assert_key <- function(data, columns) {
  if (anyNA(data[columns])) {
    rp_key_missing(columns)
  }
  if (anyDuplicated(data[columns])) {
    rp_key_repeated(columns)
  }
  data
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

rp_arrow <- function(data, ints) {
  table <- arrow::arrow_table(data)
  for (name in ints) {
    table[[name]] <- table[[name]]$cast(arrow::int64())
  }
  table
}

rp_result <- function(data, path, ints) {
  arrow::write_ipc_file(
    rp_arrow(data, ints),
    path,
    chunk_size = 65536L,
    compression = "uncompressed"
  )
  nrow(data)
}
