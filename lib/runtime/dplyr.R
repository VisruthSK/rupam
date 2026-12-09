suppressPackageStartupMessages(library(dplyr))
invisible(requireNamespace("arrow", quietly = TRUE))

rp_unexpected_key <- function() stop("Unexpected pivot key", call. = FALSE)

rp_duplicate_cell <- function() stop("Duplicate pivot cell", call. = FALSE)

rp_pivot_keys <- function(data, ids, key, labels) {
  if (!all(data[[key]] %in% labels)) rp_unexpected_key()
  if (anyDuplicated(data[c(ids, key)])) rp_duplicate_cell()
  data
}

rp_unmatched <- function(key, kind) {
  rp_fail("join-keys", paste0(kind, "_join with unmatched = error found rows with no match on ", key))
}

rp_covered <- function(left, right, key, kind) {
  sides <- switch(kind, left = list(list(left, right)), right = list(list(right, left)),
                  list(list(left, right), list(right, left)))
  for (side in sides)
    if (nrow(dplyr::anti_join(side[[1]], side[[2]], by = key, na_matches = "never")) > 0)
      rp_unmatched(key, kind)
  left
}

rp_key_missing <- function(columns) {
  rp_fail("not-a-key", paste0(paste(columns, collapse = ", "), " is not a key: some rows are missing it"))
}

rp_key_repeated <- function(columns) {
  rp_fail("not-a-key", paste0(paste(columns, collapse = ", "), " is not a key: some rows repeat it"))
}

rp_assert_key <- function(data, columns) {
  if (anyNA(data[columns])) rp_key_missing(columns)
  if (anyDuplicated(data[columns])) rp_key_repeated(columns)
  data
}

rp_missing <- function() stop("filter condition is missing and missing = error", call. = FALSE)

rp_present <- function(x) {
  if (anyNA(x)) rp_missing()
  x
}

rp_arrow <- function(data, ints) {
  table <- arrow::arrow_table(data)
  for (name in ints) table[[name]] <- table[[name]]$cast(arrow::int64())
  table
}

rp_result <- function(data, path, ints) {
  arrow::write_ipc_file(rp_arrow(data, ints), path, chunk_size = 65536L, compression = "uncompressed")
  nrow(data)
}
