suppressPackageStartupMessages(library(dplyr))
invisible(requireNamespace("arrow", quietly = TRUE))

rp_unexpected_key <- function() stop("Unexpected pivot key", call. = FALSE)

rp_duplicate_cell <- function() stop("Duplicate pivot cell", call. = FALSE)

rp_wider <- function(data, ids, key, value, labels) {
  if (!all(data[[key]] %in% labels)) rp_unexpected_key()
  if (anyDuplicated(data[c(ids, key)])) rp_duplicate_cell()
  data[[key]] <- factor(data[[key]], levels = labels)
  tidyr::pivot_wider(data, id_cols = all_of(ids), names_from = all_of(key),
                     values_from = all_of(value), names_expand = TRUE)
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

rp_read <- function(path, format, columns) {
  types <- list(Int64 = arrow::int64(), Float64 = arrow::float64(), Bool = arrow::boolean(), String = arrow::utf8(), Date = arrow::date32())
  data <- if (format == "parquet") {
    arrow::read_parquet(path, col_select = dplyr::all_of(names(columns)), as_data_frame = FALSE)
  } else {
    fields <- Map(function(name, kind) arrow::field(name, types[[kind]]), names(columns), columns)
    arrow::read_delim_arrow(path, schema = arrow::schema(unname(fields)), skip = 1, na = "",
                            parse_options = arrow::CsvParseOptions$create(delimiter = if (format == "tsv") "\t" else ",", ignore_empty_lines = FALSE),
                            as_data_frame = FALSE)
  }
  for (name in names(columns)[columns == "String"]) data[[name]] <- data[[name]]$cast(arrow::utf8())
  data <- dplyr::collect(dplyr::mutate(data, dplyr::across(dplyr::all_of(names(columns)[columns == "Int64"]), as.double)))
  data[] <- lapply(data, function(x) {
    if (is.double(x)) x[is.nan(x)] <- NA
    x
  })
  data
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

rp_write <- function(data, path, ints) {
  arrow::write_parquet(rp_arrow(data, ints), path)
  invisible(data)
}
