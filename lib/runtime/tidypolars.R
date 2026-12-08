suppressPackageStartupMessages(library(tidypolars))

rp_read <- function(path, format, columns) {
  types <- list(Int64 = polars::pl$Float64, Float64 = polars::pl$Float64, Bool = polars::pl$Boolean, String = polars::pl$String, Date = polars::pl$Date)
  data <- if (format == "parquet") {
    polars::pl$scan_parquet(path)$select(names(columns))$cast(!!!lapply(columns, function(kind) types[[kind]]))
  } else {
    polars::pl$scan_csv(path, schema = lapply(columns, function(kind) types[[kind]]), has_header = FALSE, skip_rows = 1,
                        separator = if (format == "tsv") "\t" else ",", null_values = "")
  }
  data$with_columns(polars::cs$float()$fill_nan(NA))
}

rp_polars <- function(data, ints) {
  polars::as_polars_lf(data)$with_columns(polars::pl$col(!!!ints)$cast(polars::pl$Int64))
}

rp_result <- function(data, path, ints) {
  data <- rp_polars(data, ints)$collect()
  data$write_ipc(path, compression = "uncompressed", compat_level = "oldest")
  data$height
}

rp_write <- function(data, path, ints) {
  rp_polars(data, ints)$sink_parquet(path)
  invisible(data)
}
