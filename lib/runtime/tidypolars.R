suppressPackageStartupMessages(library(tidypolars))

rp_checks <- function(data, checks, sources) {
  inherited <- unlist(lapply(sources, function(source) attr(source, "rp_checks")), recursive = FALSE)
  attr(data, "rp_checks") <- c(inherited, checks)
  data
}

rp_polars <- function(data, ints) {
  polars::as_polars_lf(data)$with_columns(polars::pl$col(as.character(ints))$cast(polars::pl$Int64))
}

rp_raise <- function(checks, flags) {
  for (i in seq_along(checks))
    if (isTRUE(any(as.data.frame(flags[[i]])$c, na.rm = TRUE))) checks[[i]][[2]]()
}

rp_frames <- function(checks) lapply(checks, function(check) polars::as_polars_lf(check[[1]]))

rp_collect <- function(data, ints) {
  checks <- attr(data, "rp_checks")
  frames <- polars::pl$collect_all(c(list(rp_polars(data, ints)), rp_frames(checks)))
  rp_raise(checks, frames[-1])
  frames[[1]]
}

rp_result <- function(data, path, ints) {
  data <- rp_collect(data, ints)
  data$write_ipc(path, compression = "uncompressed", compat_level = "oldest")
  data$height
}

rp_write <- function(data, path, ints) {
  checks <- attr(data, "rp_checks")
  if (length(checks) > 0) rp_raise(checks, polars::pl$collect_all(rp_frames(checks)))
  rp_polars(data, ints)$sink_parquet(path)
  invisible(data)
}
