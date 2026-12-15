suppressPackageStartupMessages(library(tidypolars))

rp_polars_format_value <- function(
  x,
  kind,
  precision,
  fill,
  alignment,
  positive_sign,
  width,
  grouping
) {
  # tidypolars translates each argument, including the compiler's literals.
  literal <- function(expr) attr(expr, "original_value")
  fields <- lapply(
    list(kind, precision, fill, alignment, positive_sign, width, grouping),
    literal
  )
  x$map_batches(
    function(batch) {
      polars::as_polars_series(do.call(
        rp_format_value,
        c(list(as.vector(batch)), fields)
      ))
    },
    return_dtype = polars::pl$String,
    is_elementwise = TRUE
  )
}

rp_checks <- function(data, checks, sources, callbacks) {
  inherited <- unlist(
    lapply(sources, function(source) attr(source, "rp_checks")),
    recursive = FALSE
  )
  attr(data, "rp_checks") <- c(inherited, checks)
  attr(data, "rp_callbacks") <- callbacks ||
    any(vapply(sources, rp_callbacks, logical(1)))
  data
}

rp_callbacks <- function(data) {
  isTRUE(attr(data, "rp_callbacks"))
}

rp_polars <- function(data, ints) {
  polars::as_polars_lf(data)$with_columns(polars::pl$col(as.character(
    ints
  ))$cast(polars::pl$Int64))
}

rp_raise <- function(checks, flags) {
  for (i in seq_along(checks)) {
    if (isTRUE(any(rev(as.data.frame(flags[[i]]))[[1]], na.rm = TRUE))) {
      checks[[i]][[2]]()
    }
  }
}

rp_frames <- function(checks) {
  lapply(checks, function(check) polars::as_polars_lf(check[[1]]))
}

rp_raise_in_order <- function(checks) {
  for (check in checks) {
    rp_raise(
      list(check),
      list(polars::as_polars_lf(check[[1]])$collect(engine = "in-memory"))
    )
  }
}

rp_check_all <- function(checks) {
  flags <- tryCatch(
    polars::pl$collect_all(rp_frames(checks)),
    error = function(failure) {
      rp_raise_in_order(checks)
      stop(failure)
    }
  )
  rp_raise(checks, flags)
}

rp_collect <- function(data, ints) {
  checks <- attr(data, "rp_checks")
  callbacks <- rp_callbacks(data)
  plans <- c(list(rp_polars(data, ints)), rp_frames(checks))
  frames <- tryCatch(
    if (callbacks) {
      lapply(plans, function(frame) frame$collect(engine = "in-memory"))
    } else {
      polars::pl$collect_all(plans)
    },
    error = function(failure) {
      if (callbacks) {
        rp_raise_in_order(checks)
      } else {
        rp_check_all(checks)
      }
      stop(failure)
    }
  )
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
  if (length(checks) > 0) {
    if (rp_callbacks(data)) rp_raise_in_order(checks) else rp_check_all(checks)
  }
  rp_sink(data, ints, path)
  invisible(data)
}

rp_sink <- function(data, ints, path) {
  frame <- rp_polars(data, ints)
  if (rp_callbacks(data)) {
    frame$collect(engine = "in-memory")$write_parquet(path)
  } else {
    frame$sink_parquet(path)
  }
}
