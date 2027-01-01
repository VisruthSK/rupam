suppressPackageStartupMessages(library(tidypolars))

rp_product <- function(x) {
  x$product()
}

rp_row_sum <- function(...) {
  polars::pl$sum_horizontal(...)
}

rp_row_mean <- function(...) {
  least <- polars::pl$min_horizontal(...)
  greatest <- polars::pl$max_horizontal(...)
  polars::pl$mean_horizontal(...)$clip(least, greatest)
}

rp_row_min <- function(...) {
  polars::pl$min_horizontal(...)
}

rp_row_max <- function(...) {
  polars::pl$max_horizontal(...)
}

rp_row <- function(values, reduced) {
  do.call(polars::pl$concat_list, values)$list$eval(reduced)$list$first()
}

rp_row_prod <- function(...) {
  rp_row(list(...), polars::pl$element()$product())
}

rp_row_median <- function(...) {
  rp_row(list(...), polars::pl$element()$median())
}

rp_row_sd <- function(...) {
  value <- polars::pl$element()
  rp_row(list(...), (value - value$min())$std())
}

rp_row_var <- function(...) {
  value <- polars::pl$element()
  rp_row(list(...), (value - value$min())$var())
}

rp_row_n_distinct <- function(...) {
  rp_row(list(...), polars::pl$element()$drop_nulls()$n_unique())
}

rp_row_n_distinct_or_missing <- function(...) {
  rp_row(list(...), polars::pl$element()$n_unique())
}

rp_range <- function(first, last) {
  polars::pl$int_range(first, last + 1)
}

rp_checks <- function(data, checks, sources) {
  inherited <- unlist(
    lapply(sources, function(source) attr(source, "rp_checks")),
    recursive = FALSE
  )
  # A LazyFrame is an environment, so an attribute set on it reaches its source too.
  if (is.environment(data)) {
    data <- data$clone()
  }
  attr(data, "rp_checks") <- c(inherited, checks)
  data
}

rp_polars <- function(data, ints) {
  polars::as_polars_lf(data)$with_columns(polars::pl$col(as.character(
    ints
  ))$cast(polars::pl$Int64))
}

rp_reports <- new.env()

rp_validate <- function(counts, conditions) {
  state <- new.env()
  report <- function(row) {
    if (is.null(state$told)) {
      row <- as.numeric(row)
      found <- lapply(seq_along(conditions), function(i) {
        list(
          check = conditions[[i]],
          passed = row[[3 * i - 2]],
          failed = row[[3 * i - 1]],
          unknown = row[[3 * i]]
        )
      })
      rp_reports$found <- c(
        rp_reports$found,
        list(list(state = state, found = found))
      )
    }
  }
  list(counts, report = report)
}

rp_aligned <- function(data, columns) {
  sizes <- lapply(columns, function(column) polars::pl$col(column)$list$len())
  unequal <- lapply(sizes[-1], function(size) size$ne_missing(sizes[[1]]))
  apart <- do.call(polars::pl$any_horizontal, unequal)
  found <- lapply(sizes, function(size) size$filter(apart)$first())
  frame <- polars::as_polars_lf(data)
  flags <- c(list(apart$any()$alias(".apart")), found)
  report <- function(row) {
    if (isTRUE(row[[1]])) {
      held <- unlist(row[-1])
      held <- ifelse(is.na(held), "a missing vector", held)
      rp_fail(
        "length-mismatch",
        paste0(
          "unnest takes the items of ",
          paste(columns, collapse = ", "),
          " in pairs, but one row holds ",
          paste(held, "in", columns, collapse = " and "),
          ". Make the vectors the same length, or unnest the columns in separate ",
          "steps to combine every item with every other"
        )
      )
    }
  }
  list(do.call(frame$select, flags), report = report)
}

rp_raise <- function(checks, flags) {
  for (i in seq_along(checks)) {
    if (!is.null(checks[[i]]$report)) {
      checks[[i]]$report(as.data.frame(flags[[i]])[1, ])
    } else if (isTRUE(any(rev(as.data.frame(flags[[i]]))[[1]], na.rm = TRUE))) {
      checks[[i]][[2]]()
    }
  }
}

rp_frames <- function(checks) {
  lapply(checks, function(check) polars::as_polars_lf(check[[1]]))
}

rp_raise_in_order <- function(checks) {
  for (check in checks) {
    rp_raise(list(check), list(polars::as_polars_lf(check[[1]])$collect()))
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
  frames <- tryCatch(
    polars::pl$collect_all(c(list(rp_polars(data, ints)), rp_frames(checks))),
    error = function(failure) {
      rp_check_all(checks)
      stop(failure)
    }
  )
  rp_raise(checks, frames[-1])
  frames[[1]]
}

rp_result <- function(data, path, ints) {
  data <- rp_collect(data, ints)
  text <- polars::cs$enum()$cast(polars::pl$String)
  data$with_columns(text)$write_ipc(
    path,
    compression = "uncompressed",
    compat_level = "oldest"
  )
  data$height
}

rp_write <- function(data, path, ints) {
  checks <- attr(data, "rp_checks")
  if (length(checks) > 0) {
    rp_check_all(checks)
  }
  rp_polars(data, ints)$sink_parquet(path)
  invisible(data)
}
