rp_quote <- function(text) {
  text <- gsub("\\", "\\\\", text, fixed = TRUE)
  text <- gsub("\"", "\\\"", text, fixed = TRUE)
  text <- gsub("\n", "\\n", text, fixed = TRUE)
  text <- gsub("\t", "\\t", text, fixed = TRUE)
  text <- gsub("\r", "\\r", text, fixed = TRUE)
  for (code in c(1:8, 11:12, 14:31, 127)) {
    text <- gsub(intToUtf8(code), sprintf("\\u{%x}", code), text, fixed = TRUE)
  }
  paste0("\"", text, "\"")
}

rp_dynamic <- function(v, digits = 17) {
  tag <- attr(v, "tag")
  if (!is.null(tag)) {
    if (length(v) == 0) {
      return(tag)
    }
    shapes <- jsonlite::fromJSON(attr(v, "shapes"), simplifyVector = FALSE)
    return(paste0(
      tag,
      "(",
      paste(
        mapply(rp_format, v, shapes, MoreArgs = list(digits = digits)),
        collapse = ", "
      ),
      ")"
    ))
  }
  if (is.null(v) || (is.atomic(v) && length(v) == 1 && is.na(v))) {
    return("None")
  }
  if (is.atomic(v) && length(v) != 1) {
    return(paste0(
      "[",
      paste(vapply(as.list(v), rp_dynamic, "", digits), collapse = ", "),
      "]"
    ))
  }
  if (is.logical(v)) {
    return(if (v) "TRUE" else "FALSE")
  }
  if (is.double(v)) {
    return(rp_float(v, digits))
  }
  if (is.character(v)) {
    return(rp_quote(v))
  }
  if (is.function(v)) {
    return("<function>")
  }
  if (!is.null(names(v))) {
    return(paste0(
      "{",
      paste(names(v), "=", vapply(v, rp_dynamic, "", digits), collapse = ", "),
      "}"
    ))
  }
  if (is.list(v)) {
    return(paste0(
      "[",
      paste(vapply(v, rp_dynamic, "", digits), collapse = ", "),
      "]"
    ))
  }
  paste(format(v), collapse = " ")
}

rp_clock <- function(v) {
  s <- as.numeric(v)
  sprintf("%02d:%02d:%02d", s %/% 3600, s %/% 60 %% 60, s %% 60)
}

rp_date_text <- function(v, picture = "%1$04d-%2$02d-%3$02d") {
  parts <- as.POSIXlt(v, tz = "UTC")
  ifelse(
    is.na(v),
    NA_character_,
    sprintf(picture, parts$year + 1900L, parts$mon + 1L, parts$mday)
  )
}

rp_format <- function(v, shape, digits = 17) {
  if (is.character(shape)) {
    return(switch(
      shape,
      int = format(v, scientific = FALSE),
      float = rp_float(v, digits),
      bool = if (isTRUE(v)) "TRUE" else "FALSE",
      string = rp_quote(v),
      date = paste0('d"', rp_date_text(v), '"'),
      time = paste0('t"', rp_clock(v), '"'),
      regex = paste0('r"', v, '"'),
      duration = paste0("days(", v, ")"),
      period = paste0("months(", v, ")"),
      `function` = "<function>",
      rp_dynamic(v, digits)
    ))
  }
  switch(
    shape[[1]],
    list = paste0(
      "[",
      paste(vapply(v, rp_format, "", shape[[2]], digits), collapse = ", "),
      "]"
    ),
    option = if (is.null(v) || (is.atomic(v) && length(v) == 1 && is.na(v))) {
      "None"
    } else {
      rp_format(v, shape[[2]], digits)
    },
    tuple = paste0(
      "(",
      paste(
        mapply(rp_format, v, shape[-1], MoreArgs = list(digits = digits)),
        collapse = ", "
      ),
      ")"
    ),
    record = paste0(
      "{",
      paste(
        vapply(
          shape[[2]],
          function(f) {
            paste0(f[[1]], " = ", rp_format(v[[f[[1]]]], f[[2]], digits))
          },
          ""
        ),
        collapse = ", "
      ),
      "}"
    ),
    rp_dynamic(v, digits)
  )
}

rp_show <- function(v, shape, digits) {
  rp_format(v, jsonlite::fromJSON(shape, simplifyVector = FALSE), digits)
}

rp_equal <- function(a, b) {
  if (is.null(a) || is.null(b)) {
    return(is.null(a) && is.null(b))
  }
  if (!identical(attr(a, "tag"), attr(b, "tag")) || length(a) != length(b)) {
    return(FALSE)
  }
  if (is.list(a) || is.list(b)) {
    if (!is.null(names(a))) {
      b <- b[names(a)]
    }
    return(all(vapply(Map(rp_equal, a, b), isTRUE, TRUE)))
  }
  a <- unname(a)
  b <- unname(b)
  identical(is.na(a), is.na(b)) && all(a == b, na.rm = TRUE)
}

rp_each <- function(f, ...) {
  vectors <- list(...)
  if (length(unique(lengths(vectors))) > 1L) {
    rp_fail(
      "length-mismatch",
      "Vectors of different lengths do not combine; no recycling"
    )
  }
  unname(do.call(Map, c(list(f), vectors)))
}

rp_element <- function(x, i) {
  n <- length(x)
  if (is.null(i)) {
    i <- n
  }
  if (i < 1 || i > n) {
    stop("index ", i, " is outside 1..", n, call. = FALSE)
  }
  x[[as.integer(i)]]
}

rp_slice <- function(x, a, b) {
  n <- length(x)
  a <- if (is.null(a)) 1L else as.integer(a)
  b <- if (is.null(b)) n else as.integer(b)
  if (a < 1 || b > n) {
    stop("slice ", a, "..=", b, " is outside 1..", n, call. = FALSE)
  }
  if (a > b) x[0] else x[a:b]
}

rp_lookup <- function(rows) {
  if (nrow(rows) == 0) NULL else as.list(rows)
}
