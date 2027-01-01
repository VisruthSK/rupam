rp_quote <- function(text) {
  text <- gsub("\\", "\\\\", text, fixed = TRUE)
  text <- gsub("\"", "\\\"", text, fixed = TRUE)
  text <- gsub("\n", "\\n", text, fixed = TRUE)
  text <- gsub("\t", "\\t", text, fixed = TRUE)
  text <- gsub("\r", "\\r", text, fixed = TRUE)
  hidden <- c(
    1:31,
    127:159,
    173,
    1564,
    8203,
    8206:8207,
    8232:8238,
    8288,
    8294:8297,
    65279,
    917505,
    917536:917631
  )
  for (code in intersect(unlist(lapply(enc2utf8(text), utf8ToInt)), hidden)) {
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

rp_format <- function(v, shape, digits = 17) {
  if (is.character(shape)) {
    return(switch(
      shape,
      int = format(v, scientific = FALSE),
      float = rp_float(v, digits),
      bool = if (isTRUE(v)) "TRUE" else "FALSE",
      enum = v,
      string = rp_quote(v),
      date = paste0(
        'd"',
        stringr::str_pad(as.character(v), 10, pad = "0"),
        '"'
      ),
      time = paste0('t"', as.character(v), '"'),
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
    newtype = paste0(shape[[2]], "(", rp_format(v, shape[[3]], digits), ")"),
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
            label <- if (length(f) > 2) f[[3]] else f[[1]]
            paste0(label, " = ", rp_format(v[[f[[1]]]], f[[2]], digits))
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
      paste0(
        "cannot combine vectors of different lengths: they have ",
        paste(sort(unique(lengths(vectors))), collapse = " and "),
        " items"
      )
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
