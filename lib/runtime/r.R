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

rp_dynamic <- function(v) {
  tag <- attr(v, "tag")
  if (!is.null(tag)) {
    if (length(v) == 0) {
      return(tag)
    }
    shapes <- jsonlite::fromJSON(attr(v, "shapes"), simplifyVector = FALSE)
    return(paste0(
      tag,
      "(",
      paste(mapply(rp_format, v, shapes), collapse = ", "),
      ")"
    ))
  }
  if (is.null(v) || (is.atomic(v) && length(v) == 1 && is.na(v))) {
    return("None")
  }
  if (is.atomic(v) && length(v) != 1) {
    return(paste0(
      "[",
      paste(vapply(as.list(v), rp_dynamic, ""), collapse = ", "),
      "]"
    ))
  }
  if (is.logical(v)) {
    return(if (v) "TRUE" else "FALSE")
  }
  if (is.double(v)) {
    return(rp_float(v))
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
      paste(names(v), "=", vapply(v, rp_dynamic, ""), collapse = ", "),
      "}"
    ))
  }
  if (is.list(v)) {
    return(paste0("[", paste(vapply(v, rp_dynamic, ""), collapse = ", "), "]"))
  }
  paste(format(v), collapse = " ")
}

rp_clock <- function(v) {
  s <- as.numeric(v)
  sprintf("%02d:%02d:%02d", s %/% 3600, s %/% 60 %% 60, s %% 60)
}

rp_format <- function(v, shape) {
  if (is.character(shape)) {
    return(switch(
      shape,
      int = format(v, scientific = FALSE),
      float = rp_float(v),
      bool = if (isTRUE(v)) "TRUE" else "FALSE",
      string = rp_quote(v),
      date = paste0('d"', format(v), '"'),
      time = paste0('t"', rp_clock(v), '"'),
      regex = paste0('r"', v, '"'),
      duration = paste0("days(", v, ")"),
      period = paste0("months(", v, ")"),
      `function` = "<function>",
      rp_dynamic(v)
    ))
  }
  switch(
    shape[[1]],
    list = paste0(
      "[",
      paste(vapply(v, rp_format, "", shape[[2]]), collapse = ", "),
      "]"
    ),
    option = if (is.null(v) || (length(v) == 1 && is.na(v))) {
      "None"
    } else {
      rp_format(v, shape[[2]])
    },
    tuple = paste0(
      "(",
      paste(mapply(rp_format, v, shape[-1]), collapse = ", "),
      ")"
    ),
    record = paste0(
      "{",
      paste(
        vapply(
          shape[[2]],
          function(f) {
            paste0(f[[1]], " = ", rp_format(v[[f[[1]]]], f[[2]]))
          },
          ""
        ),
        collapse = ", "
      ),
      "}"
    ),
    rp_dynamic(v)
  )
}

rp_show <- function(v, shape) {
  rp_format(v, jsonlite::fromJSON(shape, simplifyVector = FALSE))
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

rp_rooted <- function(path) grepl("^([A-Za-z]:)?/", path)

rp_clean <- function(path) {
  path <- gsub("\\", "/", path, fixed = TRUE)
  if (!rp_rooted(path)) {
    path <- paste0(gsub("\\", "/", getwd(), fixed = TRUE), "/", path)
  }
  prefix <- regmatches(path, regexpr("^([A-Za-z]:)?/", path))
  kept <- character()
  for (segment in strsplit(
    substring(path, nchar(prefix) + 1),
    "/",
    fixed = TRUE
  )[[1]]) {
    if (segment == "..") {
      kept <- head(kept, -1)
    } else if (!segment %in% c("", ".")) {
      kept <- c(kept, segment)
    }
  }
  paste0(prefix, paste(kept, collapse = "/"))
}

rp_root <- function() {
  root <- Sys.getenv("RUPAM_ROOT")
  if (nzchar(root)) {
    return(rp_clean(root))
  }
  loadNamespace("here")
  project <- tryCatch(
    {
      suppressMessages(here::i_am("rupam.toml"))
      TRUE
    },
    error = function(e) FALSE
  )
  rp_clean(if (project) here::here() else getwd())
}

rp_path <- function(path) {
  rp_clean(if (rp_rooted(path)) path else file.path(rp_root(), path))
}

rp_absolute <- function(path) rp_path(path)
