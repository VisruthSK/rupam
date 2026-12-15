rp_float <- function(x, digits = 17) {
  one <- function(v) {
    if (is.na(v)) {
      return(NA_character_)
    }
    if (digits < 17) {
      text <- sub("\\.?0+e", "e", sprintf("%.*e", digits - 1L, v))
    } else {
      for (precision in 0:16) {
        text <- sprintf("%.*e", precision, v)
        if (as.numeric(text) == v) break
      }
    }
    negative <- startsWith(text, "-")
    digits <- gsub("[-.]", "", sub("e.*", "", text))
    exponent <- as.integer(sub(".*e", "", text))
    sign <- if (negative) "-" else ""
    if (exponent < -4 || exponent >= 16) {
      mantissa <- if (nchar(digits) > 1) {
        paste0(substr(digits, 1, 1), ".", substring(digits, 2))
      } else {
        digits
      }
      return(paste0(
        sign,
        mantissa,
        "e",
        if (exponent < 0) "-" else "+",
        formatC(abs(exponent), width = 2, flag = "0")
      ))
    }
    if (exponent < 0) {
      return(paste0(sign, "0.", strrep("0", -exponent - 1), digits))
    }
    padded <- paste0(digits, strrep("0", max(0, exponent + 1 - nchar(digits))))
    fraction <- substring(padded, exponent + 2)
    paste0(
      sign,
      substr(padded, 1, exponent + 1),
      ".",
      if (fraction == "") "0" else fraction
    )
  }
  vapply(as.numeric(x), one, character(1), USE.NAMES = FALSE)
}

rp_format_value <- function(
  x,
  kind,
  precision,
  fill,
  alignment,
  positive_sign,
  width,
  grouping
) {
  # No binary64 value needs more than 1074 fractional digits. Format the
  # exact part first so sprintf never reaches its result length limit.
  digits <- as.integer(min(precision, 1074))
  zero_tail <- if (kind %in% c("f", "e", "%")) {
    strrep("0", precision - digits)
  } else {
    ""
  }
  fixed <- function(v) {
    paste0(sprintf("%.*f", digits, v), zero_tail)
  }
  scientific <- function(v) {
    text <- sprintf("%.*e", digits, v)
    if (nzchar(zero_tail)) {
      sub("e", paste0(zero_tail, "e"), text, fixed = TRUE)
    } else {
      text
    }
  }
  group <- function(body, prefix) {
    whole <- regmatches(body, regexpr("^[0-9]+", body))
    if (!length(whole)) {
      return(body)
    }
    rest <- substring(body, nchar(whole) + 1L)
    if (fill == "0" && alignment == "after_sign") {
      needed <- max(0, width - nchar(prefix) - nchar(rest))
      n <- max(nchar(whole), needed - needed %/% 4)
      while (n + (n - 1) %/% 3 < needed) {
        n <- n + 1
      }
      whole <- paste0(strrep("0", n - nchar(whole)), whole)
    }
    paste0(
      gsub("(?<=[0-9])(?=(?:[0-9]{3})+$)", ",", whole, perl = TRUE),
      rest
    )
  }
  one <- function(v) {
    if (is.na(v)) {
      return(NA_character_)
    }
    if (kind == "text") {
      prefix <- ""
      body <- v
    } else {
      negative <- v < 0 || (v == 0 && 1 / v < 0)
      v <- abs(v)
      prefix <- if (negative) "-" else positive_sign
      body <- switch(
        kind,
        d = sprintf("%.0f", v),
        f = fixed(v),
        e = scientific(v),
        g = sprintf("%.*g", digits, v),
        `%` = if (is.infinite(v * 100)) {
          "inf%"
        } else {
          paste0(fixed(v * 100), "%")
        },
        shortest = rp_float(v)
      )
      if (grouping) {
        body <- group(body, prefix)
      }
    }
    padding <- max(0L, width - nchar(prefix) - nchar(body))
    pad <- strrep(fill, padding)
    switch(
      alignment,
      left = paste0(prefix, body, pad),
      center = paste0(
        strrep(fill, padding %/% 2),
        prefix,
        body,
        strrep(fill, padding - padding %/% 2)
      ),
      after_sign = paste0(prefix, pad, body),
      right = paste0(pad, prefix, body)
    )
  }
  vapply(as.list(x), one, character(1), USE.NAMES = FALSE)
}
