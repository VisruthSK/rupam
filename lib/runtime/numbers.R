rp_fail <- function(code, message) {
  stop(structure(
    class = c("rupam_error", "error", "condition"),
    list(message = message, call = NULL, code = code)
  ))
}

rp_overflow <- function() {
  rp_fail("arithmetic-overflow", "Arithmetic overflow: Int out of range")
}

rp_not_finite <- function() {
  rp_fail("arithmetic-overflow", "Arithmetic overflow: a result is not finite")
}

rp_outside_domain <- function(message) {
  rp_fail("refinement-required", message)
}

rp_domain <- function(x, broken, message) {
  if (isTRUE(broken(x))) {
    rp_outside_domain(message)
  }
  x
}

rp_power <- function(a, b, message) {
  if (isTRUE((a < 0 && b != floor(b)) || (a == 0 && b < 0))) {
    rp_outside_domain(message)
  }
  a^b
}

rp_int <- function(x) {
  if (any(abs(x) > 9007199254740991, na.rm = TRUE)) {
    rp_overflow()
  }
  x
}

rp_date_range <- function() {
  rp_fail(
    "dialect-capability",
    "Dates are limited to 0001-01-01 to 9999-12-31"
  )
}

rp_date <- function(x) {
  first <- as.Date("0001-01-01")
  last <- as.Date("9999-12-31")
  if (any(x < first | x > last, na.rm = TRUE)) {
    rp_date_range()
  }
  x
}

rp_beyond_int <- function() {
  rp_fail("conversion-range", "Int() was given a value outside the Int range")
}

rp_whole <- function(x) {
  if (any(abs(x) > 9007199254740991, na.rm = TRUE)) {
    rp_beyond_int()
  }
  x
}

rp_unparsed <- function(expected) {
  rp_fail("assertion-failed", paste("Text is not", expected))
}

rp_parsed <- function(text, value, expected) {
  if (any(!is.na(text) & is.na(value))) {
    rp_unparsed(expected)
  }
  value
}

rp_int_sum <- function(x) {
  rp_int(sum(abs(x), na.rm = TRUE))
  sum(x, na.rm = TRUE)
}

rp_missing_value <- function() {
  rp_fail(
    "missing-under-error",
    "A reduction met a missing value and missing = error"
  )
}

rp_complete <- function(x) {
  if (anyNA(x)) {
    rp_missing_value()
  }
  x
}

rp_finite <- function(x) {
  if (is.double(x) && any(is.nan(x) | is.infinite(x))) {
    rp_not_finite()
  }
  x
}
