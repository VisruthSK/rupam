rp_fail <- function(code, message) {
  stop(structure(class = c("rupam_error", "error", "condition"),
                 list(message = message, call = NULL, code = code)))
}

rp_int <- function(x) {
  if (any(abs(x) > 9007199254740991, na.rm = TRUE)) rp_fail("arithmetic-overflow", "arithmetic overflow: Int out of range")
  x
}

rp_int_sum <- function(x) {
  rp_int(sum(abs(x), na.rm = TRUE))
  sum(x, na.rm = TRUE)
}

rp_finite <- function(x) {
  if (is.double(x) && any(is.nan(x) | is.infinite(x))) rp_fail("arithmetic-overflow", "arithmetic overflow: a result is not finite")
  x
}
