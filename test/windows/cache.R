arguments <- commandArgs(trailingOnly = TRUE)
for (path in arguments[-1]) eval(parse(path), envir = environment())

builds <- list()
table <- function(name, rows) {
  force(name)
  function() {
    builds[[name]] <<- (if (is.null(builds[[name]])) 0 else builds[[name]]) + 1
    tibble::tibble(x = seq_len(rows))
  }
}

size <- as.numeric(utils::object.size(tibble::tibble(x = seq_len(100000))))
rp_cache_bytes <- 3.5 * size

rp_hold("penguins", table("penguins", 100000))
for (i in seq_len(200)) {
  rp_hold(paste0("t", i), table(paste0("t", i), 100000))
  stopifnot(nrow(rp_use("penguins")) == 100000)
}
stopifnot(builds$penguins == 1)
resident <- Filter(function(entry) entry$resident, as.list(rp_entries))
stopifnot(length(resident) == 3, "penguins" %in% names(resident))

stopifnot(nrow(rp_use("t1")) == 100000, builds$t1 == 2)

parquet <- file.path(tempdir(), "columns.parquet")
arrow::write_parquet(data.frame(a = as.numeric(seq_len(100000)), b = as.numeric(seq_len(100000)), c = as.numeric(seq_len(100000))), parquet)
source <- rp_source(parquet, "parquet", c(a = "Float64", b = "Float64", c = "Float64"), character())
rp_cache_bytes <- 2.5 * as.numeric(utils::object.size(as.numeric(seq_len(100000))))
stopifnot(identical(names(rp_columns(source, c("a", "b"))), c("a", "b")))
stopifnot(identical(names(rp_columns(source, "c")), "c"))
stopifnot(length(source$loaded) <= 2, "c" %in% names(source$loaded))
stopifnot(sum(rp_columns(source, c("a", "b", "c"))$a) == sum(seq_len(100000)))

rp_forget("penguins")
stopifnot(!exists("penguins", envir = rp_entries, inherits = FALSE))
cat("the session cache keeps what is used and evicts the least recently used\n")
