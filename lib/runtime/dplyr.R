suppressPackageStartupMessages(library(dplyr))
invisible(requireNamespace("arrow", quietly = TRUE))

rp_wider <- function(data, ids, key, value, labels) {
  if (!all(data[[key]] %in% labels)) stop("Unexpected pivot key")
  if (anyDuplicated(data[c(ids, key)])) stop("Duplicate pivot cell")
  data[[key]] <- factor(data[[key]], levels = labels)
  tidyr::pivot_wider(data, id_cols = all_of(ids), names_from = all_of(key),
                     values_from = all_of(value), names_expand = TRUE)
}

rp_covered <- function(left, right, key, kind) {
  sides <- switch(kind, left = list(list(left, right)), right = list(list(right, left)),
                  list(list(left, right), list(right, left)))
  for (side in sides)
    if (nrow(dplyr::anti_join(side[[1]], side[[2]], by = key, na_matches = "never")) > 0)
      rp_fail("join-keys", paste0(kind, "_join with unmatched = error found rows with no match on ", key))
  left
}

rp_assert_key <- function(data, columns) {
  if (anyNA(data[columns])) rp_fail("not-a-key", paste0(paste(columns, collapse = ", "), " is not a key: some rows are missing it"))
  if (anyDuplicated(data[columns])) rp_fail("not-a-key", paste0(paste(columns, collapse = ", "), " is not a key: some rows repeat it"))
  data
}

rp_present <- function(x) {
  if (anyNA(x)) stop("filter condition is missing and missing = error", call. = FALSE)
  x
}

options(arrow.int64_downcast = FALSE)

rp_load <- function(path, format, columns, missing) {
  types <- list(Int64 = arrow::int64(), Float64 = arrow::float64(), Bool = arrow::boolean(), String = arrow::utf8(), Date = arrow::date32())
  if (format == "parquet") {
    arrow::read_parquet(path, col_select = dplyr::all_of(names(columns)), as_data_frame = FALSE)
  } else {
    fields <- Map(function(name, kind) arrow::field(name, types[[kind]]), names(columns), columns)
    arrow::read_delim_arrow(path, schema = arrow::schema(unname(fields)), skip = 1, na = as.character(missing),
                            parse_options = arrow::CsvParseOptions$create(delimiter = if (format == "tsv") "\t" else ",", ignore_empty_lines = FALSE, newlines_in_values = TRUE),
                            as_data_frame = FALSE)
  }
}

rp_frame <- function(table) {
  data <- dplyr::as_tibble(as.data.frame(table))
  data[] <- lapply(data, function(x) {
    if (is.double(x) && !bit64::is.integer64(x)) x[is.nan(x)] <- NA
    x
  })
  data
}

rp_read <- function(path, format, columns, missing) {
  rp_frame(rp_load(path, format, columns, missing))
}

rp_result <- function(data, path) {
  arrow::write_ipc_file(data, path, chunk_size = 65536L, compression = "uncompressed")
  nrow(data)
}

rp_sources <- new.env(parent = emptyenv())
rp_entries <- new.env(parent = emptyenv())
rp_cache_bytes <- 2 * 1024^3
rp_clock <- 0

rp_touch <- function(entry) {
  rp_clock <<- rp_clock + 1
  entry$used <- rp_clock
}

rp_evict <- function(keep) {
  resident <- Filter(function(entry) entry$resident, as.list(rp_entries, all.names = TRUE))
  total <- sum(vapply(resident, function(entry) entry$size, numeric(1)))
  order <- order(vapply(resident, function(entry) entry$used, numeric(1)))
  for (key in names(resident)[order]) {
    if (total <= rp_cache_bytes) break
    if (key %in% keep) next
    entry <- resident[[key]]
    entry$drop()
    entry$resident <- FALSE
    total <- total - entry$size
  }
}

rp_entry <- function(key, drop) {
  entry <- new.env(parent = emptyenv())
  entry$resident <- FALSE
  entry$size <- 0
  entry$used <- 0
  entry$drop <- drop
  rp_entries[[key]] <- entry
  entry
}

rp_store <- function(key, entry, value) {
  entry$resident <- TRUE
  entry$size <- if (inherits(value, "rp_source")) 0 else as.numeric(utils::object.size(value))
  rp_touch(entry)
  rp_evict(key)
}

rp_hold <- function(name, build) {
  entry <- rp_entry(name, function() entry$data <- NULL)
  entry$build <- build
  entry$data <- build()
  rp_store(name, entry, entry$data)
  invisible(NULL)
}

rp_use <- function(name) {
  entry <- rp_entries[[name]]
  if (is.null(entry)) return(get(name, envir = environment(rp_use)))
  if (entry$resident) {
    rp_touch(entry)
  } else {
    entry$data <- entry$build()
    rp_store(name, entry, entry$data)
  }
  entry$data
}

rp_forget <- function(name) {
  if (exists(name, envir = rp_entries, inherits = FALSE)) rm(list = name, envir = rp_entries)
}

rp_source <- function(path, format, columns, missing) {
  key <- paste(path, format, paste(names(columns), columns, collapse = ","), paste(missing, collapse = ","), sep = "\r")
  if (is.null(rp_sources[[key]])) {
    source <- new.env(parent = emptyenv())
    source$id <- length(ls(rp_sources)) + 1
    source$path <- path
    source$format <- format
    source$columns <- columns
    source$missing <- missing
    source$loaded <- list()
    class(source) <- "rp_source"
    rp_sources[[key]] <- source
  }
  rp_sources[[key]]
}

rp_column_key <- function(source, name) paste("column", source$id, name)

rp_columns <- function(data, needed) {
  if (!inherits(data, "rp_source")) return(data)
  all <- names(data$columns)
  needed <- if (is.null(needed) || data$format != "parquet") all else all[all %in% needed]
  if (!length(needed)) needed <- all[1]
  keys <- vapply(needed, function(name) rp_column_key(data, name), character(1))
  absent <- setdiff(needed, names(data$loaded))
  for (name in setdiff(needed, absent)) rp_touch(rp_entries[[rp_column_key(data, name)]])
  if (length(absent)) {
    read <- if (data$format == "parquet") data$columns[absent] else data$columns
    loaded <- rp_frame(rp_load(data$path, data$format, read, data$missing))[absent]
    for (name in names(loaded)) {
      data$loaded[[name]] <- loaded[[name]]
      local({
        column <- name
        entry <- rp_entry(rp_column_key(data, column), function() data$loaded[[column]] <- NULL)
        entry$resident <- TRUE
        entry$size <- as.numeric(utils::object.size(loaded[[column]]))
        rp_touch(entry)
      })
    }
    rp_evict(keys)
  }
  dplyr::as_tibble(data$loaded[needed])
}

rp_count <- function(data) {
  if (!inherits(data, "rp_source")) return(nrow(data))
  if (data$format == "parquet") return(arrow::ParquetFileReader$create(data$path)$num_rows)
  nrow(rp_columns(data, NULL))
}

rp_rows <- function(data, path) {
  rows <- arrow::arrow_table(rows = arrow::Array$create(rp_count(data), arrow::int64()))
  arrow::write_ipc_file(rows, path, compression = "uncompressed")
}

rp_slice <- function(source, offset, limit) {
  reader <- arrow::Scanner$create(arrow::open_dataset(source$path, format = "parquet"), use_threads = FALSE)$ToRecordBatchReader()
  batches <- list()
  first <- 0
  while (!is.null(batch <- reader$read_next_batch()) && first < offset + limit) {
    last <- first + batch$num_rows
    if (last > offset) {
      from <- max(0, offset - first)
      batches[[length(batches) + 1]] <- batch$Slice(from, min(batch$num_rows, offset + limit - first) - from)
    }
    first <- last
  }
  if (!length(batches)) return(rp_columns(source, NULL)[0, ])
  table <- do.call(arrow::concat_tables, lapply(batches, arrow::as_arrow_table))
  rp_frame(table$SelectColumns(match(names(source$columns), names(table)) - 1L))
}

rp_window <- function(data, offset, limit, path) {
  if (inherits(data, "rp_source") && data$format == "parquet")
    return(rp_result(rp_slice(data, offset, limit), path))
  data <- rp_columns(data, NULL)
  end <- min(nrow(data), offset + limit)
  rows <- if (offset < end) seq.int(offset + 1, end) else integer()
  rp_result(data[rows, ], path)
}

rp_write <- function(data, path) {
  arrow::write_parquet(data, path)
  invisible(data)
}
