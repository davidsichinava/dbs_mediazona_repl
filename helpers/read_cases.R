# Read one casualty per JSON file, preserving the original flattening and NULL
# handling. Cache batches rather than individual files to reduce small-file I/O.
# Set cache_dir = NULL to bypass caching. Delete the cache to force a rebuild.
read_cases <- function(json_files, cache_dir = "processed_data/cache/json_cases",
                       batch_size = 5000L) {
  if (!length(json_files)) stop("No JSON case files found.")
  stopifnot(length(batch_size) == 1L, is.finite(batch_size),
            batch_size >= 1L, batch_size == as.integer(batch_size))
  # Checking ~218,000 files on Dropbox takes a few minutes; say so instead of looking hung.
  message(sprintf("Checking %d JSON files against the cache (can take a few minutes on Dropbox)", length(json_files)))
  metadata <- file.info(json_files, extra_cols = FALSE)
  if (anyNA(metadata$size) || any(metadata$isdir)) {
    stop("Some JSON paths are missing, inaccessible, or directories.")
  }
  # Path, size and modification time detect normal downloads/edits. An edit that
  # preserves both size and timestamp requires a manual cache rebuild.
  manifest <- data.frame(path = normalizePath(json_files, winslash = "/"),
                         size = metadata$size,
                         mtime = as.numeric(metadata$mtime))
  if (!is.null(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  groups <- split(seq_along(json_files), ceiling(seq_along(json_files) / batch_size))
  parsed <- reused <- 0L
  batches <- lapply(seq_along(groups), function(i) {
    rows <- groups[[i]]
    signature <- manifest[rows, , drop = FALSE]
    cache_file <- if (!is.null(cache_dir)) file.path(cache_dir, sprintf("batch_%05d.rds", i))
    cached <- if (length(cache_file) && file.exists(cache_file)) {
      tryCatch(readRDS(cache_file), error = function(e) NULL)
    }
    # Increment version whenever parsing semantics change.
    if (is.list(cached) && identical(cached$version, 1L) &&
        identical(cached$manifest, signature) && inherits(cached$data, "data.frame")) {
      reused <<- reused + length(rows)
      return(cached$data)
    }
    records <- lapply(json_files[rows], function(file) {
      tryCatch({
        record <- jsonlite::fromJSON(file, flatten = TRUE)
        if (!length(record)) return(NULL)
        record[vapply(record, is.null, logical(1))] <- NA
        record <- tibble::as_tibble(record)
        record$file_name <- basename(file)
        record
      }, error = function(e) stop("Cannot read ", file, ": ", conditionMessage(e), call. = FALSE))
    })
    data <- dplyr::bind_rows(records)
    if (length(cache_file)) {
      saveRDS(list(version = 1L, manifest = signature, data = data),
              cache_file, compress = FALSE)
    }
    parsed <<- parsed + length(rows)
    message(sprintf("JSON batch %d/%d read", i, length(groups)))
    data
  })
  message(sprintf("JSON files: %d parsed, %d reused from cache", parsed, reused))
  dplyr::bind_rows(batches)
}
