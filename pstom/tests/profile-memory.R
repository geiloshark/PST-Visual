# Profile real package operations in one fresh R process per configuration.
# Run with --help for usage. No original source, fixtures, or mocked RTMB.
parse_options <- function(args) {
  options <- list()
  for (arg in args) {
    if (!grepl("^--[^=]+=.+$", arg)) stop("Expected --name=value: ", arg)
    key <- sub("=.*$", "", substring(arg, 3))
    if (!is.null(options[[key]])) stop("Duplicate option: ", key)
    options[[key]] <- sub("^[^=]+=", "", arg)
  }
  options
}
positive_integers <- function(value) {
  values <- suppressWarnings(as.numeric(strsplit(value, ",", fixed = TRUE)[[1]]))
  if (!length(values) || any(!is.finite(values)) ||
      any(values < 1 | values != floor(values) | values > .Machine$integer.max))
    stop("Dimensions must be comma-separated positive integers.")
  unique(as.integer(values))
}
rss_mib <- function(field) {
  if (!file.exists("/proc/self/status")) return(NA_real_)
  line <- grep(paste0("^", field, ":"), readLines("/proc/self/status"), value = TRUE)
  if (length(line) != 1L) return(NA_real_)
  as.numeric(strsplit(trimws(sub("^[^:]+:", "", line)), "\\s+")[[1]][1]) / 1024
}

run_worker <- function(config) {
  # Record failures as rows, rather than silently skipping configurations.
  row <- config$row
  row$package <- config$package
  row$seed <- config$seed
  row$depletion <- if (row$operation == "shape") config$depletion else NA_real_
  row$package_version <- NA_character_
  row$r_version <- as.character(getRversion())
  row$status <- "error"
  row$effective_stochastic <- NA
  row$effective_iterations <- NA_integer_
  row$effective_time <- NA_integer_
  row$ages <- NA_integer_
  row$baseline_rss_mib <- NA_real_
  row$peak_rss_mib <- NA_real_
  row$peak_r_heap_mib <- NA_real_
  row$elapsed_seconds <- NA_real_
  row$error <- ""
  tryCatch({
    if (!requireNamespace(config$package, quietly = TRUE))
      stop("Install the package and its dependencies before profiling: ", config$package)
    row$package_version <- as.character(utils::packageVersion(config$package))
    object <- readRDS(config$object)
    if (!methods::is(object, "om")) stop("The RDS must contain an 'om' object.")
    set.seed(config$seed)
    # Use the package's real resizing behaviour, including reference-point
    # resampling. Setup is outside the timed operation but inside process RSS.
    resize <- getExportedValue(config$package, "samples<-")
    object <- resize(object, value = as.numeric(row$samples))
    row$ages <- length(object@ages)
    operation <- getExportedValue(config$package, row$operation)
    call_args <- list(object = object, stochastic = row$stochastic,
                      iterations = row$iterations, time = row$time, verbose = FALSE)
    if (row$operation == "shape") {
      call_args$depletion <- config$depletion
      call_args$safe <- row$safe
    }
    row$baseline_rss_mib <- rss_mib("VmRSS")
    invisible(gc(reset = TRUE))
    started <- proc.time()[["elapsed"]]
    result <- tryCatch(do.call(operation, call_args), finally = {
      row$elapsed_seconds <- proc.time()[["elapsed"]] - started
      # Read RSS before allocating the heap/report tables.
      row$peak_rss_mib <- rss_mib("VmHWM")
      heap <- gc()
      row$peak_r_heap_mib <- sum(heap[, 6L])
    })
    settings <- result@settings[[if (row$operation == "pdyn") "projection" else "ref_points"]]
    row$effective_stochastic <- settings$stochastic
    row$effective_iterations <- settings$iterations
    row$effective_time <- if (row$operation == "pdyn") length(result@time) else settings$time
    row$status <- "ok"
  }, error = function(e) {
    row$error <<- conditionMessage(e)
  })
  row
}

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  if (!length(args) || "--help" %in% args) {
    cat(paste(
      "Profile memory for a saved OM object using the installed package.",
      "Run from the repository root:",
      "Rscript pstom/tests/profile-memory.R --object=/path/to/model.rds",
      "Options (comma-separated values create a full Cartesian grid):",
      "  --samples=1,10 --iterations=1,10 --time=50,100",
      "  --operations=pdyn,shape        Also supports rp",
      "  --stochastic=true             true, false, or true,false",
      "  --safe=true                   shape only; true,false supported",
      "  --depletion=0.6 --seed=1 --package=pstom",
      "  --output=generated-artifacts/memory-profile.csv",
      "Each case uses a fresh R process; failed cases are retained in the CSV.",
      "Peak process RSS is available on Linux; peak R heap is also reported.",
      sep = "\n"), "\n")
    return(invisible(NULL))
  }
  options <- parse_options(args)
  if (!is.null(options$worker)) {
    config <- readRDS(options$worker)
    saveRDS(run_worker(config), options$result)
    return(invisible(NULL))
  }
  allowed <- c("object", "samples", "iterations", "time", "operations",
               "stochastic", "safe", "depletion", "seed", "package", "output")
  if (any(!names(options) %in% allowed)) stop("Unknown option: ",
    paste(setdiff(names(options), allowed), collapse = ", "))
  if (is.null(options$object)) stop("--object=/path/to/model.rds is required.")
  object_path <- normalizePath(options$object, mustWork = TRUE)
  defaults <- list(samples = "1,10", iterations = "1,10", time = "50,100",
                   operations = "pdyn,shape", stochastic = "true", safe = "true",
                   depletion = "0.6", seed = "1", package = "pstom",
                   output = "generated-artifacts/memory-profile.csv")
  for (key in names(defaults))
    if (is.null(options[[key]])) options[[key]] <- defaults[[key]]
  operations <- unique(strsplit(options$operations, ",", fixed = TRUE)[[1]])
  if (any(!operations %in% c("pdyn", "shape", "rp")))
    stop("--operations must contain pdyn, shape, or rp.")
  logical_values <- function(x) {
    values <- strsplit(tolower(x), ",", fixed = TRUE)[[1]]
    if (any(!values %in% c("true", "false"))) stop("Use true or false for logical options.")
    unique(values == "true")
  }
  stochastic <- logical_values(options$stochastic)
  safe <- logical_values(options$safe)
  depletion <- suppressWarnings(as.numeric(options$depletion))
  if (length(depletion) != 1L || !is.finite(depletion) || depletion <= 0 || depletion >= 1)
    stop("--depletion must be a number between 0 and 1.")
  seed <- positive_integers(options$seed)
  if (length(seed) != 1L) stop("--seed requires one integer.")
  dimensions <- expand.grid(
    samples = positive_integers(options$samples),
    iterations = positive_integers(options$iterations),
    time = positive_integers(options$time), stochastic = stochastic,
    KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE
  )
  grid <- do.call(rbind, lapply(operations, function(operation) {
    variants <- if (operation == "shape") safe else NA
    do.call(rbind, lapply(variants, function(mode) {
      data.frame(operation = operation, dimensions, safe = mode)
    }))
  }))
  script_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  script <- normalizePath(sub("^--file=", "", script_arg[[1]]), mustWork = TRUE)
  output <- path.expand(options$output)
  if (file.exists(output)) stop("Output already exists; choose a new --output path: ", output)
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  work <- tempfile("memory-profile-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  results <- list()
  cat("Profiling", nrow(grid), "configurations; large grids can require substantial RAM and time.\n")
  for (i in seq_len(nrow(grid))) {
    config_path <- file.path(work, "config.rds")
    result_path <- file.path(work, "result.rds")
    log_path <- file.path(work, "worker.log")
    unlink(result_path)
    saveRDS(list(row = grid[i, , drop = FALSE], object = object_path,
                 package = options$package, seed = seed, depletion = depletion), config_path)
    status <- system2(file.path(R.home("bin"), "Rscript"),
      c(shQuote(script), shQuote(paste0("--worker=", config_path)),
        shQuote(paste0("--result=", result_path))), stdout = log_path, stderr = log_path)
    if (!file.exists(result_path)) {
      # Includes workers killed by the OS; do not report an invented peak.
      row <- grid[i, , drop = FALSE]
      row$package <- options$package
      row$seed <- seed
      row$depletion <- if (row$operation == "shape") depletion else NA_real_
      row$package_version <- NA_character_
      row$r_version <- as.character(getRversion())
      row$status <- "worker_failed"
      row$effective_stochastic <- NA
      row$effective_iterations <- row$effective_time <- row$ages <- NA_integer_
      row$baseline_rss_mib <- row$peak_rss_mib <- row$peak_r_heap_mib <- row$elapsed_seconds <- NA_real_
      row$error <- paste("Worker exit", status,
                        paste(tail(readLines(log_path, warn = FALSE), 5L), collapse = " "))
    } else row <- readRDS(result_path)
    results[[i]] <- row
    utils::write.csv(do.call(rbind, results), output, row.names = FALSE)
    cat(sprintf("[%d/%d] %s samples=%d iterations=%d time=%d: %s; peak RSS=%s MiB\n",
      i, nrow(grid), row$operation, row$samples, row$iterations, row$time, row$status,
      format(round(row$peak_rss_mib, 1))))
    if (row$status != "ok") cat("  ", row$error, "\n")
  }
  cat("Saved:", output, "\n")
  if (any(vapply(results, function(x) x$status != "ok", logical(1))))
    stop("Some profiles failed; see the CSV error column.", call. = FALSE)
}
if (sys.nframe() == 0L) main()
