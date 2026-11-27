# Standalone: Rscript pstom/tests/dot-pdyn-memory.R
# Optional equivalence check against the original source:
# PSTOM_DOT_PDYN_REFERENCE=/path/to/original.R Rscript pstom/tests/dot-pdyn-memory.R
# AD() is an identity here: this checks numerical recurrences, not RTMB tapes.
args <- commandArgs(FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
if (!is.na(script) && file.exists(script)) {
root <- normalizePath(file.path(dirname(script), ".."))
load_helpers <- function(path) {
  env <- new.env(parent = globalenv())
  env$AD <- identity
  sys.source(path, envir = env)
  env
}
current <- load_helpers(file.path(root, "R", "dot-pdyn.R"))
reference_path <- Sys.getenv("PSTOM_DOT_PDYN_REFERENCE")
reference <- if (nzchar(reference_path)) load_helpers(reference_path) else NULL
equivalent <- function(x, y) {
  stopifnot(isTRUE(all.equal(x, y, tolerance = 1e-12, check.attributes = TRUE)))
}
checks <- 0L
for (nages in c(6L, 15L)) {
  for (ntime in c(12L, 40L)) {
    for (h in c(0.005, 0.04)) {
      dims <- list2env(list(NAGES = nages, NTIME = ntime, SITER = 3L))
      survival <- 0.82 + 0.01 * sin(seq_len(ntime))
      errors <- 1 + 0.02 * cos(seq_len(ntime))
      input <- list(
        h = h, shape = 2, survivorship = survival, multiplier = 0.7,
        fecundity = 0.9, epsilon = errors, maturity = 1L,
        selectivity = 1L, lambda = exp(0.08), env = dims
      )
      for (name in c(".pdyn", ".pdyn2", ".pdyn_proj", ".pdyn2_proj")) {
        result <- do.call(current[[name]], input)
        stopifnot(identical(dim(result), c(nages, ntime)),
                  all(is.finite(result)))
        if (!is.null(reference)) equivalent(result, do.call(reference[[name]], input))
        constant <- input
        constant$survivorship <- 0.82
        scalar_result <- do.call(current[[name]], constant)
        if (!is.null(reference)) {
          equivalent(scalar_result, do.call(reference[[name]], constant))
        }
        checks <- checks + 1L
      }
      input$survivorship <- rbind(survival, survival * 0.99, survival * 1.01)
      input$epsilon <- rbind(errors, errors * 0.99, errors * 1.01)
      for (name in c(".ff", ".ff2")) {
        result <- do.call(current[[name]], input)
        stopifnot(all(is.finite(unlist(result))), length(result$numbers) == nages)
        if (!is.null(reference)) equivalent(result, do.call(reference[[name]], input))
        checks <- checks + 1L
      }
    }
  }
}

# Streamed summaries must retain the original mean-of-ratios vs ratio-of-sums
# distinction. Use deliberately different process-error trajectories.
dims <- list2env(list(NAGES = 6L, NTIME = 20L, SITER = 3L))
input <- list(h = 0.03, shape = 2, survivorship = matrix(0.82, 3, 20),
              multiplier = 0.7, fecundity = 0.9,
              epsilon = rbind(rep(0.8, 20), rep(1, 20), rep(1.2, 20)),
              maturity = 1L, selectivity = 1L, lambda = exp(0.08), env = dims)
streamed <- do.call(current$.ff2, input)
if (!is.null(reference)) equivalent(streamed, do.call(reference$.ff2, input))

# Singleton iteration and two-age cases must not lose matrix dimensions.
for (nages in c(2L, 6L)) {
  input$env <- list2env(list(NAGES = nages, NTIME = 20L, SITER = 1L))
  input$maturity <- 0L
  input$survivorship <- input$survivorship[1, , drop = FALSE]
  input$epsilon <- input$epsilon[1, , drop = FALSE]
  a <- do.call(current$.ff, input)
  b <- do.call(current$.ff2, input)
  equivalent(a[names(a) != "production"], b[names(b) != "production"])
  trajectory_input <- input
  trajectory_input$survivorship <- as.vector(input$survivorship)
  trajectory_input$epsilon <- as.vector(input$epsilon)
  trajectory <- do.call(current$.pdyn2_proj, trajectory_input)
  recent <- ceiling((2 / 3) * 20):20
  # .ff uses mean yearly ratios; .ff2 uses ratios of time-sums per iteration.
  equivalent(b$production,
             sum(trajectory[1, recent]) /
             sum(trajectory[-1, recent, drop = FALSE]))
}
cat("Passed", checks, "helper cases, unequal-iteration summaries, and singleton checks",
    if (!is.null(reference)) "with original-source comparisons" else "", "\n")
} else {
  message("Standalone source-level check; run with Rscript pstom/tests/dot-pdyn-memory.R")
}
