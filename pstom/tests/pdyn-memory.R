# Standalone regression check: Rscript pstom/tests/pdyn-memory.R
# Tests the production pdyn body with a minimal S4 fixture and real process
# error helpers, without requiring RTMB or installing the whole package.
# Optionally set PSTOM_PDYN_REFERENCE to a pre-change pdyn.R for equivalence.

args <- commandArgs(FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
if (!is.na(script) && file.exists(script)) {
root <- normalizePath(file.path(dirname(script), ".."))

methods::setClass(
  "MemoryTestOM", contains = "array",
  slots = c(
    ages = "integer", samples = "integer", time = "numeric",
    shape = "numeric", settings = "list", pars = "list", values = "list",
    harvest_rate = "function", pst = "list", targets = "list",
    diagnostics = "list", objectives = "list", seeds = "integer"
  )
)

load_projection <- function(path) {
  env <- new.env(parent = globalenv())
  env$setGeneric <- function(...) invisible(NULL)
  env$setMethod <- function(f, signature, definition) env$project <- definition
  env$.check_pdyn <- function(object, ...) object
  env$cli_progress_step <- env$cli_progress_update <- function(...) invisible(NULL)
  env$glue <- function(...) ""
  # Each fixture parameter is a fixed distribution; avoid base sample()'s
  # special interpretation of length-one integer values such as K and m.
  env$sample <- function(x, size) x[1]
  # Isolate the reset source's explicit namespace dependency in this fixture.
  # Production om::sample calls are left unchanged.
  env[["::"]] <- function(package, name) {
    stopifnot(identical(substitute(package), quote(om)),
              identical(substitute(name), quote(sample)))
    env$sample
  }
  for (file in c("dot-get_dim.R", "dot-get_seeds.R", "dot-get_shape.R",
                 "dot-survivorship.R", "dot-epsilon.R")) {
    sys.source(file.path(root, "R", file), envir = env)
  }
  env$.get_dim.MemoryTestOM <- env$.get_dim.om
  env$.get_seeds.MemoryTestOM <- env$.get_seeds.om
  env$.get_shape.MemoryTestOM <- env$.get_shape.om
  sys.source(path, envir = env)
  env$project
}

fixture <- function(samples, iterations, stochastic) {
  methods::new(
    "MemoryTestOM", .Data = array(numeric(), dim = 0L),
    ages = 0:5, samples = as.integer(samples), time = as.numeric(0:7),
    shape = rep(1, samples), seeds = as.integer(seq_len(samples)),
    pars = list(r = 0.06, rmax = 0.08, s = 0.8, l = 0.8, b = 0.9,
                m = 1, o = 1, v = 1, K = 100),
    settings = list(
      projection = list(iterations = iterations, stochastic = stochastic),
      cv = list(survivorship = 0.05, birth = 0.05, numbers = 0,
                harvest_rate = 0, capture = 0, rmax = 0),
      qn = list(numbers = c(0, NA_real_)),
      bias = list(numbers = 1, harvest_rate = 1, capture = 1, rmax = 1)
    ),
    harvest_rate = function(object, numbers, selectivity, pst, i) 0.01,
    pst = list(phi = 1),
    targets = list(captures = rep(1, samples), depletion = rep(0.5, samples),
                   harvest_rate = rep(0.05, samples))
  )
}

project <- load_projection(Sys.getenv("PSTOM_PDYN_SOURCE",
                                     file.path(root, "R", "pdyn.R")))
reference_path <- Sys.getenv("PSTOM_PDYN_REFERENCE")
reference <- if (nzchar(reference_path)) load_projection(reference_path) else NULL

for (samples in c(1L, 3L)) {
  for (iterations in c(1L, 4L)) {
    for (stochastic in c(FALSE, TRUE)) {
      input <- fixture(samples, iterations, stochastic)
      result <- project(input, stochastic, iterations, 8)
      stopifnot(
        identical(dim(result@.Data), c(samples, iterations, 8L)),
        all(is.finite(result@.Data)),
        identical(get("object", envir = environment(result@harvest_rate))@targets,
                  result@targets)
      )
      # Depletion is the returned ages 1+ total relative to initial K.
      stopifnot(isTRUE(all.equal(
        result@diagnostics$depletion, result@.Data / 100, tolerance = 1e-12
      )))
      if (!is.null(reference)) {
        old <- reference(input, stochastic, iterations, 8)
        for (slot in c(".Data", "diagnostics", "pst", "values", "objectives")) {
          stopifnot(isTRUE(all.equal(
            methods::slot(result, slot), methods::slot(old, slot),
            tolerance = 1e-12
          )))
        }
      }
    }
  }
}

# The default harvest function relies on the projection environment after
# return. Exercise that dependency instead of asserting environment removal.
harvest_env <- new.env(parent = globalenv())
sys.source(file.path(root, "R", "om.R"), envir = harvest_env)
input <- fixture(3L, 4L, FALSE)
input@harvest_rate <- eval(formals(harvest_env$om)$harvest_function,
                          envir = harvest_env)
input@targets$harvest_rate <- c(0.005, 0.01, 0.015)
result <- project(input, FALSE, 4L, 8)
if (!is.null(reference)) {
  old <- reference(input, FALSE, 4L, 8)
  for (slot in c(".Data", "diagnostics", "pst", "values", "objectives")) {
    stopifnot(isTRUE(all.equal(
      methods::slot(result, slot), methods::slot(old, slot), tolerance = 1e-12
    )))
  }
}
for (i in seq_len(input@samples)) {
  stopifnot(
    identical(result@harvest_rate(result, numbers = rep(1, 6), selectivity = rep(1, 6),
                                 pst = 1, i = i),
              input@targets$harvest_rate[i])
  )
}

# Compare only allocation sizes; never allocate the illustrative large array.
ages <- 21
old_bytes <- 8 * 1000 * 1000 * ages * 101
new_bytes <- old_bytes / ages
cat("Passed 8 dimension/seed scenarios and the default harvest-function regression",
    if (!is.null(reference)) "including pre-change result equivalence" else "",
    "\n")
cat(sprintf("Main numbers array: %.2f GiB -> %.2f GiB at 21 ages\n",
            old_bytes / 1024^3, new_bytes / 1024^3))
} else {
  message("Standalone source-level check; run with Rscript pstom/tests/pdyn-memory.R")
}
