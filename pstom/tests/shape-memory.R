# Standalone lifecycle check: Rscript pstom/tests/shape-memory.R
# RTMB is mocked to check tape replacement and input dimensions. This is NOT
# a substitute for comparing numerical estimates with the real RTMB backend.
args <- commandArgs(FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
if (!is.na(script) && file.exists(script)) {
root <- normalizePath(file.path(dirname(script), ".."))

methods::setClass(
  "ShapeMemoryTestOM",
  slots = c(ages = "integer", samples = "integer", shape = "numeric",
            pars = "list", settings = "list", targets = "list",
            seeds = "integer")
)

`$.mock_newton` <- function(x, name) {
  stopifnot(name == "force.update")
  function() invisible(NULL)
}

env <- new.env(parent = globalenv())
env$setGeneric <- function(...) invisible(NULL)
env$setMethod <- function(f, signature, definition) {
  if (f == "shape" && "depletion" %in% names(signature)) {
    env$estimate <- definition
  }
}
env$.check_rp <- function(object, ...) object
env$get_dim <- function(object, ref_points, env) {
  list2env(
    list(NITER = object@samples, SITER = object@settings$ref_points$iterations,
         NTIME = 10L, NAGES = length(object@ages),
         STOCHASTIC = object@settings$ref_points$stochastic), envir = env
  )
}
env$get_seeds <- function(object, env) assign("rng_seed", object@seeds, envir = env)
env$sample <- function(x, n) x[1]
env$cli_progress_step <- env$cli_progress_update <- function(...) invisible(NULL)
env$.logit <- qlogis
env$.ilogit <- plogis
env$gc <- function(verbose) {
  # Every explicit collection must happen after ALL tape roots were dropped.
  scope <- parent.frame()
  stopifnot(!any(vapply(c("h1", "h2", "i1", "i2"), exists, logical(1),
                       envir = scope, inherits = FALSE)))
  env$collections <- env$collections + 1L
  invisible(NULL)
}
env$MakeTape <- function(objective, parameters) {
  scope <- parent.frame()
  name <- deparse(substitute(objective))
  expected_rows <- if (name %in% c("obj1", "obj2")) 1L else scope$SITER
  stopifnot(nrow(scope$s) == expected_rows, nrow(scope$e) == expected_rows)
  # Replacements must not be constructed while previous tape roots remain.
  if (name %in% c("obj1", "obj3")) {
    stopifnot(!any(vapply(c("h1", "h2", "i1", "i2"), exists, logical(1),
                         envir = scope, inherits = FALSE)))
  }
  env$compilations <- env$compilations + 1L
  answer <- if (name %in% c("obj1", "obj3")) qlogis(0.1) else log(1.2)
  list(newton = function(index) {
    fn <- function(x) answer
    class(fn) <- "mock_newton"
    fn
  })
}
for (file in c("dot-survivorship.R", "dot-epsilon.R", "shape.R")) {
  sys.source(file.path(root, "R", file), envir = env)
}

for (stochastic in c(FALSE, TRUE)) {
  for (safe in c(FALSE, TRUE)) {
    for (samples in c(1L, 3L)) {
      env$compilations <- env$collections <- 0L
      object <- methods::new(
        "ShapeMemoryTestOM", ages = 0:5, samples = samples,
        shape = rep(1, samples), seeds = seq_len(samples),
        pars = list(m = 1, rmax = 0.08, s = 0.8, l = 0.8, v = 1, b = 0.9),
        settings = list(ref_points = list(stochastic = stochastic, iterations = 4L),
                        cv = list(survivorship = 0.05, birth = 0.05))
      )
      result <- env$estimate(object, 0.6, stochastic = stochastic, time = 10,
                             iterations = 4L, safe = safe)
      stopifnot(isTRUE(all.equal(result@shape, rep(1.2, samples))),
                isTRUE(all.equal(result@targets$harvest_rate, rep(0.1, samples))))
      rounds <- if (safe) samples else 1L
      stopifnot(
        env$compilations == 2L * rounds * (1L + as.integer(stochastic)),
        env$collections == rounds * (1L + as.integer(stochastic))
      )
    }
  }
}
cat("Passed 8 shape tape-lifecycle and deterministic-bootstrap scenarios\n")
} else {
  message("Standalone source-level check; run with Rscript pstom/tests/shape-memory.R")
}
