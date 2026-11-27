# Standalone handler regression check; no Shiny or RTMB runtime required.
# Run: Rscript shiny-app/tests/initialise-upload.R
args <- commandArgs(FALSE)
script <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
root <- normalizePath(file.path(dirname(script), ".."))
app <- parse(file.path(root, "app.R"))
find_upload <- function(x) {
  if (missing(x)) return(NULL)
  if (!is.recursive(x)) return(NULL)
  if (is.call(x) && identical(x[[1]], as.name("if")) &&
      identical(x[[2]], quote(!is.null(input$om_upload)))) return(x[[3]])
  for (child in as.list(x)) {
    found <- find_upload(child)
    if (!is.null(found)) return(found)
  }
  NULL
}
handler <- find_upload(app)
stopifnot(!is.null(handler))
methods::setClass("distribution", slots = c(value = "numeric"))
methods::setClass("om", slots = c(
  shape = "numeric", pars = "list", samples = "integer"
))
for (target in c(NA_real_, 0.6)) {
  env <- new.env(parent = globalenv())
  calls <- character()
  record <- function(name) calls <<- c(calls, name)
  env$input <- list(
    om_upload = list(datapath = "fixture.rds"), om_shape_eq_time = 100,
    om_samples = 3, om_target = target
  )
  for (p in c("s", "l", "b", "m", "o", "v", "K")) {
    env$input[[paste0("par_", p, "_p1")]] <- 2
    env$input[[paste0("par_", p, "_p2")]] <- NA_real_
    env$input[[paste0("par_", p, "_dens")]] <- "unspecified"
  }
  env$rv <- new.env()
  env$session <- NULL
  env$readRDS <- function(path)
    methods::new("om", shape = 1, samples = 1L, pars = list())
  env[["samples<-"]] <- function(object, value) {
    record("samples")
    object@samples <- value
    object
  }
  # Use the actual Pars-input conversion helper, with distribution mocked.
  env$distribution <- function(value, density, name)
    methods::new("distribution", value = as.numeric(value))
  helper <- Filter(function(x) is.call(x) &&
    identical(x[[1]], as.name("<-")) &&
    identical(x[[2]], as.name(".build_dist")), as.list(app))
  eval(helper[[1]], env)
  env$load_pars <- function(object, pars) {
    record("load_pars")
    stopifnot(object@samples == 3L, length(pars) == 7L,
              pars$s@value == 2)
    object@pars <- pars
    object
  }
  env$load_rmax <- function(object) {
    record("load_rmax")
    object
  }
  env$shape <- function(object, ...) {
    record("shape")
    object@shape <- 1.5
    object
  }
  env$updateNumericInput <- function(session, inputId, value)
    stopifnot(inputId == "om_shape", value == 1.5)
  env$rp <- function(object, ...) { record("rp"); object }
  env$values <- function(object, ...) {
    record("values")
    data.frame(sample = 1:3, s = 2)
  }
  env$targets <- function(object) {
    record("targets")
    setNames(rep(list(data.frame(sample = 1:3, value = 0.5)), 3),
             c("captures", "depletion", "harvest_rate"))
  }
  result <- eval(handler, env)
  expected <- c("samples", "load_pars", "load_rmax",
                if (!is.na(target)) "shape", "rp", "values", "targets")
  stopifnot(identical(calls, expected), result$ok,
            nrow(result$combined_df) == 3L,
            grepl("rmax.*reference points estimated", result$log))
  # A failed rmax calculation must stop before downstream estimates or success.
  calls <- character()
  env$load_rmax <- function(object) stop("rmax failed")
  failure <- tryCatch(eval(handler, env), error = identity)
  stopifnot(inherits(failure, "error"),
            identical(calls, c("samples", "load_pars")))
}
cat("Passed upload initialisation order, edited Pars, merged table, and failure checks\n")
