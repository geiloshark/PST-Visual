#' @title Access operating-model inputs and outputs
#' @aliases targets diagnostics pst objectives pars numbers settings
#' @description Access parameter distributions, settings, reference points and
#' projection outputs stored in an \code{\link{om}} object.
#' @param object \code{\link{om}} class object. 
#' @param ... arguments for the generic function definition
#' @param raw For \code{numbers}, \code{diagnostics}, \code{pst}, and
#' \code{objectives}, return arrays rather than long tables (default FALSE).
#' @param samples,iterations Optional positive integer positions to select
#' before expanding an array. \code{objectives} has no iteration axis.
#' @param time Optional stored time values to select, in stored time order.
#' @note Filters preserve singleton dimensions. For example,
#' \code{numbers(object, raw = TRUE, samples = 1, time = c(0, 10))}.
#' Without filters and with \code{raw = FALSE}, existing table formats are retained.
#' Time filters use stored values, not positions. Captures and harvest rates
#' have one fewer stored time than depletion. Invalid filters raise an error.
#' @return \code{targets()} returns a named list of sample/value tibbles;
#' \code{pars()} returns a named list of parameter distributions; and
#' \code{settings()} returns a named list of data frames.
#' \code{numbers()} and \code{pst()} return tibbles with sample, iteration,
#' time and value columns, or arrays when \code{raw = TRUE}.
#' \code{diagnostics()} returns a named list of these tables or arrays.
#' \code{objectives()} returns a named list of sample/time/value tables or
#' two-dimensional arrays. Unpopulated slots produce a console notification;
#' a populated output is required for extraction.
#' @importFrom cli cli_alert_danger cli_alert_warning
#' @importFrom dplyr bind_rows
#' @include om-class.R dot-get_dim.R array2dfr.R
#' @examples
#' 
#' # Construct an object and inspect its default inputs.
#' om_object <- om(ages = 0:1, time = 1, samples = 3)
#' samples(om_object)
#' settings(om_object)
#' 
#' # Parameter distributions already present in the object:
#' pars(om_object)
#' 
#{{{
#' @export
setGeneric("targets", function(object, ...) standardGeneric("targets"))
# accessor function
#' @rdname targets
setMethod("targets", signature = c("om"), function(object) {
    
    .get_dim(object, env = environment())
    NITER <- get("NITER")
    
    if (all(is.na(unlist(object@targets)))) {
        cli_alert_danger("'<object>@targets' is empty - run 'shape()' and 'rp()'")
    } else {
        if (all(is.na(object@targets$harvest_rate))) {
            cli_alert_danger("'<object>@targets' is not valid - re-run 'shape()' and 'rp()'")
        } else {
            if (all(is.na(object@targets$captures)) | all(is.na(object@targets$depletion))) {
                cli_alert_warning("some '<object>@targets' are empty - run 'rp()'")
            }
            lapply(object@targets, function(x) { y <- data.frame(sample = 1:NITER, value = x);  as_tibble(y) })  
        }
    }
})
#}}}
#{{{
#' @export
#' @rdname targets
setGeneric("diagnostics", function(object, ...) standardGeneric("diagnostics"))
# accessor function
#' @rdname targets
setMethod("diagnostics", signature = c("om"), function(object, raw = FALSE, samples = NULL, iterations = NULL, time = NULL) {
    tryCatch(lapply(object@diagnostics, function(x) .extract_array(x,
        axes = list(sample = seq_len(dim(x)[1]), iteration = seq_len(dim(x)[2]), time = object@time),
        raw = raw, samples = samples, iterations = iterations, time = time)),
        error = function(e) {
            if (inherits(e, "om_filter_error")) stop(e)
            cli_alert_danger("'<object>@diagnostics' is empty - run 'pdyn()'")
        })
})
#}}}
#{{{
#' @export
#' @rdname targets
setGeneric("pst", function(object, ...) standardGeneric("pst"))
# accessor function
#' @rdname targets
setMethod("pst", signature = c("om"), function(object, raw = FALSE, samples = NULL, iterations = NULL, time = NULL) {
    NITER <- object@samples
    SITER <- dim(object@pst$value)[2L]
    tryCatch(.extract_array(object@pst$value, axes = list(sample = 1:NITER, iteration = 1:SITER, time = object@time),
        raw = raw, samples = samples, iterations = iterations, time = time),
        error = function(e) {
            if (inherits(e, "om_filter_error")) stop(e)
            cli_alert_danger("'<object>@pst' is empty - run 'pdyn()'")
        })
})
#}}}

#{{{
#' @export
#' @rdname targets
setGeneric("objectives", function(object, ...) standardGeneric("objectives"))
# accessor function
#' @rdname targets
setMethod("objectives", signature = c("om"), function(object, raw = FALSE, samples = NULL, time = NULL) {
    NITER <- object@samples
    tryCatch(lapply(object@objectives, function(x) .extract_array(x,
        axes = list(sample = 1:NITER, time = object@time),
        raw = raw, samples = samples, time = time)),
        error = function(e) {
            if (inherits(e, "om_filter_error")) stop(e)
            cli_alert_danger("'<object>@objectives' is empty - run 'pdyn()'")
        })
})
#}}}

#{{{
#' @export
#' @rdname targets
setGeneric("pars", function(object, ...) standardGeneric("pars"))
# accessor function
#' @rdname targets
setMethod("pars", signature = c("om"), function(object) {
    loc <- unlist(lapply(object@pars, function(x) is(x, 'distribution')))
    if (sum(loc) > 0) object@pars[loc] else cli_alert_danger("'<object>@pars' is empty")
})
#}}}
#{{{
#' @export
#' @rdname targets
setGeneric("settings", function(object, ...) standardGeneric("settings"))
# accessor function
#' @rdname targets
setMethod("settings", signature = c("om"), function(object) {
    lapply(lapply(object@settings, bind_rows), data.frame)
})
#}}}
#{{{
#' @export
#' @rdname targets
setGeneric("numbers", function(object, ...) standardGeneric("numbers"))
# accessor function
#' @rdname targets
setMethod("numbers", signature = c("om"), function(object, raw = FALSE, samples = NULL, iterations = NULL, time = NULL) {
    NITER <- object@samples
    SITER <- dim(object@.Data)[2L]
	
    tryCatch(.extract_array(object@.Data, axes = list(sample = 1:NITER, iteration = 1:SITER, time = object@time),
        raw = raw, samples = samples, iterations = iterations, time = time),
        error = function(e) {
            if (inherits(e, "om_filter_error")) stop(e)
            cli_alert_danger("'<object>@.Data' is empty - run 'pdyn()'")
        })
})
#}}}

