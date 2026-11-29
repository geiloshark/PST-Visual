#' @title Load quantiles
#' @aliases load_quantile
#' @description Load the numbers quantile setting into an \code{\link{om}}
#' object for stochastic projection.
#' @param object \code{om} class object
#' @param value Named list containing \code{numbers}, a numeric vector of
#' length one or two. A single value is stored with an \code{NA} second
#' element. Unrecognised names are ignored with a warning.
#' @return The updated \code{om} object.
#' @param ... arguments for the generic function definition
#' @include om-class.R
#' @export
#{{{
setGeneric("load_quantiles", function(object, value, ...) standardGeneric("load_quantiles"))
#' @rdname load_quantiles
setMethod("load_quantiles", signature = c("om", "list"), function(object, value) {
    
    # assign
    for (i in names(object@settings$qn)) {
        if (i %in% names(value)) {
            if (length(value[[i]]) == 2) {
                object@settings$qn[[i]] <- value[[i]]
            } else {
                if (length(value[[i]]) == 1) {
                object@settings$qn[[i]] <- c(value[[i]], NA_real_)
                } else {
                    stop("'length(value)' must be '1' or '2'")    
                }
            }
        }
    }
    
    # don't assign
    for (i in names(value)) {
        if (!(i %in% names(object@settings$qn))) {
            warning("'", i, "' ignored")    
        }
    }
    
    # return
    return(object)
})
#}}}


