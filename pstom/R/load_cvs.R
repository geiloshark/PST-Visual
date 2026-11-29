#' @title Load coefficients of variation 
#' @aliases load_cv
#' @description Load coefficients of variation into \code{\link{om}} class object for stochastic projection and (optionally) reference point estimation.
#' @param object \code{om} class object
#' @param value Named list containing coefficients of variation for
#' \code{survivorship}, \code{birth}, \code{numbers}, \code{harvest_rate},
#' \code{capture}, or \code{rmax}. Unrecognised names are ignored with a warning.
#' @return The updated \code{om} object.
#' @param ... arguments for the generic function definition
#' @include om-class.R
#' @export
#{{{
setGeneric("load_cvs", function(object, value, ...) standardGeneric("load_cvs"))
#' @rdname load_cvs
setMethod("load_cvs", signature = c("om", "list"), function(object, value) {
    
	# assign
    for (i in names(object@settings$cv)) {
        if (i %in% names(value)) {
            object@settings$cv[[i]] <- value[[i]]
        }
    }
    
    # don't assign
    for (i in names(value)) {
        if (!(i %in% names(object@settings$cv))) {
            warning("'", i, "' ignored")    
        }
    }
    
    # return
    return(object)
})
#}}}


