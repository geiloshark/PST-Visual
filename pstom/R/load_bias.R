#' @title Load bias 
#' @aliases load_biases
#' @description Load bias into \code{\link{om}} class object for stochastic projection.
#' @param object \code{om} class object
#' @param value Named list containing multiplicative biases for
#' \code{numbers}, \code{harvest_rate}, \code{capture}, or \code{rmax}.
#' Unrecognised names are ignored with a warning.
#' @return The updated \code{om} object.
#' @param ... arguments for the generic function definition
#' @include om-class.R
#' @export
#{{{
setGeneric("load_bias", function(object, value, ...) standardGeneric("load_bias"))
#' @rdname load_bias
setMethod("load_bias", signature = c("om", "list"), function(object, value) {
    
    # assign
    for (i in names(object@settings$bias)) {
        if (i %in% names(value)) {
            object@settings$bias[[i]] <- value[[i]]
        }
    }
    
    # don't assign
    for (i in names(value)) {
        if (!(i %in% names(object@settings$bias))) {
            warning("'", i, "' ignored")    
        }
    }
    
    # return
    return(object)
})
#}}}


