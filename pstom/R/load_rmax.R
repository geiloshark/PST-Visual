#' @title Load maximum intrinsic growth parameter
#' 
#' @description Load \eqn{r_{max}} into the \code{pars} slot of an \code{\link{om}} class object.
#' @details A normal distribution is relabelled as zero-truncated normal
#' for parametric sampling, reflecting the assumption \eqn{r_{max} > 0}.
#' This does not remove non-positive empirical values already stored in the
#' distribution; sampling stored values remains non-parametric.
#' @param object \code{om} class object.
#' @param value A \code{distribution} object. If omitted, the existing
#' \code{object@pars$r} distribution is copied; this does not perform a new
#' life-history fit. Run \code{\link{load_pars}} first to estimate \code{r}.
#' @return The updated \code{om} object with \code{rmax} assigned. Normal
#' distributions are relabelled \code{zt-normal}; stored empirical values,
#' if any, are retained.
#' @param ... arguments for the generic function definition.
#' @include om-class.R distribution-class.R sample.distribution.R
#' @importFrom cli cli_alert_danger
#' @export
#{{{ load rmax into om object
setGeneric("load_rmax", function(object, value, ...) standardGeneric("load_rmax"))
#{{ distribution object
#' @rdname load_rmax
setMethod("load_rmax", signature = c("om", "distribution"), function(object, value) {

    # checks
    if (value@density != "unspecified") {
        if (value@density != "normal" & value@density != "zt-normal") {
            cli_alert_danger("input distribution is not 'normal' or 'zt-normal'")
        } else {
            value@density <- "zt-normal"
        }
    }
    
    # assign zt-density distribution
    object@pars$rmax      <- value
    object@pars$rmax@name <- "max. intrinsic growth rate"
    
    # return    
    return(object)
})
#' @rdname load_rmax
setMethod("load_rmax", signature = c("om", "missing"), function(object, value) {
    
    # use 'r' by default
    value <- object@pars$r 

    # return    
    return(load_rmax(object, value))
})
