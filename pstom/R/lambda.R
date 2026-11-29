#' @title Extract growth rate
#' @description Extracts \eqn{lambda} from an \code{om} object.
#' @param object \code{om} class object
#' @param log logical value indication whether \eqn{r = \log(\lambda)} should be returned.
#' @param ... (not used)
#' @return A \code{distribution} object containing 100,000 simulated growth
#' rates: \eqn{r} with a fitted normal distribution when \code{log = TRUE},
#' or \eqn{\lambda = \exp(r)} with a fitted lognormal distribution otherwise.
#' If \code{r} is unavailable, prints a console notification.
#' @export
#' @include om-class.R distribution-class.R sample.distribution.R
#' @importFrom methods is
#' @importFrom cli cli_alert_danger
#{{{ shape()
# wrapper for execution of population
# dynamics function
setGeneric("lambda", function(object, ...) standardGeneric("lambda"))
#' @rdname lambda
setMethod("lambda", signature = c(object = "om"), function(object, log = FALSE) {
  
    if (is(object@pars$r, "distribution")) {
    
        x <- sample(object@pars$r, size = 1e5)
        x <- distribution(values = x,      density = "normal",    name = "r")
        
        if (log) {
          return(x)
        } else {
          y <- distribution(values = exp(x), density = "lognormal", name = "lambda")
          return(y) 
        }
        
    } else {
        
        cli_alert_danger("'@pars' does not contain 'r'")
    }
})
