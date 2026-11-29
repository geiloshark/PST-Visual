#' @rdname distribution-class
#' @param values Numeric values to store. If \code{density} is supplied and
#' \code{pars} is missing, distribution-specific fitting estimates parameters;
#' the fitting method depends on the distribution.
#' @param pars vector of length two containing parameters for the parametric distribution specified by the \code{density} argument. If \code{pars} are provided but no \code{density} then this generates a warning.
#' @param density Character string identifying \code{unspecified},
#' \code{beta}, \code{int-uniform}, \code{uniform}, \code{normal},
#' \code{zt-normal} (normal truncated below at zero), \code{lognormal},
#' \code{logitnormal}, or \code{gamma}.
#' @param ... optional \code{name} or \code{iter} arguments
#' @section Distribution parameters:
#' \code{pars} contains lower and upper limits for uniform distributions;
#' shape1 and shape2 for beta; mean and standard deviation for normal
#' and zero-truncated normal; meanlog and sdlog for lognormal; logit-scale
#' mean and standard deviation for logitnormal; or shape and scale for gamma.
#' @examples
#' # create object containing
#' # vector of values
#' iter <- 1e3
#' cv <- 0.2
#' sd <- sqrt(log(1 + cv^2))
#' mu <- log(1) - sd^2/2
#' x <- rlnorm(iter, mu, sd)
#' y <- distribution(values = x, density = "lognormal")
#' 
#' # show
#' y
#' 
#' # summarise
#' summary(y)
#' 
#' # when values are provided
#' # then sampling is non-parametric
#' all(sample(y, size = length(y)) %in% x)
#'  
#' # create object
#' # without values
#' z <- distribution(pars = c(mu, sd), density = "lognormal")
#'
#' # with no values the
#' # sampling is parametric
#' all(sample(z, size = length(y)) %in% x)
#'
#' # plotting will show histogram
#' # if values are present
#' plot(y)
#' 
#' # object otherwise behaves
#' # like a numeric vector
#' # e.g.:
#' length(y)
#' mean(y)
#' y[1:10] <- 3
#' y 
#'
#' # removing values from
#' # object can be used to
#' # invoke parametric sampling
#' y[] <- numeric(0)
#' y
#' 
#' # if values are provided but no density
#' # then sampling is always non-parametric
#' z <- distribution(values = 0:10, density = "unspecified")
#' sample(z, size = 3)
#' 
#' # if pars are provided but no density
#' # then no values can be simulated
#' z <- distribution(pars = c(mu, sd))
#' z
#' try(sample(z, size = 3))
#'  
#' @include distribution-class.R sample.distribution.R
#' @importFrom methods new
#' @export
distribution <- function(values = NA_real_, pars = c(NA_real_, NA_real_), density = "unspecified", ...) new("distribution", values = values, pars = pars, density = density, ...)



