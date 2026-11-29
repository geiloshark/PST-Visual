#' @rdname om-class
#' @param ages Required maximum age, or an integer vector of ages starting at zero.
#' @param time Required number of stored times (a scalar \code{T} becomes
#' \code{0:(T - 1)}), or an explicit vector of times.
#' @param harvest_function Harvest rate function with arguments
#' \code{object}, \code{numbers}, \code{selectivity}, \code{pst}, and \code{i}.
#' The default uses the sample-specific target harvest rate, or zero if unset.
#' @param ... Initialisation arguments. \code{samples} must be supplied
#' explicitly. Optional \code{shape} and \code{phi} default to 1.
#' @examples
#' model <- om(ages = 0:20, time = 50, samples = 1)
#' samples(model)
#' settings(model)
#' @include om-class.R
#' @importFrom methods new
#{{{
# constructor
#' @export
om <- function(ages, time, harvest_function = function(object, numbers, selectivity, pst, i) {
			# return target harvest rate
			ifelse(all(is.na(object@targets$harvest_rate)), 0, object@targets$harvest_rate[i])
		}, ...) new('om', ages, time, harvest_function = harvest_function, ...)
#}}}
