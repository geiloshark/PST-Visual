#' @title Extract or sample life-history values
#' @description Retrieve stored projection inputs, or generate the same
#' per-sample life-history and equilibrium-rate values without a projection.
#' @note Stored projection values are returned unchanged when present. Otherwise,
#' life-history parameters are sampled using the object's per-sample seeds and
#' the same equilibrium-rate calculations as \code{pdyn()}, without running a
#' projection, simulating process error, or estimating initial depletion.
#' @param stochastic,iterations Accepted for compatibility with callers; these
#' do not affect life-history sampling because no process error is simulated.
#' @param use_rmax Whether to use rmax for derived birth rates (default TRUE).
#' @param object \code{om} class object
#' @param ... arguments for the generic function definition
#' @return A tibble with one row per life-history sample and columns
#' \code{sample}, \code{rmax}, \code{r}, \code{shape}, \code{s}, \code{l},
#' \code{b}, \code{beq}, \code{bstar}, \code{m}, \code{o}, \code{v}, and
#' \code{K}. Infeasible birth-rate samples produce a warning and missing values.
#' The supplied object is not modified.
#' @export
#' @importFrom tibble as_tibble
#' @include pdyn.R
#{{{ values()
setGeneric("values", function(object, ...) standardGeneric("values"))
#' @rdname values
setMethod("values", signature = "om", function(object, stochastic, iterations, use_rmax = TRUE) {
    
    if (all(unlist(lapply(lapply(object@values, is.na), all)))) {
        if (!is.logical(use_rmax) || length(use_rmax) != 1L || is.na(use_rmax))
            stop("'use_rmax' must be TRUE or FALSE.")
        if (length(object@ages) < 2L || anyNA(object@ages))
            stop("Life-history values require an age-structured object.")
        for (a in names(object@pars)) {
            if (isTRUE(is.na(object@pars[[a]])))
                stop("'", a, "' is missing from 'object@pars'")
        }
        if (length(object@seeds) < object@samples)
            stop("Not enough per-sample seeds in object.")
        fields <- c("rmax", "r", "shape", "s", "l", "b", "beq", "bstar", "m", "o", "v", "K")
        object@values[fields] <- lapply(fields, function(x) rep(NA_real_, object@samples))
        for (i in seq_len(object@samples)) {
            set.seed(object@seeds[i])
            pars_sample <- .sample_pars(object)
            S <- c(pars_sample$s * pars_sample$l, rep(pars_sample$s, length(object@ages) - 1L))
            r <- ifelse(use_rmax, pars_sample$rmax, pars_sample$r)
            rates <- .equilibrium_rates(S, as.integer(pars_sample$m), exp(r))
            if (rates$bstar < rates$beq) {
                warning("'b_max < b_eq' for 'sample = ", i, "'")
                next
            }
            for (field in setdiff(fields, c("shape", "beq", "bstar")))
                object@values[[field]][i] <- pars_sample[[field]]
            object@values$shape[i] <- object@shape[i]
            object@values$beq[i] <- rates$beq
            object@values$bstar[i] <- rates$bstar
        }
        values <- object
    } else {
        values <- object
    }
    
	return(as_tibble(data.frame(sample = 1:object@samples, values@values)))
})

