#' @title Load or update parameters
#' @aliases update_pars 
#' @description Load or update parameters in \code{\link{om}} class object. Each parameter should be provided as a \code{\link{distribution-class}}.
#' @param object \code{om} class object
#' @param value named list object containing parameter distributions. 
#' @param ... arguments for the generic function definition
#' @details When \code{m}, \code{s}, \code{b}, and \code{l} are available,
#' \code{load_pars()} estimates the intrinsic growth distribution \code{r}
#' from 10,000 life-history draws. It does not automatically assign
#' \code{rmax}; use \code{\link{load_rmax}} for that.
#' \code{update_pars()} recalculates \code{r} only when an updated parameter
#' is one of \code{m}, \code{s}, \code{l}, or \code{b}.
#' @return The updated \code{om} object.
#' @include om-class.R distribution-class.R dot-el.R sample.distribution.R
#' @importFrom cli cli_alert_info cli_alert_warning
#' @importFrom methods is
#' @importFrom RTMB uniroot
#' @export
#{{{
setGeneric("load_pars", function(object, value, ...) standardGeneric("load_pars"))
#' @rdname load_pars
setMethod("load_pars", signature = c("om", "list"), function(object, value) {
    
    # check names
    lapply(names(value), function(a) stopifnot(a %in% names(object@pars)))
    
    # assign
    for (i in 1:length(value)) {
        if (is(value[[i]], 'distribution')) {
            if (names(value)[i] %in% names(object@pars)) {
                object@pars[[which(names(object@pars) %in% names(value)[i])]] <- value[[i]]
            } else {
                stop(paste0("'", names(value)[i], "' not assigned"))
            }
        } else {
            stop("value must be of class 'distribution'")
        }
    }
    
    # calculate r
    if (is(object@pars[["m"]], "distribution") & is(object@pars[["s"]], "distribution") & is(object@pars[["b"]], "distribution") & is(object@pars[["l"]], "distribution")) {
        
		object@pars[["r"]] <- NA_real_
		
        lambda_values <- numeric(1e4)
        # Keep draws in their original order; cache only deterministic solves.
        # Bound the cache so continuous input distributions cannot grow it.
        root_cache <- new.env(hash = TRUE, parent = emptyenv())
        cached_roots <- 0L
        
        for (i in 1:length(lambda_values)) {
            
            m_sample <- om::sample(object@pars[["m"]])
            s_sample <- om::sample(object@pars[["s"]])
            b_sample <- om::sample(object@pars[["b"]])
            l_sample <- om::sample(object@pars[["l"]])
            
            s0_sample <- s_sample * l_sample
            key <- paste(sprintf("%a", c(m_sample, s_sample, s0_sample, b_sample)),
                         collapse = "|")
            if (exists(key, envir = root_cache, inherits = FALSE)) {
                lambda_values[i] <- get(key, envir = root_cache, inherits = FALSE)
            } else {
                lambda_values[i] <- .solve_lambda(m = m_sample, s = s_sample, s0 = s0_sample, b = b_sample)
                if (cached_roots < 256L) {
                    assign(key, lambda_values[i], envir = root_cache)
                    cached_roots <- cached_roots + 1L
                }
            }
        }
        
        r_values <- log(lambda_values)
            
        if (sum(lambda_values >= 1) < 1e4) {
            cli_alert_warning(paste0(round(100 * (1 - sum(lambda_values >= 1) / 1e4), 2), "% of samples yield a lambda < 1"))
        }
        
        # calculate normal pars
        # from r ~ N(mu, sigma)
        r_dist <- distribution(values = r_values, density = "normal")
        object@pars[["r"]] <- distribution(pars = r_dist@pars, density = "normal", name = "intrinsic growth rate")
    }
    
    # return
    return(object)
})



#}}}
#' @export
#' @rdname load_pars
#{{{
setGeneric("update_pars", function(object, value, ...) standardGeneric("update_pars"))
#' @rdname load_pars
setMethod("update_pars", signature = c("om", "list"), function(object, value, ...) {
    
    # check names
    lapply(names(value), function(a) stopifnot(a %in% names(object@pars)))
    
    # assign
    if (any(c("m", "s", "l", "b") %in% names(value))) {
        
        object <- load_pars(object, value)
    
        cli_alert_info("re-calculated 'r'")
        
    } else {
        
        for (i in 1:length(value)) {
            if (is(value[[i]], 'distribution')) {
                if (names(value)[i] %in% names(object@pars)) {
                    object@pars[[which(names(object@pars) %in% names(value)[i])]] <- value[[i]]
                } else {
                    stop(paste0("'", names(value)[i], "' not assigned"))
                }
            } else {
                stop("value must be of class 'distribution'")
            }
        }
    }
    
    # return
    return(object)
})
#}}}




