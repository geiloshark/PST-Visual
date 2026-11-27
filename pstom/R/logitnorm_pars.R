#' @title Retrieve parameters of logitnormal distribution
#' @description A utility function for finding logitnormal parameters through numeric search using \pkg{logitnorm}. 
#' @param expected_value numeric expected value
#' @param sigma numeric standard error
#' @param plot logical value
#' @export
#' @importFrom graphics curve mtext abline
#' @importFrom logitnorm twCoefLogitnormMLEFlat momentsLogitnorm momentsLogitnorm dlogitnorm
logitnorm_pars <- function(expected_value, sigma, plot = FALSE) {
    
    z <- list()
    
    sigma_max <- as.numeric(twCoefLogitnormMLEFlat(expected_value)[2])
    
    if (sigma > sigma_max) {
        sigma <- sigma_max
        warning("'sigma' is too high for a uni-modal distribution; reduced to sigma <- ", round(sigma, 3))    
    }
    
    mu    <- uniroot(f = function(x) momentsLogitnorm(x, sigma = sigma)[1] - expected_value, interval = c(-10, 10))$root
    sigma <- sigma
    mmt   <- momentsLogitnorm(mu, sigma)
    
    z$mu     <- round(as.numeric(mu), 3)
    z$sigma  <- round(as.numeric(sigma), 3)
    z$mean   <- round(as.numeric(mmt[1]), 3)
    z$var    <- round(as.numeric(mmt[2]), 3)
    z$cv     <- round(as.numeric(sqrt(mmt[2]) / mmt[1]), 3)
    
    if (plot) {
        curve(dlogitnorm(.data$x, mu, sigma), from = 0, to = 1, yaxt = 'n', ylab = '')
        mtext(paste("E[x] =", round(mmt[1], 2)), adj = 0, padj = -1)
        abline(v = mmt[1], col = 2)
    }
    
    return(z)
}
