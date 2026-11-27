#' @import RTMB
.pdyn <- function(h, shape, survivorship, multiplier, fecundity, epsilon, maturity, selectivity, lambda, env) {
    
	NAGES <- get("NAGES", envir = env)
	NTIME <- get("NTIME", envir = env)
if (length(survivorship) == 1L) survivorship <- rep(survivorship, NTIME)
	
	age_mat <- as.integer(maturity)
	age_pat <- age_mat + 1L
	age_sel <- as.integer(selectivity)
	
	pat    <- c(rep(0, age_pat), rep(1, NAGES - age_pat))
	sel    <- c(rep(0, age_sel), rep(1, NAGES - age_sel))
			
    n <- AD(array(dim = c(NAGES, NTIME)))
    p <- AD(numeric(NAGES))
    #S <- c(rep(survivorship[1] * multiplier, age_mat), rep(survivorship[1], NAGES - age_mat))
    S <- c(survivorship[1] * multiplier, rep(survivorship[1], NAGES - 1))
	
# Read survival by time without replicating it over all ages.
	
    birth <- function(y) {
        0.5 * sum(pat[-1] * n[-1,y]) * (b_eq + (b_max - b_eq) * (1 - (sum(n[-1,y]))^shape))
    }
    
    # set up unexploited 
    # equilibrium female
    # population
    p[1] <- 0.5
    for(a in 2:NAGES) {
        p[a] <- p[a - 1] * S[a - 1]
    }
    p[a] <- p[a] / (1 - S[a])
    
    # replacement birth rate
    # per female
    b_eq <- 1 / sum(pat * p)
    
    # maximum fecundity
    b_max <- 2 * (lambda^(age_mat + 1) - S[age_mat + 1] * lambda^(age_mat)) / prod(S[1:(age_mat + 1)])
    
    # population
    # at equilibrium
    k_prime <- b_eq * p
    
    # initial conditions
    # (sum(k1+) = 1)
    k <- k_prime / sum(k_prime[-1])
    
    # use iteration to calculate
    # initial age structure
    # and depletion
    n_init <- AD(matrix(k, nrow = NAGES, ncol = 2))
    for (l in 2:1e3) {
        
        n_init[, 1] <- n_init[, 2]
        for(a in 2:NAGES) {
            n_init[a, 2] <- n_init[a - 1, 1] * S[a - 1] * (1 - sel[a - 1] * h)
        }
        n_init[a, 2] <- n_init[a, 2] + n_init[a, 1] * S[a] * (1 -  sel[a] * h)
        n_init[1, 2] <- 0.5 * sum(pat[-1] * n_init[-1, 2]) * (b_eq + (b_max - b_eq) * (1 - (sum(n_init[-1, 2]))^shape))
    }
    
    # check depletion
    #if(.Call("_RTMB_getValues", sum(n_init[-1, 2]), PACKAGE = "RTMB") > 1) {
    #    warning("initial depletion > 1")    
    #}
    
    # check for negative values
    #if(any(.Call("_RTMB_getValues", n_init[-1, 2], PACKAGE = "RTMB") < 0)) {
    #    warning("initial numbers[c(", paste0(which(n_init[-1, 2] < 0), collapse = ","), ")] < 0")  
    #}
    
    # initialise
    n[, 1] <- n_init[, 2]
    
    # project
    for (y in 2:NTIME) {
        survival <- survivorship[y - 1L]
        survival_zero <- survival * multiplier
        
        for (a in 2:NAGES) {
            survival_age <- if (a == 2L) survival_zero else survival
            n[a, y] <- n[a - 1, y - 1] * survival_age * (1 - sel[a - 1] * h)
        }
        
        # plus group
        n[a, y] <- n[a, y] + n[a, y - 1] * survival * (1 - sel[a] * h)
        
        # birth
        n[1, y] <- birth(y) * epsilon[y]
    }
    
    return(n)
}
# projection function with advector types
# removed and constraints on depletion
.pdyn_proj <- function(h, shape, survivorship, multiplier, fecundity, epsilon, maturity, selectivity, lambda, env) {
    
    NAGES <- get("NAGES", envir = env)
    NTIME <- get("NTIME", envir = env)
    if (length(survivorship) == 1L) survivorship <- rep(survivorship, NTIME)
    
    age_mat <- as.integer(maturity)
    age_pat <- age_mat + 1L
    age_sel <- as.integer(selectivity)
    
    pat    <- c(rep(0, age_pat), rep(1, NAGES - age_pat))
    sel    <- c(rep(0, age_sel), rep(1, NAGES - age_sel))
    
    n <- array(dim = c(NAGES, NTIME))
    p <- numeric(NAGES)
    #S <- c(rep(survivorship[1] * multiplier, age_mat), rep(survivorship[1], NAGES - age_mat))
    S <- c(survivorship[1] * multiplier, rep(survivorship[1], NAGES - 1))
    
    # Survival is shared across ages except for the age-zero multiplier.
    
    birth <- function(y) {
        0.5 * sum(pat[-1] * n[-1,y]) * (b_eq + (b_max - b_eq) * (1 - (min(1, sum(n[-1,y])))^shape))
    }
    
    # set up unexploited 
    # equilibrium female
    # population
    p[1] <- 0.5
    for(a in 2:NAGES) {
        p[a] <- p[a - 1] * S[a - 1]
    }
    p[a] <- p[a] / (1 - S[a])
    
    # replacement birth rate
    # per female
    # (equal to: 2 * (1 - S[age_mat + 1]) / prod(S[1:(age_mat + 1)])
    b_eq <- 1 / sum(pat * p)
    
    # maximum fecundity
    b_max <- 2 * (lambda^(age_mat + 1) - S[age_mat + 1] * lambda^(age_mat)) / prod(S[1:(age_mat + 1)])
    
    # population
    # at equilibrium
    k_prime <- b_eq * p
    
    # initial conditions
    # (sum(k1+) = 1)
    k <- k_prime / sum(k_prime[-1])
    
    # use iteration to calculate
    # initial age structure
    # and depletion
    n_init <- matrix(k, nrow = NAGES, ncol = 2)
    for (l in 2:1e3) {
        
        n_init[, 1] <- n_init[, 2]
        for(a in 2:NAGES) {
            n_init[a, 2] <- n_init[a - 1, 1] * S[a - 1] * (1 - sel[a - 1] * h)
        }
        n_init[a, 2] <- n_init[a, 2] + n_init[a, 1] * S[a] * (1 -  sel[a] * h)
        n_init[1, 2] <- 0.5 * sum(pat[-1] * n_init[-1, 2]) * (b_eq + (b_max - b_eq) * (1 - (min(1, sum(n_init[-1, 2])))^shape))
    }
    
    # check depletion
    if(sum(n_init[-1, 2]) > 1) {
        warning("initial depletion > 1")    
    }
    
    # check for negative values
    if(any(n_init[-1, 2] < 0)) {
        warning("initial numbers[c(", paste0(which(n_init[-1, 2] < 0), collapse = ","), ")] < 0")    
    }
    
    # initialise
    n[, 1] <- n_init[, 2]
    
    # project
    for (y in 2:NTIME) {
        survival <- survivorship[y - 1L]
        survival_zero <- survival * multiplier
        
        for (a in 2:NAGES) {
            survival_age <- if (a == 2L) survival_zero else survival
            n[a, y] <- n[a - 1, y - 1] * survival_age * (1 - sel[a - 1] * h)
        }
        
        # plus group
        n[a, y] <- n[a, y] + n[a, y - 1] * survival * (1 - sel[a] * h)
        
        # birth
        n[1, y] <- birth(y) * epsilon[y]
    }
    
    return(n)
}

.pdyn2 <- function(h, shape, survivorship, multiplier, fecundity, epsilon, maturity, selectivity, lambda, env) {
    
	NAGES <- get("NAGES", envir = env)
	NTIME <- get("NTIME", envir = env)
if (length(survivorship) == 1L) survivorship <- rep(survivorship, NTIME)
	
	age_mat <- as.integer(maturity)
	age_pat <- age_mat + 1L
	age_sel <- as.integer(selectivity)
	
	pat    <- c(rep(0, age_pat), rep(1, NAGES - age_pat))
	sel    <- c(rep(0, age_sel), rep(1, NAGES - age_sel))
			
    n <- AD(array(dim = c(NAGES, NTIME)))
    p <- AD(numeric(NAGES))
    #S <- c(rep(survivorship[1] * multiplier, age_mat), rep(survivorship[1], NAGES - age_mat))
    S <- c(survivorship[1] * multiplier, rep(survivorship[1], NAGES - 1))
	
# Read survival by time without replicating it over all ages.
    
	birth <- function(y) {
        0.5 * sum(pat[-1] * n[-1,y]) * (b_eq + (b_max - b_eq) * (1 - (sum(n[-1,y]))^shape))
    }
    
    # set up unexploited 
    # equilibrium female
    # population
    p[1] <- 0.5
    for(a in 2:NAGES) {
        p[a] <- p[a - 1] * S[a - 1]
    }
    p[a] <- p[a] / (1 - S[a])
    
    # replacement birth rate
    # per female
    b_eq <- 1 / sum(pat * p)
    
    # maximum fecundity
    b_max <- 2 * (lambda^(age_mat + 1) - S[age_mat + 1] * lambda^(age_mat)) / prod(S[1:(age_mat + 1)])
    
    # population
    # at equilibrium
    k_prime <- b_eq * p
    
    # initial conditions
    # (sum(k1+) = 1)
    k <- k_prime / sum(k_prime[-1])
    
    # use iteration to calculate
    # initial age structure
    # and depletion
    n_init <- AD(matrix(k, nrow = NAGES, ncol = 2))
    for (l in 2:1e3) {
        
        n_init[, 1] <- n_init[, 2]
        for(a in 2:NAGES) {
            n_init[a, 2] <- n_init[a - 1, 1] * S[a - 1] * (1 - sel[a - 1] * h)
        }
        n_init[a, 2] <- n_init[a, 2] + n_init[a, 1] * S[a] * (1 -  sel[a] * h)
        n_init[1, 2] <- 0.5 * sum(pat[-1] * n_init[-1, 2]) * (b_eq + (b_max - b_eq) * (1 - (sum(n_init[-1, 2]))^shape))
    }
    
    # check depletion
    #if(.Call("_RTMB_getValues", sum(n_init[-1, 2]), PACKAGE = "RTMB") > 1) {
    #    warning("initial depletion > 1")    
    #}
    
    # check for negative values
    #if(any(.Call("_RTMB_getValues", n_init[-1, 2], PACKAGE = "RTMB") < 0)) {
    #    warning("initial numbers[c(", paste0(which(n_init[-1, 2] < 0), collapse = ","), ")] < 0")      
    #}
    
    # initialise
    n[, 1] <- n_init[, 2]
    
    # project
    for (y in 2:NTIME) {
        survival <- survivorship[y - 1L]
        survival_zero <- survival * multiplier
        
        for (a in 2:NAGES) {
            survival_age <- if (a == 2L) survival_zero else survival
            n[a, y] <- n[a - 1, y - 1] * survival_age * (1 - sel[a - 1] * h)
        }
        
        # plus group
        n[a, y] <- n[a, y] + n[a, y - 1] * survival * (1 - sel[a] * h)
        
        # birth
        n[1, y] <- birth(y) * epsilon[y]
    }
    
    return(n)
}

.pdyn2_proj <- function(h, shape, survivorship, multiplier, fecundity, epsilon, maturity, selectivity, lambda, env) {
    
    NAGES <- get("NAGES", envir = env)
    NTIME <- get("NTIME", envir = env)
    if (length(survivorship) == 1L) survivorship <- rep(survivorship, NTIME)
    
    age_mat <- as.integer(maturity)
    age_pat <- age_mat + 1L
    age_sel <- as.integer(selectivity)
    
    pat    <- c(rep(0, age_pat), rep(1, NAGES - age_pat))
    sel    <- c(rep(0, age_sel), rep(1, NAGES - age_sel))
    
    n <- array(dim = c(NAGES, NTIME))
    p <- numeric(NAGES)
    #S <- c(rep(survivorship[1] * multiplier, age_mat), rep(survivorship[1], NAGES - age_mat))
    S <- c(survivorship[1] * multiplier, rep(survivorship[1], NAGES - 1))
    
    # Survival is shared across ages except for the age-zero multiplier.
    
    birth <- function(y) {
        0.5 * sum(pat[-1] * n[-1,y]) * (b_eq + (b_max - b_eq) * (1 - (min(1, sum(n[-1,y])))^shape))
    }
    
    # set up unexploited 
    # equilibrium female
    # population
    p[1] <- 0.5
    for(a in 2:NAGES) {
        p[a] <- p[a - 1] * S[a - 1]
    }
    p[a] <- p[a] / (1 - S[a])
    
    # replacement birth rate
    # per female
    b_eq <- 1 / sum(pat * p)
    
    # maximum fecundity
    b_max <- 2 * (lambda^(age_mat + 1) - S[age_mat + 1] * lambda^(age_mat)) / prod(S[1:(age_mat + 1)])
    
    # population
    # at equilibrium
    k_prime <- b_eq * p
    
    # initial conditions
    # (sum(k1+) = 1)
    k <- k_prime / sum(k_prime[-1])
    
    # use iteration to calculate
    # initial age structure
    # and depletion
    n_init <- matrix(k, nrow = NAGES, ncol = 2)
    for (l in 2:1e3) {
        
        n_init[, 1] <- n_init[, 2]
        for(a in 2:NAGES) {
            n_init[a, 2] <- n_init[a - 1, 1] * S[a - 1] * (1 - sel[a - 1] * h)
        }
        n_init[a, 2] <- n_init[a, 2] + n_init[a, 1] * S[a] * (1 -  sel[a] * h)
        n_init[1, 2] <- 0.5 * sum(pat[-1] * n_init[-1, 2]) * (b_eq + (b_max - b_eq) * (1 - (min(1, sum(n_init[-1, 2])))^shape))
    }
    
    # check depletion
    if(sum(n_init[-1, 2]) > 1) {
        warning("initial depletion > 1")    
    }
    
    # check for negative values
    if(any(n_init[-1, 2] < 0)) {
        warning("initial numbers[c(", paste0(which(n_init[-1, 2] < 0), collapse = ","), ")] < 0")     
    }
    
    # initialise
    n[, 1] <- n_init[, 2]
    
    # project
    for (y in 2:NTIME) {
        survival <- survivorship[y - 1L]
        survival_zero <- survival * multiplier
        
        for (a in 2:NAGES) {
            survival_age <- if (a == 2L) survival_zero else survival
            n[a, y] <- n[a - 1, y - 1] * survival_age * (1 - sel[a - 1] * h)
        }
        
        # plus group
        n[a, y] <- n[a, y] + n[a, y - 1] * survival * (1 - sel[a] * h)
        
        # birth
        n[1, y] <- birth(y) * epsilon[y]
    }
    
    return(n)
}

# fast-forward (deterministic)
.ff <- function(h, shape, survivorship, multiplier, fecundity, epsilon, maturity, selectivity, lambda, env) {
    
	# dimensions
	NAGES <- get("NAGES", envir = env)
	NTIME <- get("NTIME", envir = env)
	
	# vectors
	pat <- c(rep(0, maturity + 1), rep(1, NAGES - maturity - 1))
    sel <- c(rep(0, selectivity),  rep(1, NAGES - selectivity)) 
	
    # run dynamics
    N <- do.call(".pdyn_proj", list(h = h, shape = shape, survivorship = survivorship[1,], multiplier = multiplier, fecundity = fecundity, epsilon = epsilon[1,], maturity = maturity, selectivity = selectivity, lambda = lambda, env = env))
    
    # recent time
    recent_time <- ceiling((2 / 3) * NTIME):NTIME
    recent <- N[, recent_time, drop = FALSE]
    
    # equilibrium female captures
    captures <- mean(colSums(recent * sel) * h)
    
    # equilibrium depletion
    depletion <- mean(colSums(recent[-1, , drop = FALSE]))
    
    # equilibrium per-capita birth
    production <- mean(recent[1, ] /
                       colSums(recent[-1, , drop = FALSE] * pat[-1]))
    
    # equilibrium growth rate
    lambda <- mean(colSums(recent) /
                   colSums(N[, recent_time - 1L, drop = FALSE]))
    
    # numbers
    numbers <- rowMeans(recent)
    
    # return dynamics
    return(list(captures = captures, depletion = depletion, production = production, lambda = lambda, numbers = numbers))
}

# fast-forward (stochastic)
.ff2 <- function(h, shape, survivorship, multiplier, fecundity, epsilon, maturity, selectivity, lambda, env) {

    # dimensions
	NAGES <- get("NAGES", envir = env)
	NTIME <- get("NTIME", envir = env)
	SITER <- get("SITER", envir = env)
	
	# vectors
	pat <- c(rep(0, maturity + 1), rep(1, NAGES - maturity - 1))
    sel <- c(rep(0, selectivity),  rep(1, NAGES - selectivity)) 
	
    # recent time
    recent_time <- ceiling((2 / 3) * NTIME):NTIME
    n_recent <- length(recent_time)

    # Keep one trajectory instead of an iteration-by-age-by-time array.
    captures <- depletion <- birth_total <- mature_total <- numeric(SITER)
    total_by_time <- numeric(NTIME)
    numbers_total <- numeric(NAGES)
    for (i in seq_len(SITER)) {
        N <- .pdyn2_proj(
            h = h, shape = shape, survivorship = survivorship[i,],
            multiplier = multiplier, fecundity = fecundity,
            epsilon = epsilon[i,], maturity = maturity,
            selectivity = selectivity, lambda = lambda, env = env
        )
        recent <- N[, recent_time, drop = FALSE]
        captures[i] <- sum(recent * sel * h) / n_recent
        depletion[i] <- sum(recent[-1, , drop = FALSE]) / n_recent
        birth_total[i] <- sum(recent[1, ])
        mature_total[i] <- sum(recent[-1, , drop = FALSE] * pat[-1])
        total_by_time <- total_by_time + colSums(N)
        numbers_total <- numbers_total + rowSums(recent)
    }
    captures <- mean(captures)
    depletion <- mean(depletion)
    # Preserve per-iteration production ratios and pooled growth ratios.
    production <- mean(birth_total / mature_total)
    lambda <- mean(total_by_time[recent_time] /
                   total_by_time[recent_time - 1L])
    numbers <- numbers_total / (SITER * n_recent)
    
    # return dynamics
    return(list(captures = captures, depletion = depletion, production = production, lambda = lambda, numbers = numbers))
}


