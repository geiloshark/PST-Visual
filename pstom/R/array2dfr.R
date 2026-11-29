#' @title Cast array to data frame
#' @param object \code{array} class object
#' @param value_to column header for array value
#' @param dim.names list of dimension names
#' @description Expand an array to one row per cell, retaining dimension labels.
#' @return A tibble with one column per dimension and a value column named
#' by \code{value_to}. Iteration and time columns are coerced to integers.
#' @export
#' @importFrom tibble as_tibble
array2dfr <- function(object, value_to = "value", dim.names = list()) {
    
    # check and correct length of dim.names vectors
    invisible(lapply(seq_along(dim.names), function(i) dim.names[[i]] <<- dim.names[[i]][seq_len(dim(object)[i])]))
    
    # assign
    dimnames(object) <- dim.names
    
    # melt to data frame
    object <- array2DF(object, responseName = value_to)
    
    # coerce iterations and time to integer values
    class(object[,which(grepl("^iter", colnames(object)))]) <- "integer"
    class(object[,which(grepl("_iter", colnames(object)))]) <- "integer"
    class(object[,which(grepl("time", colnames(object)))])  <- "integer"
    
    # return
    return(as_tibble(object))
}

# Filter before table expansion. NULL leaves that axis unchanged.
.extract_array <- function(object, axes, raw = FALSE, samples = NULL,
                           iterations = NULL, time = NULL) {
    invalid <- function(message) stop(structure(
        list(message = message, call = NULL),
        class = c("om_filter_error", "error", "condition")))
    if (!is.logical(raw) || length(raw) != 1L || is.na(raw))
        invalid("'raw' must be TRUE or FALSE.")
    d <- dim(object)
    if (length(d) != length(axes)) stop("Stored output is not a populated array.")
    axes <- Map(function(x, n) x[seq_len(n)], axes, d)
    index <- lapply(d, seq_len)
    names(index) <- names(axes)
    select_positions <- function(value, axis) {
        if (is.null(value)) return()
        if (!axis %in% names(index)) invalid(paste("No", axis, "axis in this output."))
        if (!is.numeric(value) || anyNA(value) || any(!is.finite(value)) ||
            any(value != floor(value) | value < 1 | value > length(index[[axis]])))
            invalid(paste("Invalid", axis, "indices. Use positive in-range positions."))
        index[[axis]] <<- as.integer(value)
    }
    select_positions(samples, "sample")
    select_positions(iterations, "iteration")
    if (!is.null(time)) {
        if (!is.numeric(time) || anyNA(time) || any(!time %in% axes$time))
            invalid("Requested time values are not present in this output.")
        index$time <- which(axes$time %in% time)
    }
    filtered <- !is.null(samples) || !is.null(iterations) || !is.null(time)
    if (filtered) object <- do.call("[", c(list(object), unname(index), list(drop = FALSE)))
    if (raw) return(object)
    if (filtered) axes <- Map(function(x, i) x[i], axes, index)
    array2dfr(object, dim.names = axes)
}
