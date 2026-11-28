# Summarise one time slice at a time; never expand all trajectories to a table.
.dynamics_summary <- function(x, time) {
    if (is.array(x)) {
        x <- list(x)
        time <- list(time)
    }
    if (!is.list(x) || !is.list(time) || length(x) != length(time))
        stop("Supply one time axis per diagnostic array.")
    for (j in seq_along(x)) {
        if (length(dim(x[[j]])) != 3L || dim(x[[j]])[3L] != length(time[[j]]))
            stop("Diagnostic dimensions do not match the time axis.")
    }
    empty <- data.frame(time = numeric(), value = numeric(), lo95 = numeric(),
                        lo75 = numeric(), hi75 = numeric(), hi95 = numeric())
    times <- unlist(time, use.names = FALSE)
    times <- sort(unique(times[is.finite(times)]))
    out <- vector("list", length(times))
    for (i in seq_along(times)) {
        values <- unlist(lapply(seq_along(x), function(j)
            as.vector(x[[j]][, , which(time[[j]] == times[i]), drop = FALSE])),
            use.names = FALSE)
        # stat_summary removes missing/non-finite values before summarising.
        values <- values[is.finite(values)]
        if (!length(values)) next
        q <- stats::quantile(values, c(0.025, 0.125, 0.875, 0.975), names = FALSE)
        out[[i]] <- data.frame(time = times[i], value = mean(values),
                              lo95 = q[1], lo75 = q[2], hi75 = q[3], hi95 = q[4])
    }
    out <- Filter(Negate(is.null), out)
    if (!length(out)) return(empty)
    do.call(rbind, out)
}

#' @title Plot dynamics from \code{om} object
#' @description Plots captures, depletion or harvest rate over time.
#' @param object \code{om} class object.
#' @param pars One or more of \code{depletion}, \code{captures}, \code{harvest_rate}.
#' @param labels Character vector of labels per model run.
#' @param ... Additional \code{om} class objects.
#' @note Multiple objects are over-plotted. Means and central 75% and 95%
#' intervals are calculated directly from arrays before plotting. The returned
#' plot's data contains summaries, not individual sample/iteration rows.
#' @return A \code{ggplot} object with time-specific means and quantiles pooled
#' across life-history samples and stochastic iterations.
#' @importFrom ggplot2 ggplot facet_grid aes
#' @importFrom rlang .data
#' @importFrom dplyr bind_rows
#' @include dot-get_dim.R
#' @seealso \code{\link{objplot}}
#' @export
dynplot <- function(object, ...) UseMethod("dynplot")
#' @rdname dynplot
#' @export
dynplot.om <- function(object, ..., pars = "depletion", labels) {
    stopifnot(all(pars %in% c("depletion", "harvest_rate", "captures")))
    objects <- list(object, ...)
    if (missing(labels)) {
        labels <- as.character(unlist(as.list(match.call())[-1]))[seq_along(objects)]
    }
    if (length(labels) != length(objects))
        stop("Supply one label per model run.")
    # Identical labels historically pool runs into a single plotted group.
    groups <- unique(labels)
    summaries <- stats::setNames(vector("list", length(groups)), groups)
    titles <- c(depletion = "Depletion", harvest_rate = "Harvest rate", captures = "Captures")
    for (mdl in seq_along(groups)) {
        members <- which(labels == groups[mdl])
        by_parameter <- stats::setNames(vector("list", length(pars)), pars)
        for (par in pars) {
            time <- lapply(objects[members], function(object) {
                axis <- object@time
                if (par %in% c("harvest_rate", "captures")) axis <- axis[-length(axis)]
                axis
            })
            arrays <- lapply(objects[members], function(object) object@diagnostics[[par]])
            dfr <- .dynamics_summary(arrays, time)
            dfr$par2 <- rep(unname(titles[par]), nrow(dfr))
            by_parameter[[par]] <- dfr
        }
        summaries[[mdl]] <- bind_rows(by_parameter, .id = "par")
    }
    dfr <- bind_rows(summaries, .id = "model")
    if (length(objects) > 1L) {
        gg <- ggplot2::ggplot(dfr, ggplot2::aes(x = .data$time, y = .data$value,
                             fill = .data$model, col = .data$model))
    } else {
        gg <- ggplot2::ggplot(dfr, ggplot2::aes(x = .data$time, y = .data$value))
    }
    gg <- gg +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lo95, ymax = .data$hi95), alpha = 0.3) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$lo75, ymax = .data$hi75), alpha = 0.3) +
        ggplot2::geom_line(linewidth = 1)
    if (length(pars) > 1L) gg <- gg + ggplot2::facet_grid(.data$par2 ~ ., scales = "free_y")
    gg
}
