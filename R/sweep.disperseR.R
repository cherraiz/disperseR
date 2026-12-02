#' Classify movement phases over a grid of parameter values
#'
#' @description Runs \code{\link{get.arp}()}, \code{\link{link.arp}()} and
#'   \code{\link{class.mov}()} for every combination of the parameter values given in
#'   \code{grid}, and summarises how the classification changes. It helps to calibrate the
#'   parameters and to find the individuals and periods whose classification depends on them.
#'
#' @details
#' \code{grid} is a named list of values. Its names must be among:
#' \itemize{
#'   \item \code{epsilon}, \code{delta.days}, \code{pct.state1} (required), \code{minPts} and
#'     \code{delta.method}, passed to \code{get.arp()}. \code{epsilon} must be numeric (one value
#'     for all individuals in each run).
#'   \item \code{thres} (required, in seconds), passed to \code{link.arp()}.
#'   \item \code{establish.days} and \code{arp.links}, passed to \code{class.mov()}. A value of
#'     \code{NA} in \code{establish.days} means no establishment (\code{establish = FALSE}).
#' }
#' Arguments not in \code{grid} take the defaults of those functions.
#'
#' For each location, the \emph{modal phase} is the phase it receives most often across runs,
#' and its \emph{stability} is the proportion of runs that give it that phase.
#' \code{stability_arp} does the same with the simpler distinction between ARP and movement.
#' Low stability shows where the classification depends on the parameters.
#'
#' Warnings of the individual runs (for example, individuals without ARPs) are not printed;
#' their number is stored in \code{runs$n_warnings}. Runs that fail are recorded in
#' \code{runs$error}.
#'
#' @param data A data.frame or an object of class \code{disperseR} with locations and HMM
#'   states, as used by \code{get.arp()}.
#' @param grid Named list of parameter values. See Details.
#' @param ids Character. Name of the column with individual identifiers. Default is "ID".
#' @param time.col Character. Name of the POSIXct time column. Default is "time".
#' @param state.col Character. Name of the column with HMM states. Default is "state".
#' @param verbose Logical. If \code{TRUE}, reports progress. Default is \code{TRUE}.
#'
#' @return An object of class \code{disperseR_sweep}, a list with:
#'   \item{runs}{One row per combination: the parameter values, the number of phases of each
#'     type (all individuals), \code{agreement} (proportion of locations that receive their
#'     modal phase), \code{n_warnings} and \code{error}.}
#'   \item{counts}{Number of phases and of locations per run, individual and phase.}
#'   \item{locations}{One row per location: \code{modal_phase}, \code{stability} and
#'     \code{stability_arp}.}
#'   \item{individuals}{Mean and minimum stability per individual.}
#'   \item{phases}{Matrix with the phase of each location (rows, as in \code{locations}) in
#'     each run (columns).}
#'   \item{settings}{The column names used.}
#'
#' @seealso \code{\link{plot.disperseR_sweep}()} to plot the results.
#' @examples
#' eps <- get.epsilon(sim_states)
#' sw <- sweep.disperseR(sim_states,
#'                       grid = list(epsilon = eps,
#'                                   delta.days = c(1, 2, 3),
#'                                   pct.state1 = 0.2,
#'                                   thres = c(12, 24, 48) * 3600),
#'                       verbose = FALSE)
#' sw
#' sw$runs
#' plot(sw, param = "thres")
#' plot(sw, type = "stability")
#'
#' # Rerun the workflow with the values of one run
#' p <- sw$runs[sw$runs$run == 5, ]
#' mov <- class.mov(link.arp(get.arp(sim_states, epsilon = p$epsilon,
#'                                   delta.days = p$delta.days, pct.state1 = p$pct.state1),
#'                           thres = p$thres))
#' @export
sweep.disperseR <- function(data,
                            grid,
                            ids = "ID",
                            time.col = "time",
                            state.col = "state",
                            verbose = TRUE) {

  # Checks / Comprobaciones
  df <- .get_data(data)
  if (!is.list(grid) || is.null(names(grid)) || any(names(grid) == "")) {
    stop("'grid' must be a named list of parameter values.")
  }
  allowed <- c("epsilon", "minPts", "pct.state1", "delta.days", "delta.method",
               "thres", "establish.days", "arp.links")
  unknown <- setdiff(names(grid), allowed)
  if (length(unknown) > 0) {
    stop("Unknown names in 'grid': ", paste(unknown, collapse = ", "),
         ". Allowed: ", paste(allowed, collapse = ", "), ".")
  }
  required <- c("epsilon", "delta.days", "pct.state1", "thres")
  missing_par <- setdiff(required, names(grid))
  if (length(missing_par) > 0) {
    stop("'grid' must include: ", paste(missing_par, collapse = ", "), ".")
  }
  if (!is.numeric(grid$epsilon)) {
    stop("'epsilon' in 'grid' must be numeric.")
  }
  for (col in c(ids, time.col, state.col)) {
    if (!col %in% names(df)) stop(paste0("Column '", col, "' not found in the data."))
  }
  if (!inherits(df[[time.col]], "POSIXct")) {
    stop(paste0("Column '", time.col, "' must be of class POSIXct."))
  }

  # Same time in seconds as get.arp() / Mismo tiempo en segundos que get.arp()
  if (!"time_s" %in% names(df)) df$time_s <- as.numeric(df[[time.col]])

  # Reference table of locations / Tabla de referencia de las localizaciones
  loc <- df[order(df[[ids]], df$time_s), c(ids, time.col, "time_s")]
  rownames(loc) <- NULL
  loc_key <- paste(loc[[ids]], loc$time_s)
  if (anyDuplicated(loc_key)) {
    stop("Some individuals have repeated times; each location must have a unique time.")
  }

  combos <- expand.grid(grid, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
  n_runs <- nrow(combos)
  phase_levels <- c("ARP", "Type 0", "Type 1", "Type 2", "Type 3", "Type 2 or Type 1")

  phases <- matrix(NA_character_, nrow = nrow(loc), ncol = n_runs)
  counts_list <- vector("list", n_runs)
  n_warn <- integer(n_runs)
  err <- rep(NA_character_, n_runs)

  value_or <- function(p, name, default) {
    if (name %in% names(p) && !is.na(p[[name]][1])) p[[name]][1] else default
  }

  for (r in seq_len(n_runs)) {
    if (verbose) message(sprintf("Run %d of %d", r, n_runs))
    p <- combos[r, , drop = FALSE]
    est_days <- value_or(p, "establish.days", NULL)
    warns <- 0L

    m <- withCallingHandlers(
      tryCatch({
        a <- get.arp(df, ids = ids, epsilon = p$epsilon, minPts = value_or(p, "minPts", 3),
                     time.col = time.col, state.col = state.col,
                     pct.state1 = p$pct.state1, delta.days = p$delta.days,
                     delta.method = value_or(p, "delta.method", "duration"))
        l <- link.arp(a, thres = p$thres, time.col = time.col, id.col = ids)
        class.mov(l, id.col = ids, time.col = time.col,
                  establish = !is.null(est_days), establish.days = est_days,
                  arp.links = value_or(p, "arp.links", "arp"))
      }, error = function(e) e),
      warning = function(w) {
        warns <<- warns + 1L
        invokeRestart("muffleWarning")
      },
      message = function(msg) invokeRestart("muffleMessage")
    )
    n_warn[r] <- warns

    if (inherits(m, "error")) {
      err[r] <- conditionMessage(m)
      next
    }

    md <- as.data.frame(m$data)
    idx <- match(loc_key, paste(md[[ids]], md$time_s))
    phases[, r] <- md$phase[idx]

    # Phases as runs of the same phase and linked ARP / Fases como rachas de fase y ARP enlazada
    md <- md[order(md[[ids]], md$time_s), ]
    block <- paste(md$phase, ifelse(md$phase == "ARP", md$linked_clusters, ""))
    new_block <- c(TRUE, block[-1] != block[-length(block)] |
                     md[[ids]][-1] != md[[ids]][-length(block)])
    blocks <- md[new_block, c(ids, "phase")]
    n_ph <- table(factor(blocks[[ids]], levels = unique(loc[[ids]])),
                  factor(blocks$phase, levels = phase_levels))
    n_loc <- table(factor(md[[ids]], levels = unique(loc[[ids]])),
                   factor(md$phase, levels = phase_levels))
    counts_list[[r]] <- data.frame(run = r,
                                   ID = rep(rownames(n_ph), times = ncol(n_ph)),
                                   phase = rep(colnames(n_ph), each = nrow(n_ph)),
                                   n_phases = as.vector(n_ph),
                                   n_locations = as.vector(n_loc),
                                   stringsAsFactors = FALSE)
  }

  counts <- do.call(rbind, counts_list)
  if (!is.null(counts)) names(counts)[names(counts) == "ID"] <- ids

  # Modal phase and stability per location / Fase modal y estabilidad por localización
  modal <- character(nrow(phases))
  stab <- stab_arp <- rep(NA_real_, nrow(phases))
  for (i in seq_len(nrow(phases))) {
    v <- phases[i, ]
    v <- v[!is.na(v)]
    if (length(v) == 0) next
    tb <- table(v)
    modal[i] <- names(tb)[which.max(tb)]
    stab[i] <- max(tb) / length(v)
    is_arp <- v == "ARP"
    stab_arp[i] <- max(mean(is_arp), 1 - mean(is_arp))
  }
  modal[modal == ""] <- NA
  locations <- cbind(loc[, c(ids, time.col)], modal_phase = modal,
                     stability = stab, stability_arp = stab_arp)

  individuals <- do.call(rbind, lapply(split(locations, locations[[ids]]), function(d) {
    data.frame(ID = d[[ids]][1],
               mean_stability = mean(d$stability, na.rm = TRUE),
               min_stability = suppressWarnings(min(d$stability, na.rm = TRUE)),
               mean_stability_arp = mean(d$stability_arp, na.rm = TRUE),
               stringsAsFactors = FALSE)
  }))
  names(individuals)[1] <- ids
  rownames(individuals) <- NULL

  # One row per run / Una fila por ejecución
  runs <- cbind(run = seq_len(n_runs), combos)
  if (!is.null(counts)) {
    tot <- tapply(counts$n_phases, list(factor(counts$run, levels = seq_len(n_runs)),
                                        factor(counts$phase, levels = phase_levels)), sum)
    tot <- as.data.frame(tot)
    runs <- cbind(runs, tot)
  }
  runs$agreement <- colMeans(phases == modal, na.rm = TRUE)
  runs$agreement[!is.na(err)] <- NA
  runs$n_warnings <- n_warn
  runs$error <- err
  rownames(runs) <- NULL

  res <- list(runs = runs,
              counts = counts,
              locations = locations,
              individuals = individuals,
              phases = phases,
              settings = list(ids = ids, time.col = time.col, state.col = state.col,
                              params = names(grid)))
  class(res) <- "disperseR_sweep"
  res
}


#' @export
print.disperseR_sweep <- function(x, ...) {
  cat("<disperseR_sweep>\n")
  cat("  Runs:", nrow(x$runs), "| Individuals:", nrow(x$individuals),
      "| Locations:", nrow(x$locations), "\n")
  varied <- x$settings$params[vapply(x$settings$params, function(p)
    length(unique(x$runs[[p]])) > 1, logical(1))]
  cat("  Parameters varied:", if (length(varied)) paste(varied, collapse = ", ") else "none", "\n")
  n_err <- sum(!is.na(x$runs$error))
  if (n_err > 0) cat("  Runs with errors:", n_err, "\n")
  cat("  Stability per individual (proportion of runs giving the modal phase):\n")
  ind <- x$individuals
  ind$mean_stability <- round(ind$mean_stability, 3)
  ind$min_stability <- round(ind$min_stability, 3)
  ind$mean_stability_arp <- round(ind$mean_stability_arp, 3)
  print(ind, row.names = FALSE)
  invisible(x)
}


#' Plot the results of a parameter sweep
#'
#' @description Plots the output of \code{\link{sweep.disperseR}()}.
#'   \code{type = "counts"} shows the number of phases of each type against the values of one
#'   parameter: the line is the median over the values of the other parameters, and the band
#'   (or bar) their range. Plateaus indicate ranges where the result does not depend on that
#'   parameter. \code{type = "stability"} shows the modal phase of each location over time, with
#'   transparency proportional to its stability: faded periods depend on the parameters and
#'   deserve a closer look.
#'
#' @param x An object of class \code{disperseR_sweep}.
#' @param type Character. \code{"counts"} (default) or \code{"stability"}.
#' @param param Character. Parameter for the x axis when \code{type = "counts"}. Defaults to the
#'   first parameter with more than one value.
#' @param phases Character vector. Phases shown when \code{type = "counts"}.
#' @param ids Optional vector of individuals to show.
#' @param ... Not used.
#'
#' @return A \code{ggplot} object.
#' @examples
#' eps <- get.epsilon(sim_states)
#' sw <- sweep.disperseR(sim_states,
#'                       grid = list(epsilon = eps * c(0.5, 1, 2), delta.days = 2,
#'                                   pct.state1 = 0.2, thres = 24 * 3600),
#'                       verbose = FALSE)
#' plot(sw)
#' plot(sw, type = "stability", ids = c("M01", "F05"))
#' @export
plot.disperseR_sweep <- function(x,
                                 type = "counts",
                                 param = NULL,
                                 phases = c("ARP", "Type 1", "Type 2", "Type 3"),
                                 ids = NULL,
                                 ...) {

  if (!type %in% c("counts", "stability")) stop("'type' must be 'counts' or 'stability'.")
  id_col <- x$settings$ids

  if (type == "counts") {
    if (is.null(param)) {
      varied <- x$settings$params[vapply(x$settings$params, function(p)
        length(unique(x$runs[[p]])) > 1, logical(1))]
      if (length(varied) == 0) stop("No parameter has more than one value.")
      param <- varied[1]
    }
    if (!param %in% names(x$runs)) stop(paste0("Parameter '", param, "' not found in the runs."))

    cnt <- x$counts
    if (!is.null(ids)) cnt <- cnt[cnt[[id_col]] %in% ids, ]
    cnt <- cnt[cnt$phase %in% phases, ]
    # Totals per run and phase / Totales por ejecución y fase
    tot <- stats::aggregate(n_phases ~ run + phase, data = cnt, FUN = sum)
    tot$value <- x$runs[[param]][match(tot$run, x$runs$run)]
    smr <- do.call(rbind, lapply(split(tot, list(tot$value, tot$phase), drop = TRUE),
                                 function(d) data.frame(value = d$value[1], phase = d$phase[1],
                                                        med = stats::median(d$n_phases),
                                                        lo = min(d$n_phases),
                                                        hi = max(d$n_phases))))
    smr$phase <- factor(smr$phase, levels = phases)
    # thres is given in seconds but reads better in hours / thres va en segundos, mejor en horas
    x_lab <- param
    if (param == "thres") {
      smr$value <- smr$value / 3600
      x_lab <- "thres (hours)"
    }

    p <- ggplot2::ggplot(smr, ggplot2::aes(x = value, y = med, colour = phase))
    if (is.numeric(smr$value)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi, fill = phase),
                             alpha = 0.15, colour = NA) +
        ggplot2::geom_line(linewidth = 0.8) +
        ggplot2::geom_point(size = 2) +
        ggplot2::scale_fill_manual(values = .phase_palette, guide = "none")
    } else {
      p <- p + ggplot2::geom_pointrange(ggplot2::aes(ymin = lo, ymax = hi),
                                        position = ggplot2::position_dodge(width = 0.4))
    }
    p <- p +
      ggplot2::scale_colour_manual(values = .phase_palette, name = NULL) +
      ggplot2::labs(x = x_lab, y = "Number of phases") +
      ggplot2::theme_minimal()
    return(p)
  }

  # Stability timeline / Línea temporal de estabilidad
  loc <- x$locations
  time_col <- x$settings$time.col
  if (!is.null(ids)) loc <- loc[loc[[id_col]] %in% ids, ]
  loc <- loc[!is.na(loc$modal_phase), ]
  loc$id_x_field <- as.character(loc[[id_col]])
  loc$t_start <- loc[[time_col]]
  loc <- loc[order(loc$id_x_field, loc$t_start), ]
  # Each location lasts until the next one, except across long gaps
  # Cada localización dura hasta la siguiente, salvo en los huecos largos
  loc$t_end <- unlist(lapply(split(loc$t_start, loc$id_x_field), function(t) {
    dt <- c(diff(as.numeric(t)), NA)
    med <- stats::median(dt, na.rm = TRUE)
    dt[is.na(dt) | dt > 3 * med] <- med
    as.numeric(t) + dt
  }))
  tz <- attr(loc$t_start, "tzone")
  loc$t_end <- as.POSIXct(loc$t_end, origin = "1970-01-01",
                          tz = if (is.null(tz)) "" else tz[1])
  loc$y <- as.numeric(factor(loc$id_x_field))

  # Modal phase above, stability in a thin strip below
  # Fase modal arriba, estabilidad en una franja fina debajo
  ggplot2::ggplot(loc) +
    ggplot2::geom_rect(ggplot2::aes(xmin = t_start, xmax = t_end, ymin = y - 0.2,
                                    ymax = y + 0.35, fill = modal_phase)) +
    ggplot2::geom_segment(ggplot2::aes(x = t_start, xend = t_end, y = y - 0.32,
                                       yend = y - 0.32, colour = stability),
                          linewidth = 2.5) +
    ggplot2::scale_fill_manual(values = .phase_palette, name = "Modal phase") +
    ggplot2::scale_colour_gradient(low = "#c0392b", high = "#e8e8e8", limits = c(0, 1),
                                   name = "Stability") +
    ggplot2::scale_x_datetime() +
    ggplot2::scale_y_continuous(breaks = seq_along(levels(factor(loc$id_x_field))),
                                labels = levels(factor(loc$id_x_field))) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
}
