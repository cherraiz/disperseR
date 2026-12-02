#' Correct the classification by hand
#'
#' @description Applies manual corrections to a classified \code{disperseR} object and
#'   reclassifies the movements, so that each correction also updates the phases that depend on
#'   it. The corrections are kept in \code{$edits} and can be applied again to another
#'   classification of the same data, for example after changing the parameters.
#'
#' @details
#' Each correction applies to the locations of one individual between \code{from} and
#' \code{to} (both included). Four actions are available:
#' \describe{
#'   \item{\code{"not_arp"}}{The locations are not an ARP; they become part of a movement.
#'     Linking never turns them back into an ARP.}
#'   \item{\code{"arp"}}{The locations are an ARP. With \code{value = "new"} (default) they form
#'     a new area. With \code{value} set to a time, they join the area where the individual was
#'     at that time. An area set with \code{"new"} is not linked automatically to other areas;
#'     use \code{"merge"} to join it to one. Setting part of an existing ARP as \code{"new"}
#'     splits it.}
#'   \item{\code{"merge"}}{The area where the individual was at time \code{from} and the area
#'     where it was at time \code{to} are the same area.}
#'   \item{\code{"phase"}}{The locations get the phase given in \code{value} (\code{"ARP"},
#'     \code{"Type 0"}, \code{"Type 1"}, \code{"Type 2"}, \code{"Type 3"} or
#'     \code{"Type 2 or Type 1"}). This only changes the label and does not update other phases;
#'     use it for cases the rules cannot produce.}
#' }
#' After the corrections of areas (\code{"not_arp"}, \code{"arp"} and \code{"merge"}),
#' \code{\link{link.arp}()} and \code{\link{class.mov}()} are run again with the arguments stored
#' in \code{$params}, so the movements before and after a corrected area are reclassified. Then
#' all \code{"phase"} corrections are applied.
#'
#' Times can be POSIXct values or character strings such as \code{"2024-03-26 06:00"}, read in
#' the time zone of the data. The cluster summaries (\code{cluster_summary},
#' \code{arp_clusters}) still describe the automatic clusters of \code{get.arp()}.
#'
#' @param data An object of class \code{disperseR} returned by \code{class.mov()} (or by a
#'   previous call to \code{reclass.disperseR()}).
#' @param edits Optional data.frame of corrections with columns \code{action}, \code{ID},
#'   \code{from}, \code{to} and, optionally, \code{value} and \code{comment}. For example, the
#'   \code{$edits} element of another corrected object.
#' @param action,ID,from,to,value,comment A single correction, as an alternative to
#'   \code{edits}. See Details.
#'
#' @return The \code{disperseR} object with the new classification in \code{phase}, the
#'   automatic one in \code{phase_auto}, \code{edited} (\code{TRUE} for locations changed by
#'   hand), \code{arp_manual} (\code{TRUE}/\code{FALSE} for locations set as ARP or not ARP by
#'   hand), and the corrections in \code{$edits}.
#' @examples
#' eps <- get.epsilon(sim_states)
#' arp <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
#' mov <- class.mov(link.arp(arp, thres = 24 * 3600))
#'
#' # A daytime rest of M01 is not part of its second area
#' mov2 <- reclass.disperseR(mov, action = "not_arp", ID = "M01",
#'                           from = "2024-03-26 06:00", to = "2024-03-26 18:30",
#'                           comment = "Rest before arrival")
#' mov2$edits
#' table(mov2$data$phase_auto[mov2$data$edited], mov2$data$phase[mov2$data$edited])
#'
#' # The two areas of M01 are the same area: its movements become loops
#' mov3 <- reclass.disperseR(mov, action = "merge", ID = "M01",
#'                           from = "2024-03-10 12:00", to = "2024-03-30 12:00")
#' phase.summary(mov3)[phase.summary(mov3)$ID == "M01", c("phase", "start", "end")]
#'
#' # Apply the same corrections to another classification
#' mov4 <- class.mov(link.arp(get.arp(sim_states, epsilon = eps, delta.days = 2,
#'                                    pct.state1 = 0.2, delta.method = "presence"),
#'                            thres = 24 * 3600))
#' mov4 <- reclass.disperseR(mov4, edits = mov3$edits)
#' @export
reclass.disperseR <- function(data,
                              edits = NULL,
                              action = NULL,
                              ID = NULL,
                              from = NULL,
                              to = NULL,
                              value = NA,
                              comment = NA) {

  # Checks / Comprobaciones
  if (!inherits(data, "disperseR") || !"data" %in% names(data)) {
    stop("'data' must be an object of class 'disperseR'.")
  }
  pr <- data$params
  if (is.null(pr$link.arp) || is.null(pr$class.mov)) {
    stop("'data' must come from link.arp() and class.mov() of disperseR 0.2.0 or later, ",
         "which store the arguments used in $params.")
  }
  d <- as.data.frame(data$data)
  id.col <- pr$link.arp$id.col
  time.col <- pr$link.arp$time.col
  if (!"phase" %in% names(d)) stop("Run class.mov() before correcting the classification.")
  tz <- attr(d[[time.col]], "tzone")
  tz <- if (is.null(tz) || tz[1] == "") "" else tz[1]

  # Corrections as a table / Correcciones como tabla
  if (is.null(edits)) {
    if (is.null(action)) stop("Provide either 'edits' or 'action', 'ID', 'from' and 'to'.")
    edits <- data.frame(action = action, ID = ID, from = from, to = to,
                        value = value, comment = comment, stringsAsFactors = FALSE)
  }
  edits <- .check_edits(edits, d, id.col, tz)
  if (nrow(edits) == 0) return(data)

  # Automatic classification and manual flags / Clasificación automática y marcas manuales
  if (!"phase_auto" %in% names(d)) d$phase_auto <- d$phase
  if (!"edited" %in% names(d)) d$edited <- FALSE
  if (!"arp_manual" %in% names(d)) d$arp_manual <- NA

  ids_chr <- as.character(d[[id.col]])
  tt <- d[[time.col]]

  # Area of the individual at a given time: cluster of the nearest ARP location, if the
  # individual was in an ARP at that time
  # Área del individuo en un momento: grupo de la localización ARP más cercana, si el
  # individuo estaba en una ARP en ese momento
  area_at <- function(id, t, what) {
    rows <- which(ids_chr == id)
    nearest <- rows[which.min(abs(as.numeric(tt[rows]) - as.numeric(t)))]
    if (!identical(d$phase[nearest], "ARP") && !isTRUE(d$arp[nearest])) {
      stop(sprintf("'%s' (%s) is not in an ARP of individual '%s'.",
                   what, format(t, tz = tz, usetz = TRUE), id))
    }
    arp_rows <- rows[d$arp[rows] %in% TRUE]
    arp_rows[which.min(abs(as.numeric(tt[arp_rows]) - as.numeric(t)))]
  }

  # 1. Corrections of areas / Correcciones de áreas
  area_edits <- edits[edits$action != "phase", , drop = FALSE]
  for (k in seq_len(nrow(area_edits))) {
    e <- area_edits[k, ]
    sel <- ids_chr == e$ID & tt >= e$from & tt <= e$to

    if (e$action == "merge") {
      i1 <- area_at(e$ID, e$from, "from")
      i2 <- area_at(e$ID, e$to, "to")
      c1 <- d$cluster_id[i1]
      c2 <- d$cluster_id[i2]
      if (c1 != c2) {
        same <- ids_chr == e$ID & d$cluster_id == c2
        d$cluster_id[same] <- c1
        d$edited[same] <- TRUE
      }
      next
    }

    if (!any(sel)) {
      warning(sprintf("No locations of '%s' between %s and %s; correction skipped.", e$ID,
                      format(e$from, tz = tz), format(e$to, tz = tz)), call. = FALSE)
      next
    }

    if (e$action == "not_arp") {
      d$arp[sel] <- FALSE
      d$arp_manual[sel] <- FALSE
    } else if (e$action == "arp") {
      if (is.na(e$value) || e$value == "new") {
        cl <- max(c(0, d$cluster_id[ids_chr == e$ID]), na.rm = TRUE) + 1
      } else {
        cl <- d$cluster_id[area_at(e$ID, .as_time(e$value, tz), "value")]
      }
      d$cluster_id[sel] <- cl
      d$arp[sel] <- TRUE
      d$arp_manual[sel] <- TRUE
    }
    d$edited[sel] <- TRUE
  }

  # 2. Link and classify again with the stored arguments
  # 2. Enlazar y clasificar de nuevo con los argumentos guardados
  if (nrow(area_edits) > 0) {
    downstream <- intersect(c("linked_clusters", "arp_link", "phase", "within_arp_hull",
                              "arp_cluster"), names(d))
    d[downstream] <- NULL
    obj <- data
    obj$data <- d
    obj <- withCallingHandlers({
      obj <- link.arp(obj, thres = pr$link.arp$thres, time.col = time.col, id.col = id.col)
      class.mov(obj, id.col = pr$class.mov$id.col, time.col = pr$class.mov$time.col,
                establish = pr$class.mov$establish,
                establish.days = pr$class.mov$establish.days,
                arp.links = pr$class.mov$arp.links)
    }, warning = function(w) {
      # Areas split by hand touch each other without a monitoring gap
      # Las áreas separadas a mano se tocan sin un hueco de seguimiento
      if (grepl("Multiple linked cluster IDs", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    })
  } else {
    obj <- data
    obj$data <- d
  }

  # 3. Labels set by hand, old and new / 3. Etiquetas a mano, antiguas y nuevas
  all_edits <- rbind(if (!is.null(data$edits)) data$edits, edits)
  phase_edits <- all_edits[all_edits$action == "phase", , drop = FALSE]
  if (nrow(phase_edits) > 0) {
    od <- obj$data
    o_ids <- as.character(od[[id.col]])
    o_tt <- od[[time.col]]
    for (k in seq_len(nrow(phase_edits))) {
      e <- phase_edits[k, ]
      sel <- o_ids == e$ID & o_tt >= e$from & o_tt <= e$to
      if (!any(sel)) {
        warning(sprintf("No locations of '%s' between %s and %s; correction skipped.", e$ID,
                        format(e$from, tz = tz), format(e$to, tz = tz)), call. = FALSE)
        next
      }
      od$phase[sel] <- e$value
      od$edited[sel] <- TRUE
    }
    obj$data <- od
  }

  obj$edits <- all_edits
  rownames(obj$edits) <- NULL
  class(obj) <- unique(c("disperseR", class(obj)))
  obj
}


# Validate and standardise a table of corrections
# Validar y normalizar una tabla de correcciones
.check_edits <- function(edits, d, id.col, tz) {
  if (!is.data.frame(edits)) stop("'edits' must be a data.frame.")
  edits <- as.data.frame(edits, stringsAsFactors = FALSE)
  needed <- c("action", "ID", "from", "to")
  missing_cols <- setdiff(needed, names(edits))
  if (length(missing_cols) > 0) {
    stop("'edits' must have the columns: ", paste(needed, collapse = ", "),
         ". Missing: ", paste(missing_cols, collapse = ", "), ".")
  }
  if (!"value" %in% names(edits)) edits$value <- NA_character_
  if (!"comment" %in% names(edits)) edits$comment <- NA_character_
  edits <- edits[, c("action", "ID", "from", "to", "value", "comment")]

  edits$action <- as.character(edits$action)
  edits$ID <- as.character(edits$ID)
  edits$value <- as.character(edits$value)
  edits$comment <- as.character(edits$comment)
  edits$from <- .as_time(edits$from, tz)
  edits$to <- .as_time(edits$to, tz)

  actions <- c("not_arp", "arp", "merge", "phase")
  bad <- setdiff(edits$action, actions)
  if (length(bad) > 0) {
    stop("Unknown action: ", paste(bad, collapse = ", "), ". Use one of: ",
         paste(actions, collapse = ", "), ".")
  }
  unknown_ids <- setdiff(edits$ID, as.character(d[[id.col]]))
  if (length(unknown_ids) > 0) {
    stop("Individuals not found in the data: ", paste(unknown_ids, collapse = ", "), ".")
  }
  if (anyNA(edits$from) || anyNA(edits$to)) {
    stop("'from' and 'to' must be valid times.")
  }
  # Intervals in time order (not for merge) / Intervalos en orden temporal (salvo merge)
  swap <- edits$action != "merge" & edits$from > edits$to
  if (any(swap)) {
    tmp <- edits$from[swap]
    edits$from[swap] <- edits$to[swap]
    edits$to[swap] <- tmp
  }
  phases <- c("ARP", "Type 0", "Type 1", "Type 2", "Type 3", "Type 2 or Type 1")
  bad_phase <- edits$action == "phase" & !edits$value %in% phases
  if (any(bad_phase)) {
    stop("For action 'phase', 'value' must be one of: ", paste(phases, collapse = ", "), ".")
  }
  arp_ref <- edits$action == "arp" & !is.na(edits$value) & edits$value != "new"
  if (any(arp_ref) && anyNA(.as_time(edits$value[arp_ref], tz))) {
    stop("For action 'arp', 'value' must be \"new\" or a valid time.")
  }
  edits
}


# Times from POSIXct or character / Tiempos desde POSIXct o texto
.as_time <- function(x, tz) {
  if (inherits(x, "POSIXct")) return(x)
  out <- suppressWarnings(as.POSIXct(as.character(x), tz = tz,
                                     tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M",
                                                    "%Y/%m/%d %H:%M:%OS", "%Y/%m/%d %H:%M",
                                                    "%Y-%m-%d", "%Y/%m/%d"),
                                     optional = TRUE))
  out
}
