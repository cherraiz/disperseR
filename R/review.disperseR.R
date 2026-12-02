#' Review and correct the classification interactively
#'
#' @description Opens an interactive window (in the RStudio viewer or in the web browser) with
#'   the map and the timeline of each individual, coloured by phase. Locations, phase segments
#'   or whole areas can be selected with the mouse and corrected; after each correction the
#'   movements are classified again with \code{\link{reclass.disperseR}()}, so the map and the
#'   timeline show the updated phases at once. When the window is closed with \emph{Done}, the
#'   corrected object is returned, with all the corrections in \code{$edits}.
#'
#' @details
#' \strong{Selecting.} With \emph{Locations}, drag a rectangle on the map or a time window on
#' the timeline, or click a single location. With \emph{Phase segment}, click a location to
#' select the whole phase it belongs to (for example a movement). With \emph{Whole area}, click
#' an ARP location to select all the locations of that area.
#'
#' \strong{Correcting.} The corrections are those of \code{reclass.disperseR()}: \emph{Not ARP},
#' \emph{New ARP area}, \emph{Join to area} (the selection becomes part of an existing area),
#' \emph{Merge two areas} (chosen from the lists, no selection needed) and \emph{Set phase}.
#' A selection made of several separate periods produces one correction per period.
#' \emph{Undo} removes the last correction.
#'
#' The corrections are stored in \code{$edits} of the returned object, so they can be saved
#' (for example with \code{write.csv()}) and applied again with \code{reclass.disperseR()}.
#' This function needs the package \pkg{shiny}.
#'
#' @param data An object of class \code{disperseR} returned by \code{\link{class.mov}()} or
#'   \code{reclass.disperseR()}, with \code{x} and \code{y} coordinates.
#' @param ids Optional vector of individuals to review. Default is all.
#' @param viewer Character. Where to open the window: \code{"pane"} (RStudio viewer pane, the
#'   default), \code{"window"} (a separate RStudio window) or \code{"browser"}.
#'
#' @return The corrected \code{disperseR} object (or \code{data} unchanged if the window is
#'   closed with \emph{Cancel}).
#' @seealso \code{\link{reclass.disperseR}()}, \code{\link{sweep.disperseR}()}.
#' @examples
#' if (interactive() && requireNamespace("shiny", quietly = TRUE)) {
#'   eps <- get.epsilon(sim_states)
#'   arp <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
#'   mov <- class.mov(link.arp(arp, thres = 24 * 3600))
#'   mov_ed <- review.disperseR(mov)
#'   mov_ed$edits
#' }
#' @export
review.disperseR <- function(data, ids = NULL, viewer = "pane") {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("review.disperseR() needs the package 'shiny'. Install it with install.packages(\"shiny\").")
  }
  if (!viewer %in% c("pane", "window", "browser")) {
    stop("'viewer' must be 'pane', 'window' or 'browser'.")
  }
  app <- .review_app(data, ids)
  v <- switch(viewer,
              pane = shiny::paneViewer(minHeight = "maximize"),
              window = shiny::dialogViewer("disperseR review", width = 1400, height = 900),
              browser = shiny::browserViewer())
  shiny::runGadget(app, viewer = v, stopOnCancel = FALSE)
}


# Build the shiny app of review.disperseR() / Construir la app de review.disperseR()
.review_app <- function(data, ids = NULL) {

  if (!inherits(data, "disperseR") || !"data" %in% names(data)) {
    stop("'data' must be an object of class 'disperseR'.")
  }
  pr <- data$params
  if (is.null(pr$link.arp) || is.null(pr$class.mov)) {
    stop("'data' must come from link.arp() and class.mov() of disperseR 0.2.0 or later.")
  }
  id.col <- pr$link.arp$id.col
  time.col <- pr$link.arp$time.col
  d0 <- as.data.frame(data$data)
  for (col in c("phase", "linked_clusters", "x", "y", time.col)) {
    if (!col %in% names(d0)) stop(paste0("Column '", col, "' not found in the data."))
  }
  all_ids <- sort(unique(as.character(d0[[id.col]])))
  if (is.null(ids)) ids <- all_ids
  ids <- as.character(ids)
  if (!all(ids %in% all_ids)) {
    stop("Individuals not found: ", paste(setdiff(ids, all_ids), collapse = ", "))
  }
  tz <- attr(d0[[time.col]], "tzone")
  tz <- if (is.null(tz) || tz[1] == "") "" else tz[1]
  fmt <- function(t) format(t, "%Y-%m-%d %H:%M:%S", tz = tz)
  phase_levels <- c("ARP", "Type 0", "Type 1", "Type 2", "Type 3", "Type 2 or Type 1")

  ui <- shiny::fluidPage(
    shiny::tags$style(shiny::HTML(
      "body {font-size: 13px;} .well {padding: 10px;} h4 {margin-top: 6px;}")),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        width = 3,
        shiny::selectInput("id", "Individual", choices = ids),
        shiny::radioButtons("select_mode", "Select",
                            choices = c("Locations (drag or click)" = "loc",
                                        "Phase segment (click)" = "segment",
                                        "Whole area (click)" = "area")),
        shiny::textOutput("selection"),
        shiny::actionButton("clear", "Clear selection", class = "btn-sm"),
        shiny::hr(),
        shiny::radioButtons("action", "Correction",
                            choices = c("Not ARP" = "not_arp",
                                        "New ARP area" = "arp_new",
                                        "Join to area" = "arp_join",
                                        "Merge two areas" = "merge",
                                        "Set phase" = "phase")),
        shiny::conditionalPanel(
          "input.action == 'arp_join'",
          shiny::selectInput("join_area", "Area", choices = NULL)),
        shiny::conditionalPanel(
          "input.action == 'merge'",
          shiny::selectInput("merge_1", "Area", choices = NULL),
          shiny::selectInput("merge_2", "is the same as", choices = NULL)),
        shiny::conditionalPanel(
          "input.action == 'phase'",
          shiny::selectInput("phase_value", "Phase", choices = phase_levels)),
        shiny::textInput("comment", "Comment", ""),
        shiny::actionButton("apply", "Apply", class = "btn-primary"),
        shiny::actionButton("undo", "Undo"),
        shiny::hr(),
        shiny::actionButton("done", "Done", class = "btn-success"),
        shiny::actionButton("cancel", "Cancel")
      ),
      shiny::mainPanel(
        width = 9,
        shiny::plotOutput("map", height = "440px", click = "map_click",
                          brush = shiny::brushOpts("map_brush", resetOnNew = TRUE)),
        shiny::plotOutput("timeline", height = "120px", click = "tl_click",
                          brush = shiny::brushOpts("tl_brush", direction = "x",
                                                   resetOnNew = TRUE)),
        shiny::fluidRow(
          shiny::column(5, shiny::h4("Phases"), shiny::tableOutput("phases")),
          shiny::column(7, shiny::h4("Corrections"), shiny::tableOutput("edits"))
        )
      )
    )
  )

  server <- function(input, output, session) {

    current <- shiny::reactiveVal(data)
    history <- shiny::reactiveVal(list())
    selected <- shiny::reactiveVal(numeric(0))   # time_s of selected locations

    # Locations of the individual, in time order / Localizaciones del individuo, en orden
    ind_data <- shiny::reactive({
      d <- as.data.frame(current()$data)
      d <- d[as.character(d[[id.col]]) == input$id, , drop = FALSE]
      d <- d[order(d$time_s), , drop = FALSE]
      blk <- paste(d$phase, ifelse(d$phase == "ARP", d$linked_clusters, ""))
      d$.block <- cumsum(c(TRUE, blk[-1] != blk[-length(blk)]))
      d$.sel <- d$time_s %in% selected()
      d
    })

    # Areas of the individual, as a time inside each one / Áreas del individuo, como un momento
    areas <- shiny::reactive({
      d <- ind_data()
      a <- d[d$phase == "ARP" & d$arp %in% TRUE, , drop = FALSE]
      if (nrow(a) == 0) return(character(0))
      out <- vapply(split(a, a$linked_clusters), function(z) {
        fmt(z[[time.col]][ceiling(nrow(z) / 2)])
      }, character(1))
      lab <- vapply(split(a, a$linked_clusters), function(z) {
        paste0(z$linked_clusters[1], " (", format(min(z[[time.col]]), "%d %b", tz = tz),
               " - ", format(max(z[[time.col]]), "%d %b", tz = tz), ")")
      }, character(1))
      stats::setNames(out, lab)
    })

    shiny::observe({
      a <- areas()
      shiny::updateSelectInput(session, "join_area", choices = a)
      shiny::updateSelectInput(session, "merge_1", choices = a, selected = a[1])
      shiny::updateSelectInput(session, "merge_2", choices = a,
                               selected = if (length(a) > 1) a[2] else a[1])
    })

    shiny::observeEvent(input$id, selected(numeric(0)))
    shiny::observeEvent(input$clear, selected(numeric(0)))

    # Selection by brushing / Selección arrastrando
    shiny::observeEvent(input$map_brush, {
      b <- input$map_brush
      d <- ind_data()
      selected(d$time_s[d$x >= b$xmin & d$x <= b$xmax & d$y >= b$ymin & d$y <= b$ymax])
    })
    shiny::observeEvent(input$tl_brush, {
      b <- input$tl_brush
      d <- ind_data()
      selected(d$time_s[d$time_s >= b$xmin & d$time_s <= b$xmax])
    })

    # Selection by clicking / Selección con clic
    select_from <- function(i) {
      d <- ind_data()
      if (length(i) == 0) return(invisible())
      if (input$select_mode == "loc") {
        selected(d$time_s[i])
      } else if (input$select_mode == "area" && d$phase[i] == "ARP") {
        selected(d$time_s[d$phase == "ARP" & d$linked_clusters == d$linked_clusters[i]])
      } else {
        selected(d$time_s[d$.block == d$.block[i]])
      }
    }
    shiny::observeEvent(input$map_click, {
      d <- ind_data()
      cl <- input$map_click
      dist <- (d$x - cl$x)^2 + (d$y - cl$y)^2
      select_from(which.min(dist))
    })
    shiny::observeEvent(input$tl_click, {
      d <- ind_data()
      select_from(which.min(abs(d$time_s - input$tl_click$x)))
    })

    output$selection <- shiny::renderText({
      d <- ind_data()
      s <- d[d$.sel, , drop = FALSE]
      if (nrow(s) == 0) return("No locations selected.")
      paste0(nrow(s), " locations selected, ", format(min(s[[time.col]]), "%d %b %H:%M", tz = tz),
             " to ", format(max(s[[time.col]]), "%d %b %H:%M", tz = tz), ".")
    })

    # Apply a correction / Aplicar una corrección
    shiny::observeEvent(input$apply, {
      d <- ind_data()
      cmt <- if (nzchar(input$comment)) input$comment else NA_character_
      if (input$action == "merge") {
        if (is.null(input$merge_1) || is.null(input$merge_2) || input$merge_1 == input$merge_2) {
          shiny::showNotification("Choose two different areas.", type = "warning")
          return()
        }
        edits <- data.frame(action = "merge", ID = input$id, from = input$merge_1,
                            to = input$merge_2, value = NA_character_, comment = cmt)
      } else {
        if (!any(d$.sel)) {
          shiny::showNotification("Select some locations first.", type = "warning")
          return()
        }
        action <- if (input$action %in% c("arp_new", "arp_join")) "arp" else input$action
        value <- switch(input$action, arp_new = "new", arp_join = input$join_area,
                        phase = input$phase_value, NA_character_)
        if (input$action == "arp_join" && (is.null(value) || !nzchar(value))) {
          shiny::showNotification("This individual has no area to join.", type = "warning")
          return()
        }
        edits <- .selection_to_edits(d, time.col, input$id, action, value, cmt)
      }
      res <- tryCatch(suppressWarnings(reclass.disperseR(current(), edits = edits)),
                      error = function(e) e)
      if (inherits(res, "error")) {
        shiny::showNotification(conditionMessage(res), type = "error", duration = 8)
        return()
      }
      history(c(history(), list(current())))
      current(res)
      selected(numeric(0))
      shiny::updateTextInput(session, "comment", value = "")
    })

    shiny::observeEvent(input$undo, {
      h <- history()
      if (length(h) == 0) return()
      current(h[[length(h)]])
      history(h[-length(h)])
      selected(numeric(0))
    })

    shiny::observeEvent(input$done, shiny::stopApp(current()))
    shiny::observeEvent(input$cancel, shiny::stopApp(data))

    # Map / Mapa
    output$map <- shiny::renderPlot({
      d <- ind_data()
      s <- d[d$.sel, , drop = FALSE]
      ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y)) +
        ggplot2::geom_path(colour = "grey75", linewidth = 0.3) +
        ggplot2::geom_point(data = s, size = 3.2, colour = "black") +
        ggplot2::geom_point(ggplot2::aes(colour = .data$phase), size = 1.4) +
        ggplot2::scale_colour_manual(values = .phase_palette, name = NULL, drop = FALSE) +
        ggplot2::coord_equal() +
        ggplot2::labs(x = NULL, y = NULL, title = input$id) +
        ggplot2::theme_minimal(base_size = 12)
    })

    # Timeline / Línea temporal
    output$timeline <- shiny::renderPlot({
      d <- ind_data()
      dt <- c(diff(d$time_s), NA)
      med <- stats::median(dt, na.rm = TRUE)
      dt[is.na(dt) | dt > 3 * med] <- med
      d$t_end <- d$time_s + dt
      s <- d[d$.sel, , drop = FALSE]
      ggplot2::ggplot(d) +
        ggplot2::geom_rect(ggplot2::aes(xmin = .data$time_s, xmax = .data$t_end, ymin = 0,
                                        ymax = 1, fill = .data$phase)) +
        ggplot2::geom_rect(data = s, ggplot2::aes(xmin = .data$time_s, xmax = .data$t_end),
                           ymin = 1.1, ymax = 1.4, fill = "black") +
        ggplot2::scale_fill_manual(values = .phase_palette, guide = "none") +
        ggplot2::scale_x_continuous(
          breaks = function(l) pretty(l, n = 8),
          labels = function(b) format(as.POSIXct(b, origin = "1970-01-01", tz = tz), "%d %b",
                                      tz = tz)) +
        ggplot2::scale_y_continuous(limits = c(0, 1.4), breaks = NULL) +
        ggplot2::labs(x = NULL, y = NULL) +
        ggplot2::theme_minimal(base_size = 12)
    })

    output$phases <- shiny::renderTable({
      ph <- phase.summary(current())
      ph <- ph[as.character(ph[[id.col]]) == input$id, , drop = FALSE]
      data.frame(Phase = ph$phase,
                 Start = format(ph$start, "%d %b %H:%M", tz = tz),
                 End = format(ph$end, "%d %b %H:%M", tz = tz),
                 Days = round(ph$duration_days, 1))
    })

    output$edits <- shiny::renderTable({
      e <- current()$edits
      if (is.null(e) || nrow(e) == 0) return(data.frame(Corrections = "None yet."))
      data.frame(Action = e$action, ID = e$ID,
                 From = format(e$from, "%d %b %H:%M", tz = tz),
                 To = format(e$to, "%d %b %H:%M", tz = tz),
                 Value = ifelse(is.na(e$value), "", e$value),
                 Comment = ifelse(is.na(e$comment), "", e$comment))
    })
  }

  shiny::shinyApp(ui, server)
}


# One correction per run of consecutive selected locations
# Una corrección por cada racha de localizaciones seleccionadas consecutivas
.selection_to_edits <- function(d, time.col, id, action, value, comment) {
  sel <- d$.sel
  run <- cumsum(c(sel[1], sel[-1] & !sel[-length(sel)]))
  run[!sel] <- NA
  runs <- split(which(sel), run[sel])
  do.call(rbind, lapply(runs, function(r) {
    data.frame(action = action, ID = id,
               from = d[[time.col]][min(r)], to = d[[time.col]][max(r)],
               value = value, comment = comment, stringsAsFactors = FALSE)
  }))
}
