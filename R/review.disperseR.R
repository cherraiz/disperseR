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
#' \strong{Navigating.} The map and the timeline are interactive: the mouse wheel zooms in and
#' out, a double click returns to the whole track, and the toolbar above each plot offers pan,
#' box and lasso selection. Hovering over a location shows its time and phase.
#'
#' \strong{Information to decide.} Below the timeline, the net squared displacement (NSD) from
#' the first location of the individual is shown on the same time axis: a plateau
#' corresponds to a stay in an area, a rise to a movement away, and a rise followed by a return
#' to a loop. Coordinates are assumed to be in metres, so the NSD is in km\eqn{^2}. The tabs
#' below show the phases (with their areas, duration, number of locations and displacement), the
#' areas (first and last location, duration, presence as in \code{\link{get.arp}()}, number of
#' visits and of locations), the corrections made, and, on request, the variogram of the selected
#' locations: if the semi-variance levels off, the animal stays in an area (range residency); if
#' it keeps increasing, it is moving away.
#'
#' \strong{Selecting.} With \emph{Locations}, drag a box (or a lasso) on the map, or a time
#' window on the timeline, or click a single location. With \emph{Phase segment}, click a
#' location to select the whole phase it belongs to (for example a movement). With
#' \emph{Whole area}, click an ARP location to select all the locations of that area.
#'
#' \strong{Correcting.} The corrections are those of \code{reclass.disperseR()}: \emph{Not ARP},
#' \emph{New ARP area}, \emph{Join to area} (the selection becomes part of an existing area),
#' \emph{Merge two areas} (chosen from the lists, no selection needed) and \emph{Set phase}.
#' A selection made of several separate periods produces one correction per period.
#' \emph{Undo} removes the last correction.
#'
#' The corrections are stored in \code{$edits} of the returned object, so they can be saved
#' (for example with \code{write.csv()}) and applied again with \code{reclass.disperseR()}.
#' This function needs the packages \pkg{shiny} and \pkg{plotly}.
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
#' if (interactive() && requireNamespace("shiny", quietly = TRUE) &&
#'     requireNamespace("plotly", quietly = TRUE)) {
#'   eps <- get.epsilon(sim_states)
#'   arp <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
#'   mov <- class.mov(link.arp(arp, thres = 24 * 3600))
#'   mov_ed <- review.disperseR(mov)
#'   mov_ed$edits
#' }
#' @export
review.disperseR <- function(data, ids = NULL, viewer = "pane") {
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

  for (pkg in c("shiny", "plotly")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("review.disperseR() needs the package '", pkg, "'. Install it with ",
           "install.packages(\"", pkg, "\").")
    }
  }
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
  phase_levels <- c("ARP", "Type 0", "Type 1", "Type 2", "Type 3", "Undetermined")

  ui <- shiny::fluidPage(
    shiny::tags$style(shiny::HTML(
      paste("body {font-size: 14px;} .well {padding: 10px;} h4 {margin-top: 6px;}",
            ".tab-content td, .tab-content th {white-space: nowrap;}"))),
    # After Done or Cancel: replace the page with a message and try to close it
    # Tras Done o Cancel: sustituir la página por un mensaje e intentar cerrarla
    shiny::tags$script(shiny::HTML(paste(
      "Shiny.addCustomMessageHandler('review_closed', function(msg) {",
      "  document.body.innerHTML = '<div style=\"margin: 60px auto; max-width: 520px;\">' +",
      "    '<h3>Review finished</h3><p>' + msg.text + '</p>' +",
      "    '<p>You can close this window.</p></div>';",
      "  var s = document.createElement('style');",
      "  s.innerHTML = '#shiny-disconnected-overlay {display: none !important;}';",
      "  document.head.appendChild(s);",
      "  setTimeout(function() { window.close(); }, 500);",
      "});", sep = "\n"))),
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
        shiny::helpText("Mouse wheel: zoom. Double click: whole track. ",
                        "Drag: select. Hover: time and phase."),
        plotly::plotlyOutput("map", height = "420px"),
        plotly::plotlyOutput("timeline", height = "300px"),
        shiny::tabsetPanel(
          shiny::tabPanel("Phases", shiny::tableOutput("phases")),
          shiny::tabPanel("Areas", shiny::tableOutput("areas_table")),
          shiny::tabPanel(
            "Variogram",
            shiny::helpText("Semi-variance of the selected locations against the time lag. ",
                            "If it levels off, the animal stays in an area (range residency); ",
                            "if it keeps increasing, the animal is moving away. ",
                            "Use a continuous period of several days."),
            shiny::actionButton("vg_go", "Variogram of the selection", class = "btn-sm"),
            shiny::textOutput("vg_info"),
            plotly::plotlyOutput("variogram", height = "260px")),
          shiny::tabPanel("Corrections", shiny::tableOutput("edits"))
        )
      )
    )
  )

  server <- function(input, output, session) {

    current <- shiny::reactiveVal(data)
    history <- shiny::reactiveVal(list())
    selected <- shiny::reactiveVal(numeric(0))   # time_s of selected locations
    sel_rev <- shiny::reactiveVal(0)             # clears the selection box in the plots

    set_selected <- function(times) {
      selected(times)
      sel_rev(shiny::isolate(sel_rev()) + 1)
    }

    # Locations of the individual, in time order / Localizaciones del individuo, en orden
    ind_data <- shiny::reactive({
      d <- as.data.frame(current()$data)
      d <- d[as.character(d[[id.col]]) == input$id, , drop = FALSE]
      d <- d[order(d$time_s), , drop = FALSE]
      blk <- paste(d$phase, ifelse(d$phase == "ARP", d$linked_clusters, ""))
      d$.block <- cumsum(c(TRUE, blk[-1] != blk[-length(blk)]))
      d$.sel <- d$time_s %in% selected()
      d$.label <- paste0(format(d[[time.col]], "%d %b %H:%M", tz = tz), "<br>", d$phase)
      # Net squared displacement from the first location, in km2 (coordinates in metres)
      # Desplazamiento cuadrático neto desde la primera localización, en km2 (coordenadas en m)
      d$.nsd <- if (nrow(d) > 0) ((d$x - d$x[1])^2 + (d$y - d$y[1])^2) / 1e6 else numeric(0)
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

    # Zoom of each plot, kept when the plots are drawn again
    # Zoom de cada gráfico, que se mantiene al redibujarlos
    zoom <- shiny::reactiveValues(map = NULL, tl = NULL)
    read_zoom <- function(r, axes) {
      if (is.null(r)) return("keep")
      if (isTRUE(r[["xaxis.autorange"]])) return(NULL)
      if (is.null(r[["xaxis.range[0]"]])) return("keep")
      out <- list(x = c(r[["xaxis.range[0]"]], r[["xaxis.range[1]"]]))
      if ("y" %in% axes && !is.null(r[["yaxis.range[0]"]])) {
        out$y <- c(r[["yaxis.range[0]"]], r[["yaxis.range[1]"]])
      }
      # NSD axis of the timeline / Eje del NSD de la línea temporal
      if ("y2" %in% axes && !is.null(r[["yaxis2.range[0]"]])) {
        out$y2 <- c(r[["yaxis2.range[0]"]], r[["yaxis2.range[1]"]])
      }
      out
    }
    shiny::observeEvent(plotly::event_data("plotly_relayout", source = "map"), {
      z <- read_zoom(plotly::event_data("plotly_relayout", source = "map"), c("x", "y"))
      if (!identical(z, "keep")) zoom$map <- z
    })
    shiny::observeEvent(plotly::event_data("plotly_relayout", source = "tl"), {
      z <- read_zoom(plotly::event_data("plotly_relayout", source = "tl"), c("x", "y2"))
      if (!identical(z, "keep")) zoom$tl <- z
    })
    
    vg_res <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$id, {
      zoom$map <- NULL
      zoom$tl <- NULL
      set_selected(numeric(0))
      vg_res(NULL)
    })
    shiny::observeEvent(input$clear, set_selected(numeric(0)))

    # Selection with a box or lasso, on the map or the timeline
    # Selección con caja o lazo, en el mapa o en la línea temporal
    selected_keys <- function(ev) {
      if (is.null(ev) || length(ev) == 0 || is.null(ev$key)) return(numeric(0))
      k <- suppressWarnings(as.numeric(unlist(ev$key)))
      k[!is.na(k)]
    }
    shiny::observeEvent(plotly::event_data("plotly_selected", source = "map"), {
      k <- selected_keys(plotly::event_data("plotly_selected", source = "map"))
      if (length(k) > 0) set_selected(intersect(k, ind_data()$time_s))
    })
    shiny::observeEvent(plotly::event_data("plotly_selected", source = "tl"), {
      k <- selected_keys(plotly::event_data("plotly_selected", source = "tl"))
      if (length(k) > 0) set_selected(intersect(k, ind_data()$time_s))
    })

    # Selection by clicking / Selección con clic
    select_from <- function(key) {
      d <- ind_data()
      i <- match(key, d$time_s)
      if (length(i) == 0 || is.na(i)) return(invisible())
      if (input$select_mode == "loc") {
        set_selected(d$time_s[i])
      } else if (input$select_mode == "area" && d$phase[i] == "ARP") {
        set_selected(d$time_s[d$phase == "ARP" & d$linked_clusters == d$linked_clusters[i]])
      } else {
        set_selected(d$time_s[d$.block == d$.block[i]])
      }
    }
    shiny::observeEvent(plotly::event_data("plotly_click", source = "map"), {
      k <- selected_keys(plotly::event_data("plotly_click", source = "map"))
      if (length(k) > 0) select_from(k[1])
    })
    shiny::observeEvent(plotly::event_data("plotly_click", source = "tl"), {
      k <- selected_keys(plotly::event_data("plotly_click", source = "tl"))
      if (length(k) > 0) select_from(k[1])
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
      set_selected(numeric(0))
      shiny::updateTextInput(session, "comment", value = "")
    })

    shiny::observeEvent(input$undo, {
      h <- history()
      if (length(h) == 0) return()
      current(h[[length(h)]])
      history(h[-length(h)])
      set_selected(numeric(0))
    })

    # Tell the page the app has stopped, so it does not look frozen
    # Avisar a la página de que la app ha terminado, para que no parezca colgada
    close_app <- function(value, text) {
      session$sendCustomMessage("review_closed", list(text = text))
      shiny::stopApp(value)
    }
    shiny::observeEvent(input$done, close_app(
      current(), "The corrected object has been returned to R."))
    shiny::observeEvent(input$cancel, close_app(
      data, "Cancelled: the original object has been returned to R, without corrections."))

    pal <- .phase_palette

    # Map / Mapa
    output$map <- plotly::renderPlotly({
      d <- ind_data()
      s <- d[d$.sel, , drop = FALSE]
      lev <- phase_levels[phase_levels %in% d$phase]
      d$phase <- factor(d$phase, levels = lev)
      zm <- shiny::isolate(zoom$map)
      p <- plotly::plot_ly(source = "map", colors = unname(pal[lev]))
      p <- plotly::add_paths(p, data = d, x = ~x, y = ~y, hoverinfo = "none",
                             line = list(color = "#c8c8c8", width = 1), showlegend = FALSE)
      p <- plotly::add_markers(p, data = d, x = ~x, y = ~y, key = ~time_s, color = ~phase,
                               text = ~.label, hoverinfo = "text",
                               marker = list(size = 6))
      if (nrow(s) > 0) {
        p <- plotly::add_markers(p, data = s, x = ~x, y = ~y, hoverinfo = "none",
                                 showlegend = FALSE, inherit = FALSE,
                                 marker = list(size = 12, color = "rgba(0,0,0,0)",
                                               line = list(color = "black", width = 2)))
      }
      p <- plotly::layout(p, title = list(text = input$id, x = 0.02),
                          dragmode = "select", font = list(size = 13),
                          xaxis = c(list(title = ""), if (!is.null(zm$x)) list(range = zm$x)),
                          yaxis = c(list(title = "", scaleanchor = "x"),
                                    if (!is.null(zm$y)) list(range = zm$y)),
                          legend = list(title = list(text = "")),
                          uirevision = input$id, selectionrevision = sel_rev(),
                          margin = list(t = 40))
      p <- plotly::config(p, scrollZoom = TRUE, displaylogo = FALSE, doubleClick = "autosize",
                          modeBarButtonsToRemove = c("toImage", "resetScale2d",
                                                     "hoverClosestCartesian",
                                                     "hoverCompareCartesian"))
      plotly::event_register(plotly::event_register(plotly::event_register(
        p, "plotly_selected"), "plotly_click"), "plotly_relayout")
    })

    # Timeline and NSD, sharing the time axis / Línea temporal y NSD, con el mismo eje temporal
    output$timeline <- plotly::renderPlotly({
      d <- ind_data()
      s <- d[d$.sel, , drop = FALSE]
      lev <- phase_levels[phase_levels %in% d$phase]
      d$phase <- factor(d$phase, levels = lev)
      d$t <- d[[time.col]]
      s$t <- s[[time.col]]
      d$.label_nsd <- paste0(d$.label, "<br>NSD: ", signif(d$.nsd, 3), " km\u00b2")
      zt <- shiny::isolate(zoom$tl)
      # Phases as a strip / Fases como una banda
      p1 <- plotly::plot_ly(source = "tl", colors = unname(pal[lev]))
      p1 <- plotly::add_markers(p1, data = d, x = ~t, y = 1, key = ~time_s, color = ~phase,
                                text = ~.label, hoverinfo = "text",
                                showlegend = FALSE,
                                marker = list(symbol = "square", size = 18))
      if (nrow(s) > 0) {
        p1 <- plotly::add_markers(p1, data = s, x = ~t, y = 1.75, hoverinfo = "none",
                                  showlegend = FALSE, inherit = FALSE,
                                  marker = list(symbol = "square", size = 8, color = "black"))
      }
      # Net squared displacement / Desplazamiento cuadrático neto
      p2 <- plotly::plot_ly(source = "tl", colors = unname(pal[lev]))
      p2 <- plotly::add_lines(p2, data = d, x = ~t, y = ~.nsd, hoverinfo = "none",
                              line = list(color = "#c8c8c8", width = 1), showlegend = FALSE)
      p2 <- plotly::add_markers(p2, data = d, x = ~t, y = ~.nsd, key = ~time_s,
                                color = ~phase, text = ~.label_nsd, hoverinfo = "text",
                                showlegend = FALSE, marker = list(size = 5))
      if (nrow(s) > 0) {
        p2 <- plotly::add_markers(p2, data = s, x = ~t, y = ~.nsd, hoverinfo = "none",
                                  showlegend = FALSE, inherit = FALSE,
                                  marker = list(size = 9, color = "rgba(0,0,0,0)",
                                                line = list(color = "black", width = 1.5)))
      }
      p <- plotly::subplot(p1, p2, nrows = 2, heights = c(0.3, 0.7), shareX = TRUE)
      p <- plotly::layout(p, dragmode = "select", selectdirection = "h",
                          font = list(size = 13),
                          xaxis = c(list(title = "", type = "date"),
                                    if (!is.null(zt$x)) list(range = zt$x)),
                          yaxis = list(title = "", range = c(0.4, 2.1), fixedrange = TRUE,
                                       showticklabels = FALSE, showgrid = FALSE,
                                       zeroline = FALSE),
                          yaxis2 = c(list(title = "NSD (km\u00b2)", rangemode = "tozero"),
                                     if (!is.null(zt$y2)) list(range = zt$y2)),
                          uirevision = input$id, selectionrevision = sel_rev(),
                          margin = list(t = 28, b = 30))
      p <- plotly::config(p, scrollZoom = TRUE, displaylogo = FALSE, doubleClick = "autosize",
                          modeBarButtonsToRemove = c("toImage", "resetScale2d", "lasso2d",
                                                     "hoverClosestCartesian",
                                                     "hoverCompareCartesian"))
      plotly::event_register(plotly::event_register(plotly::event_register(
        p, "plotly_selected"), "plotly_click"), "plotly_relayout")
    })

    output$phases <- shiny::renderTable({
      ph <- phase.summary(current())
      ph <- ph[as.character(ph[[id.col]]) == input$id, , drop = FALSE]
      areas_txt <- ifelse(ph$phase == "ARP", ph$arp,
                          paste(ifelse(is.na(ph$from), "start", ph$from), "->",
                                ifelse(is.na(ph$to), "end", ph$to)))
      data.frame(Phase = ph$phase, Areas = areas_txt,
                 Start = format(ph$start, "%d %b %H:%M", tz = tz),
                 End = format(ph$end, "%d %b %H:%M", tz = tz),
                 Days = round(ph$duration_days, 1),
                 Locations = as.integer(ph$n_locations),
                 `Displacement (km)` = round(ph$displacement_km, 1),
                 check.names = FALSE)
    }, digits = 1)

    output$areas_table <- shiny::renderTable({
      a <- .area_summary(ind_data(), time.col)
      if (nrow(a) == 0) return(data.frame(Areas = "No ARP areas."))
      data.frame(Area = a$area,
                 First = format(a$first, "%d %b %H:%M", tz = tz),
                 Last = format(a$last, "%d %b %H:%M", tz = tz),
                 `Duration (days)` = round(a$duration_days, 1),
                 `Presence (days)` = round(a$presence_days, 1),
                 Visits = a$visits, Locations = a$n_locations,
                 check.names = FALSE)
    }, digits = 1)

    # Variogram of the selection / Variograma de la selección
    shiny::observeEvent(input$vg_go, {
      d <- ind_data()
      s <- d[d$.sel, , drop = FALSE]
      if (nrow(s) < 10) {
        vg_res(list(msg = "Select at least 10 locations first."))
        return()
      }
      vg <- .svf(s$time_s, s$x, s$y)
      if (nrow(vg) == 0) {
        vg_res(list(msg = "The selection is too short for a variogram."))
        return()
      }
      vg_res(list(vg = vg,
                  msg = paste0("Variogram of ", nrow(s), " locations, ",
                               format(min(s[[time.col]]), "%d %b %H:%M", tz = tz), " to ",
                               format(max(s[[time.col]]), "%d %b %H:%M", tz = tz), ".")))
    })

    output$vg_info <- shiny::renderText({
      r <- vg_res()
      if (is.null(r)) "" else r$msg
    })

    output$variogram <- plotly::renderPlotly({
      r <- vg_res()
      shiny::req(r, r$vg, nrow(r$vg) > 0)
      p <- plotly::plot_ly(r$vg, x = ~lag_days, y = ~svf_km2, type = "scatter",
                           mode = "lines+markers", hoverinfo = "text",
                           text = ~paste0("Lag: ", signif(lag_days, 3), " days<br>",
                                          "Semi-variance: ", signif(svf_km2, 3), " km\u00b2<br>",
                                          "Pairs: ", n_pairs),
                           line = list(color = "#4d4d4d"), marker = list(color = "#4d4d4d"))
      p <- plotly::layout(p, font = list(size = 13),
                          xaxis = list(title = "Time lag (days)", rangemode = "tozero"),
                          yaxis = list(title = "Semi-variance (km\u00b2)", rangemode = "tozero"),
                          margin = list(t = 20))
      plotly::config(p, displaylogo = FALSE, modeBarButtonsToRemove = list("toImage"))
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


# Summary of the ARP areas of one individual (locations in time order)
# Resumen de las áreas ARP de un individuo (localizaciones en orden temporal)
.area_summary <- function(d, time.col) {
  empty <- data.frame(area = character(0), first = as.POSIXct(character(0)),
                      last = as.POSIXct(character(0)), duration_days = numeric(0),
                      presence_days = numeric(0), visits = integer(0),
                      n_locations = integer(0))
  if (nrow(d) == 0) return(empty)
  d <- d[order(d$time_s), , drop = FALSE]
  in_arp <- d$phase == "ARP" & !is.na(d$linked_clusters)
  if (!any(in_arp)) return(empty)
  area <- ifelse(in_arp, d$linked_clusters, NA_character_)
  # Time to the next location, counted when both are in the same area
  # Tiempo hasta la siguiente localización, contado si ambas están en la misma área
  dt_next <- c(diff(d$time_s), 0)
  same_next <- c(area[-1] == area[-length(area)], FALSE)
  same_next[is.na(same_next)] <- FALSE
  # A visit is a run of consecutive locations in the same area
  # Una visita es una racha de localizaciones consecutivas en la misma área
  visit <- cumsum(c(TRUE, !same_next[-length(same_next)]))
  out <- lapply(split(seq_len(nrow(d))[in_arp], area[in_arp]), function(i) {
    data.frame(area = area[i[1]],
               first = d[[time.col]][min(i)], last = d[[time.col]][max(i)],
               duration_days = (d$time_s[max(i)] - d$time_s[min(i)]) / 86400,
               presence_days = sum(dt_next[i][same_next[i]]) / 86400,
               visits = length(unique(visit[i])),
               n_locations = length(i))
  })
  out <- do.call(rbind, out)
  out <- out[order(out$first), , drop = FALSE]
  rownames(out) <- NULL
  out
}


# Empirical semi-variance function (variogram) of a set of locations, with lags binned
# by the sampling interval, up to half of the period covered
# Semivarianza empírica (variograma) de un conjunto de localizaciones, con los intervalos
# agrupados según el intervalo de muestreo, hasta la mitad del periodo cubierto
.svf <- function(t, x, y, max_points = 5000) {
  o <- order(t)
  t <- t[o]
  x <- x[o]
  y <- y[o]
  n <- length(t)
  if (n > max_points) {
    keep <- unique(round(seq(1, n, length.out = max_points)))
    t <- t[keep]
    x <- x[keep]
    y <- y[keep]
    n <- length(t)
  }
  max_lag <- (t[n] - t[1]) / 2
  dt <- diff(t)
  width <- max(stats::median(dt[dt > 0]), max_lag / 100)
  n_bins <- floor(max_lag / width + 0.5)
  if (!is.finite(n_bins) || n_bins < 1) {
    return(data.frame(lag_days = numeric(0), svf_km2 = numeric(0), n_pairs = integer(0)))
  }
  sums <- numeric(n_bins)
  counts <- numeric(n_bins)
  for (k in seq_len(n - 1)) {
    i <- seq_len(n - k)
    lag <- t[i + k] - t[i]
    if (min(lag) > max_lag) break
    bin <- floor(lag / width + 0.5)
    ok <- bin >= 1 & bin <= n_bins
    if (!any(ok)) next
    # Per coordinate axis, as in ctmm::variogram() / Por eje de coordenadas, como en ctmm
    sv <- 0.25 * ((x[i + k] - x[i])^2 + (y[i + k] - y[i])^2)
    agg <- rowsum(sv[ok], bin[ok])
    b <- as.integer(rownames(agg))
    sums[b] <- sums[b] + agg[, 1]
    counts <- counts + tabulate(bin[ok], n_bins)
  }
  keep <- counts > 0
  data.frame(lag_days = (seq_len(n_bins) * width / 86400)[keep],
             svf_km2 = (sums / pmax(counts, 1) / 1e6)[keep],
             n_pairs = as.integer(counts[keep]))
}
