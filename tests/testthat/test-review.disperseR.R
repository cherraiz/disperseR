test_that("separate selected periods give one correction each", {
  d <- data.frame(time = as.POSIXct("2024-01-01", tz = "UTC") + (0:9) * 3600,
                  .sel = c(FALSE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE))
  e <- .selection_to_edits(d, "time", "A", "not_arp", NA_character_, NA_character_)
  expect_equal(nrow(e), 3)
  expect_equal(e$from, d$time[c(2, 6, 10)])
  expect_equal(e$to, d$time[c(3, 8, 10)])
})

test_that("the review app selects, corrects and undoes", {
  skip_if_not_installed("shiny")
  mov <- run_pipeline()$mov
  app <- .review_app(mov)
  t_utc <- function(x) as.numeric(as.POSIXct(x, tz = "UTC"))

  shiny::testServer(app, {
    session$setInputs(id = "M01", select_mode = "segment", action = "phase",
                      phase_value = "Type 2", comment = "")
    # Clicking the loop of M01 on the timeline selects the whole loop
    # Un clic en el bucle de M01 en la línea temporal selecciona todo el bucle
    session$setInputs(tl_click = list(x = t_utc("2024-04-03 12:00")))
    expect_length(selected(), 72)
    session$setInputs(apply = 1)
    expect_equal(nrow(current()$edits), 1)
    d <- as.data.frame(current()$data)
    loop <- d$ID == "M01" & d$time >= as.POSIXct("2024-04-02 19:00", tz = "UTC") &
      d$time <= as.POSIXct("2024-04-05 18:30", tz = "UTC")
    expect_true(all(d$phase[loop] == "Type 2"))
    expect_length(selected(), 0)

    # Merge the two areas / Unir las dos áreas
    a <- areas()
    expect_length(a, 2)
    session$setInputs(action = "merge", merge_1 = unname(a[1]), merge_2 = unname(a[2]),
                      apply = 2)
    expect_equal(nrow(current()$edits), 2)
    ph <- phase.summary(current())
    expect_false(any(ph$phase[ph$ID == "M01"] == "Type 3"))

    # Undo / Deshacer
    session$setInputs(undo = 1)
    expect_equal(nrow(current()$edits), 1)

    # Brushing the timeline / Arrastrar sobre la línea temporal
    session$setInputs(select_mode = "loc",
                      tl_brush = list(xmin = t_utc("2024-03-25 19:30"),
                                      xmax = t_utc("2024-03-26 08:30")))
    expect_length(selected(), 13)
    session$setInputs(action = "not_arp", apply = 3)
    d <- as.data.frame(current()$data)
    sel <- d$ID == "M01" & d$time >= as.POSIXct("2024-03-26 06:00", tz = "UTC") &
      d$time <= as.POSIXct("2024-03-26 08:30", tz = "UTC")
    expect_true(all(d$phase[sel] == "Type 2"))
  })
})

test_that("review.disperseR() checks its arguments", {
  skip_if_not_installed("shiny")
  mov <- run_pipeline()$mov
  expect_error(review.disperseR(mov, viewer = "tab"), "viewer")
  expect_error(.review_app(mov, ids = "X99"), "not found")
  old <- mov
  old$params <- NULL
  expect_error(.review_app(old), "0.2.0")
})
