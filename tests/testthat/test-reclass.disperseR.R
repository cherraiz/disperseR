# Phases of one individual as runs (phase and linked area)
# Fases de un individuo como rachas (fase y área enlazada)
phase_runs <- function(mov, id) {
  d <- mov$data[mov$data$ID == id, ]
  rle(paste(d$phase, ifelse(d$phase == "ARP", d$linked_clusters, "")))$values
}

test_that("not_arp removes locations from an area and moves the transition", {
  mov <- run_pipeline()$mov
  m2 <- reclass.disperseR(mov, action = "not_arp", ID = "M01",
                          from = "2024-03-26 06:00", to = "2024-03-26 18:30",
                          comment = "rest before arrival")
  sel <- m2$data$ID == "M01" & m2$data$time >= as.POSIXct("2024-03-26 06:00", tz = "UTC") &
    m2$data$time <= as.POSIXct("2024-03-26 18:30", tz = "UTC")
  expect_true(all(m2$data$phase_auto[sel] == "ARP"))
  expect_true(all(m2$data$phase[sel] == "Type 2"))
  expect_true(all(m2$data$edited[sel]))
  expect_true(all(m2$data$arp_manual[sel] %in% FALSE))
  # Other individuals are unchanged / Los demás individuos no cambian
  other <- m2$data$ID != "M01"
  expect_identical(m2$data$phase[other], m2$data$phase_auto[other])
  expect_equal(nrow(m2$edits), 1)
  expect_equal(m2$edits$comment, "rest before arrival")
})

test_that("arp creates an area and the following movement is reclassified", {
  mov <- run_pipeline()$mov
  expect_equal(phase_runs(mov, "F05")[1:2], c("Type 0 ", "ARP arp_1"))
  m2 <- reclass.disperseR(mov, action = "arp", ID = "F05",
                          from = "2024-03-03 00:00", to = "2024-03-04 16:00")
  expect_equal(sub(" .*", "", sub("ARP arp_[0-9]+", "ARP", phase_runs(m2, "F05")))[1:4],
               c("Type", "ARP", "Type", "ARP"))
  ph <- phase.summary(m2)
  ph <- ph[ph$ID == "F05", ]
  expect_equal(ph$phase[1:4], c("Type 0", "ARP", "Type 2", "ARP"))
})

test_that("merge joins two areas and movements between them become loops", {
  mov <- run_pipeline()$mov
  m2 <- reclass.disperseR(mov, action = "merge", ID = "M01",
                          from = "2024-03-10 12:00", to = "2024-03-30 12:00")
  ph <- phase.summary(m2)
  ph <- ph[ph$ID == "M01" & ph$phase != "ARP", ]
  expect_equal(ph$phase, c("Type 0", "Type 1", "Type 1", "Type 1"))
  expect_length(unique(m2$data$linked_clusters[m2$data$ID == "M01" & m2$data$phase == "ARP"]), 1)
  expect_error(reclass.disperseR(mov, action = "merge", ID = "M01",
                                 from = "2024-03-23 12:00", to = "2024-03-30 12:00"),
               "not in an ARP")
})

test_that("manual not_arp is not linked again and arp 'new' splits an area", {
  mov <- run_pipeline()$mov
  # A 6-hour gap inside an area is shorter than thres, but stays a movement (a loop)
  # Un hueco de 6 horas dentro de un área es menor que thres, pero sigue siendo movimiento
  m2 <- reclass.disperseR(mov, action = "not_arp", ID = "M01",
                          from = "2024-03-10 00:00", to = "2024-03-10 06:00")
  sel <- m2$data$ID == "M01" & m2$data$time >= as.POSIXct("2024-03-10 00:00", tz = "UTC") &
    m2$data$time <= as.POSIXct("2024-03-10 06:00", tz = "UTC")
  expect_true(all(m2$data$phase[sel] == "Type 1"))
  # Split / Separar
  m3 <- reclass.disperseR(mov, action = "arp", ID = "M01",
                          from = "2024-03-14 00:00", to = "2024-03-21 21:30")
  areas <- unique(m3$data$linked_clusters[m3$data$ID == "M01" & m3$data$phase == "ARP" &
                                            m3$data$time < as.POSIXct("2024-03-22", tz = "UTC")])
  expect_length(areas, 2)
})

test_that("phase labels are forced after the reclassification and kept", {
  mov <- run_pipeline()$mov
  m2 <- reclass.disperseR(mov, action = "phase", ID = "F05",
                          from = "2024-03-14 19:00", to = "2024-03-20 06:00", value = "Type 2")
  expect_false(any(m2$data$phase == "Type 2 or Type 1" & m2$data$ID == "F05"))
  # A later correction of areas keeps the forced label / Una corrección posterior la mantiene
  m3 <- reclass.disperseR(m2, action = "not_arp", ID = "M01",
                          from = "2024-03-26 06:00", to = "2024-03-26 18:30")
  expect_false(any(m3$data$phase == "Type 2 or Type 1" & m3$data$ID == "F05"))
  expect_equal(nrow(m3$edits), 2)
  expect_identical(m3$data$phase_auto, mov$data$phase)
})

test_that("corrections can be applied again to another classification", {
  pl <- run_pipeline()
  edits <- data.frame(action = c("arp", "phase"), ID = "F05",
                      from = c("2024-03-03 00:00", "2024-03-14 19:00"),
                      to = c("2024-03-04 16:00", "2024-03-20 06:00"),
                      value = c("new", "Type 2"))
  m2 <- reclass.disperseR(pl$mov, edits = edits)
  movp <- class.mov(link.arp(get.arp(sim_states, epsilon = pl$eps, delta.days = 2,
                                     pct.state1 = 0.2, delta.method = "presence"),
                             thres = 24 * 3600))
  m3 <- reclass.disperseR(movp, edits = m2$edits)
  expect_identical(m3$data$phase[m3$data$ID == "F05"], m2$data$phase[m2$data$ID == "F05"])
})

test_that("transfer.disperseR() carries the corrected phases to the raw fixes", {
  mov <- run_pipeline()$mov
  m2 <- reclass.disperseR(mov, action = "not_arp", ID = "M01",
                          from = "2024-03-26 06:00", to = "2024-03-26 18:30")
  m2 <- reclass.disperseR(m2, action = "phase", ID = "F05",
                          from = "2024-03-14 19:00", to = "2024-03-17 00:00",
                          value = "Type 1")
  raw <- sim_tracks[sim_tracks$ID %in% c("M01", "F05"), ]
  out <- expect_no_warning(suppressMessages(
    transfer.disperseR(raw, m2, id.col = "ID", time.col = "timestamp",
                       method = "movement", max.diff = 3600)))
  expect_true(all(c("phase", "phase_auto", "edited") %in% names(out)))
  ed <- out$edited %in% TRUE
  expect_true(any(ed & out$ID == "M01"))
  expect_true(any(out$phase[ed] != out$phase_auto[ed]))
})

test_that("bad corrections give clear errors", {
  mov <- run_pipeline()$mov
  expect_error(reclass.disperseR(mov, action = "delete", ID = "M01", from = "2024-03-10",
                                 to = "2024-03-11"), "Unknown action")
  expect_error(reclass.disperseR(mov, action = "not_arp", ID = "X99", from = "2024-03-10",
                                 to = "2024-03-11"), "not found")
  expect_error(reclass.disperseR(mov, action = "phase", ID = "M01", from = "2024-03-10",
                                 to = "2024-03-11", value = "Type 5"), "value")
  expect_error(reclass.disperseR(mov, action = "not_arp", ID = "M01", from = "yesterday",
                                 to = "2024-03-11"), "valid times")
  expect_warning(reclass.disperseR(mov, action = "not_arp", ID = "M01", from = "2025-01-01",
                                   to = "2025-01-02"), "skipped")
  old <- mov
  old$params <- NULL
  expect_error(reclass.disperseR(old, action = "not_arp", ID = "M01", from = "2024-03-10",
                                 to = "2024-03-11"), "params")
})
