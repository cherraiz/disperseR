test_that("get.arp returns a disperseR object with ARP assignments", {
  res <- run_pipeline()$arp
  expect_s3_class(res, "disperseR")
  expect_named(res, c("data", "models", "cluster_summary", "arp_clusters", "params"))
  expect_equal(res$params$get.arp$delta.days, 2)
  expect_equal(res$params$get.arp$delta.method, "duration")
  expect_type(res$data$arp, "logical")
  expect_true(all(c("cluster_id", "time_s") %in% names(res$data)))
  # Simulation design: M01 and F04 use two nearby patches; stopovers are not ARPs
  # Diseño de la simulación: M01 y F04 usan dos parches cercanos; las paradas no son ARP
  n_arp <- sapply(res$arp_clusters, nrow)
  expect_equal(as.vector(n_arp[c("M03", "F05")]), c(2, 1))
  expect_true(all(n_arp[c("M01", "F04")] >= 2))
  expect_true(all(res$arp_clusters$M01$dur_days >= 2))
})

test_that("numeric IDs and per-individual epsilon work", {
  num <- sim_states
  num$ID <- match(num$ID, c("M01", "F02", "M03", "F04", "F05")) + 100
  eps <- setNames(as.list(rep(230, 5)), 101:105)
  res <- get.arp(num, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
  expect_setequal(names(res$arp_clusters), as.character(101:105))
  expect_equal(nrow(res$arp_clusters[["101"]]),
               nrow(get.arp(sim_states, epsilon = 230, delta.days = 2,
                            pct.state1 = 0.2)$arp_clusters$M01))
})

test_that("delta.method = 'duration' is the default and presence is never longer", {
  eps <- suppressMessages(get.epsilon(sim_states))
  def <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2)
  dur <- get.arp(sim_states, epsilon = eps, delta.days = 2, pct.state1 = 0.2,
                 delta.method = "duration")
  expect_identical(def$data$arp, dur$data$arp)
  cs <- dplyr::bind_rows(def$cluster_summary)
  expect_true(all(c("dur_days", "presence_days") %in% names(cs)))
  expect_true(all(cs$presence_days <= cs$dur_days + 1e-9))
})

test_that("a place crossed twice is an ARP by duration but not by presence", {
  # Hourly track: 6 fixes at the same place on day 0 and again on day 5, transit elsewhere
  # Trayectoria horaria: 6 localizaciones en el mismo sitio el día 0 y otra vez el día 5
  t0 <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  hrs <- c(0:5, 6:119, 120:125)
  at_place <- hrs <= 5 | hrs >= 120
  toy <- data.frame(
    ID = "A",
    time = t0 + hrs * 3600,
    x = ifelse(at_place, 10 * seq_along(hrs) %% 30, 5000 * seq_along(hrs)),
    y = 0,
    state = 2
  )
  dur <- get.arp(toy, epsilon = 100, delta.days = 2, pct.state1 = 0.5)
  pres <- get.arp(toy, epsilon = 100, delta.days = 2, pct.state1 = 0.5,
                  delta.method = "presence")
  place <- dur$cluster_summary$A[dur$cluster_summary$A$cluster_id > 0, ]
  expect_equal(nrow(place), 1)
  expect_equal(place$dur_days, 125 / 24)
  # Two visits of 5 hourly intervals each / Dos visitas de 5 intervalos horarios
  expect_equal(place$presence_days, 10 / 24)
  expect_equal(sum(dur$data$arp), 12)
  expect_equal(sum(pres$data$arp), 0)
})

test_that("missing filters trigger warnings and bad inputs errors", {
  expect_error(get.arp(sim_states, epsilon = 220, delta.days = 2, pct.state1 = 0.2,
                       delta.method = "days"), "delta.method")
  expect_warning(get.arp(sim_states, epsilon = 220, pct.state1 = 0.3), "delta.days")
  expect_warning(get.arp(sim_states, epsilon = 220, delta.days = 2), "pct.state1")
  expect_error(get.arp(sim_states, epsilon = list(M01 = 200, F02 = 200), delta.days = 2,
                       pct.state1 = 0.3), "Missing epsilon")
  expect_error(get.arp(sim_states[, setdiff(names(sim_states), "x")], epsilon = 220,
                       delta.days = 2, pct.state1 = 0.2), "'x' and 'y'")
})
