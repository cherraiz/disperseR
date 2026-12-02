test_that("the workflow functions store their arguments", {
  mov <- run_pipeline()$mov
  expect_named(mov$params, c("get.arp", "link.arp", "class.mov"))
  expect_equal(mov$params$link.arp$thres, 24 * 3600)
  expect_false(mov$params$class.mov$establish)
})

test_that("a single combination reproduces the workflow", {
  pl <- run_pipeline()
  sw <- sweep.disperseR(sim_states,
                        grid = list(epsilon = pl$eps, delta.days = 2, pct.state1 = 0.2,
                                    thres = 24 * 3600),
                        verbose = FALSE)
  expect_s3_class(sw, "disperseR_sweep")
  expect_equal(nrow(sw$runs), 1)
  expect_true(all(sw$locations$stability == 1))
  # Same phase as the direct run, location by location / Misma fase, localización a localización
  md <- as.data.frame(pl$mov$data)
  key <- paste(md$ID, md$time_s)
  ref <- sim_states[order(sim_states$ID, sim_states$time_s), ]
  expect_equal(sw$locations$modal_phase,
               md$phase[match(paste(ref$ID, ref$time_s), key)])
  # Phase counts agree with phase.summary() / Los recuentos coinciden con phase.summary()
  ph <- phase.summary(pl$mov)
  expect_equal(sw$runs[["Type 2"]], sum(ph$phase == "Type 2"))
  expect_equal(sw$runs[["ARP"]], sum(ph$phase == "ARP"))
})

test_that("the grid is expanded and summarised", {
  eps <- suppressMessages(get.epsilon(sim_states))
  sw <- sweep.disperseR(sim_states,
                        grid = list(epsilon = eps, delta.days = c(1, 2),
                                    pct.state1 = 0.2, thres = c(12, 24) * 3600,
                                    delta.method = c("duration", "presence"),
                                    establish.days = c(NA, 3)),
                        verbose = FALSE)
  expect_equal(nrow(sw$runs), 16)
  expect_equal(ncol(sw$phases), 16)
  expect_equal(nrow(sw$phases), nrow(sim_states))
  expect_true(all(is.na(sw$runs$error)))
  expect_true(all(sw$locations$stability > 0 & sw$locations$stability <= 1))
  expect_true(all(sw$locations$stability_arp >= sw$locations$stability - 1e-9))
  expect_setequal(sw$individuals$ID, unique(sim_states$ID))
  expect_s3_class(plot(sw), "ggplot")
  expect_s3_class(plot(sw, param = "delta.method"), "ggplot")
  expect_s3_class(plot(sw, type = "stability", ids = "M01"), "ggplot")
  expect_output(print(sw), "Runs: 16")
})

test_that("bad grids give clear errors", {
  expect_error(sweep.disperseR(sim_states, grid = list(epsilon = 200, delta.days = 2,
                                                       pct.state1 = 0.2)), "thres")
  expect_error(sweep.disperseR(sim_states, grid = list(epsilon = 200, delta.days = 2,
                                                       pct.state1 = 0.2, thres = 3600,
                                                       minpts = 3)), "Unknown")
  expect_error(sweep.disperseR(sim_states, grid = list(epsilon = list(M01 = 200),
                                                       delta.days = 2, pct.state1 = 0.2,
                                                       thres = 3600)), "numeric")
  expect_error(sweep.disperseR(sim_states, grid = c(200, 2)), "named list")
})
