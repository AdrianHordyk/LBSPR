test_that("plot functions run without warnings", {
  p <- make_pars(SL50 = 50, SL95 = 60, FM = 1)
  sim <- LBSPRsim(p, verbose = FALSE)
  len <- read_lengths(p)
  fit <- LBSPRfit(p, len, verbose = FALSE)

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  show <- function(g) if (inherits(g, "ggplot")) print(g) else invisible(g)
  expect_no_warning(show(plotSize(len)))
  expect_no_warning(show(plotSize(fit, inc.text = TRUE)))
  expect_no_warning(show(plotMat(fit)))
  expect_no_warning(show(plotSim(sim)))
  expect_no_warning(show(plotCurves(sim)))
  expect_no_warning(plotEsts(fit))
  expect_no_warning(plotSPRCirc(fit))
})

test_that("plotCurves on a simulated object prints no messages", {
  p <- make_pars(SL50 = 50, SL95 = 60, FM = 1)
  sim <- LBSPRsim(p, verbose = FALSE)
  expect_silent(calcCurves(sim))
})
