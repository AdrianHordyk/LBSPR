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

test_that("plotSim catch does not depend on the smallest length bin", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  catch <- function(binmin, mod) {
    p <- make_pars(SL50 = 50, SL95 = 60, FM = 1.5, BinMin = binmin, BinMax = 130)
    sim <- LBSPRsim(p, Control = list(modtype = mod), verbose = FALSE)
    grobs <- NULL
    testthat::local_mocked_bindings(
      arrangeGrob = function(grobs, ...) {
        grobs <<- grobs
        gridExtra::arrangeGrob(grobs = grobs, ...)
      }, .package = "LBSPR")
    plotSim(sim, type = "len.freq")
    d <- grobs[[1]]$data
    d$PLength[d$PopType == "pLCatch" & d$LMids > 40]
  }
  for (mod in c("GTG", "absel"))
    expect_equal(catch(0, mod), catch(40, mod), tolerance = 1e-3, info = mod)
})
