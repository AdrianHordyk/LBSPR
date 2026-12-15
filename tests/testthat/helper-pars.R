make_pars <- function(...) {
  p <- new("LB_pars", verbose = FALSE)
  p@Linf <- 100
  p@L50 <- 66
  p@L95 <- 70
  p@MK <- 1.5
  p@BinWidth <- 5
  p@L_units <- "mm"
  args <- list(...)
  for (nm in names(args)) methods::slot(p, nm) <- args[[nm]]
  p
}

data_file <- function(name) system.file(name, package = "LBSPR", mustWork = TRUE)

read_lengths <- function(pars, name = "LFreq_MultiYr.csv", dataType = "freq", ...) {
  new("LB_lengths", LB_pars = pars, file = data_file(name), dataType = dataType,
      verbose = FALSE, ...)
}
