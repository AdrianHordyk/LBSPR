varSPR <- function(MLEs, varcov, LB_pars, Control=list()) {
  # Delta method: gradient of SPR with respect to the estimated (log-space)
  # parameters, holding the other estimated parameters at their MLEs
  vars <- c("lSL50", "ldL", "lFM")
  grad <- sapply(seq_along(MLEs), function(i)
    derivative(dSPR, x=MLEs[i], var=vars[i], MLEs=MLEs, LB_pars=LB_pars,
               Control=Control))
  as.numeric(t(grad) %*% varcov %*% grad)
}

dSPR <- function(x, LB_pars, MLEs, var=c("lSL50", "ldL", "lFM"), Control=list()) {
  # SPR as a function of one estimated parameter, with the others at their MLEs.
  # Parameterisation matches the fit: SL50 = Linf*exp(p1),
  # SL95 = SL50 + Linf*exp(p2), F/M = exp(p3)
  lvar <- match.arg(var)
  pars <- MLEs
  pars[match(lvar, c("lSL50", "ldL", "lFM"))] <- x
  LB_pars@SL50 <- LB_pars@Linf * exp(pars[1])
  LB_pars@SL95 <- LB_pars@SL50 + LB_pars@Linf * exp(pars[2])
  LB_pars@FM <- exp(pars[3])
  temp <- LBSPRsim_(LB_pars, Control=Control, verbose=FALSE, doCheck=FALSE)
  temp@SPR
}

# Approximate 95% confidence intervals for the estimated parameters.
# F/M is estimated in log space and SPR is bounded by 0 and 1, so their
# intervals are calculated on the log and logit scales respectively.
calcCIs <- function(ests, vars, z=1.96) {
  ests <- as.matrix(ests)
  vars <- as.matrix(vars)
  sds <- sqrt(vars)
  lower <- ests - z * sds
  upper <- ests + z * sds
  # F/M: log scale
  sdlog <- sds[,3] / ests[,3]
  lower[,3] <- ests[,3] * exp(-z * sdlog)
  upper[,3] <- ests[,3] * exp(z * sdlog)
  # SPR: logit scale
  spr <- ests[,4]
  sdlogit <- sds[,4] / (spr * (1 - spr))
  lower[,4] <- stats::plogis(stats::qlogis(spr) - z * sdlogit)
  upper[,4] <- stats::plogis(stats::qlogis(spr) + z * sdlogit)
  lower[!is.finite(lower)] <- NA
  upper[!is.finite(upper)] <- NA
  colnames(lower) <- colnames(upper) <- c("SL50", "SL95", "FM", "SPR")
  list(lower=lower, upper=upper)
}

# From http://blog.quantitations.com/tutorial/2013/02/12/numerical-derivatives-in-r/
derivative <- function(f, x, ..., order = 1, delta = 0.0001, sig = 6) {
    # Numerically computes the specified order derivative of f at x
    vals <- matrix(NA, nrow = order + 1, ncol = order + 1)
    grid <- seq(x - delta/2, x + delta/2, length.out = order + 1)
    vals[1, ] <- sapply(grid, f, ...) - f(x, ...)
    for (i in 2:(order + 1)) {
        for (j in 1:(order - i + 2)) {
            stepsize <- grid[i + j - 1] - grid[i + j - 2]
            vals[i, j] <- (vals[i - 1, j + 1] - vals[i - 1, j])/stepsize
        }
    }
    return(signif(vals[order + 1, 1], sig))
}

# Convert column names of length data to numeric years. Falls back to 1:n when
# the names are not numeric (e.g. default V1, V2 names)
cleanYears <- function(x) {
  yrs <- suppressWarnings(as.numeric(gsub("X|V", "", x)))
  if (length(yrs) < 1 || any(is.na(yrs)) || yrs[1] == 2) yrs <- seq_along(x)
  yrs
}

# Stop with an informative message if the length data are not all numeric
checkNumeric <- function(dat) {
  dat <- as.data.frame(dat)
  ok <- vapply(dat, function(x) is.numeric(x) || all(is.na(x)), logical(1))
  if (!all(ok))
    stop("Non-numeric values in the length data. Check the 'header' argument. ",
         "For files that use a semicolon separator and decimal comma, ",
         "add sep=\";\", dec=\",\"", call. = FALSE)
  invisible(TRUE)
}
