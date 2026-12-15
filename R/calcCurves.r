#' Calculate Relative Yield, YPR, SPR, SSB, and Recruitment curves for F/M 
#'
#' A function that takes a LB_pars or LB_obj object and returns a data frame of values 
#' for relative Yield, YPR, SPR, SSB, and Recruitment at different values of F/M  
#' @param LB_obj An object of class \code{'LB_obj'} or class \code{'LB_pars'} that contains the life history and fishing information
#' @details The curves are calculated with the control options (for example \code{modtype}) stored in the \code{LB_obj}
#' object. Default options are used for \code{LB_pars} objects. If the object contains
#' estimates for more than one year, the curves are calculated for the last year.
#' @return a dataframe with YPR, Yield, SSB, Rec, and FM
#' @author A. Hordyk
#' @export
calcCurves <- function(LB_obj) {
  if (!inherits(LB_obj, "LB_obj") & !inherits(LB_obj, "LB_pars")) 
    stop("LB_obj must be of class 'LB_obj' or class 'LB_pars'", call. = FALSE)
  LB_obj@SPR <- numeric()
  if (length(LB_obj@SL50) > 1) {
    message("Multiple values in input object. Using last parameter values")
    LB_obj@SL50 <- LB_obj@SL50[length(LB_obj@SL50)]
    LB_obj@SL95 <- LB_obj@SL95[length(LB_obj@SL95)]
  }
  # use the same model settings as the simulation or fit
  Control <- list()
  if (.hasSlot(LB_obj, "Control")) Control <- LB_obj@Control
  if (inherits(LB_obj, "LB_pars")) maxFM <- 4 
  if (inherits(LB_obj, "LB_obj")) maxFM <- LB_obj@maxFM

  FMVec <- seq(from=0, to=maxFM, by=0.05) 
  nsim <- length(FMVec)
  
  Vals <- vapply(1:nsim, function(X) {
    LB_obj@FM <- FMVec[X]
	sim <- LBSPRsim(LB_obj, Control=Control, verbose=FALSE)
    c(SPR=sim@SPR,
    sim@YPR,
    sim@Yield,
    sim@SSB,
    sim@RelRec)
   }, FUN.VALUE=array(0,dim=5))
 
  Vals <- t(Vals)
  colnames(Vals) <- c("SPR", "YPR", "Yield", "SSB", "Rec")
  
  Vals[,"YPR"] <- Vals[,"YPR"]/max(Vals[,"YPR"])
  Vals[,"Yield"] <- Vals[,"Yield"]/max(Vals[,"Yield"])
  Vals[,"SSB"] <- Vals[,"SSB"]/max(Vals[,"SSB"])
  Vals[,"Rec"] <- Vals[,"Rec"]/max(Vals[,"Rec"]) 
  DF <- data.frame(Vals)
  # DF$SPR[DF$SSB == 0] <- 0 
  DF$FM <- FMVec 
  DF
}
