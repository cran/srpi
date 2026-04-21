#' Combine sRPI
#'
#' @param cal Calibration results
#' @param val Validation results
#'
#' @return A data frame containing Model, calibration sRPI, validation sRPI,
#' combined sRPI, and final ranking of models.
#'
#' @examples
#' data(cal_example)
#' data(val_example)
#' criteria <- c("R2","dindex","MBE","RMSE")
#' type <- c("max","max","min","min")
#' cal_res <- srpi(cal_example, criteria, type)
#' val_res <- srpi(val_example, criteria, type)
#' combine_srpi(cal_res, val_res)
#'
#' @export
combine_srpi <- function(cal, val){

  combined <- merge(
    cal[, c("Model","sRPI")],
    val[, c("Model","sRPI")],
    by = "Model",
    suffixes = c("_Cal","_Val")
  )

  combined$RPI_combined <- rowMeans(
    combined[, c("sRPI_Cal","sRPI_Val")],
    na.rm = TRUE
  )

  combined$sRPI_combined <-
    (combined$RPI_combined -
       min(combined$RPI_combined)) /
    (max(combined$RPI_combined) -
       min(combined$RPI_combined))

  combined$Rank <- rank(-combined$sRPI_combined)

  return(combined)
}
