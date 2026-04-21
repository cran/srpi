#' Standardized Ranking Performance Index (sRPI)
#'
#' @param data Data frame
#' @param criteria Character vector
#' @param type Character vector
#'
#' @return A data frame
#'
#' @examples
#' data(cal_example)
#' criteria <- c("R2","dindex","MBE","RMSE")
#' type <- c("max","max","min","min")
#' srpi(cal_example, criteria, type)
#'
#' @export
srpi <- function(data, criteria, type) {

  scale01 <- function(x) {
    (x - min(x, na.rm = TRUE)) /
      (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
  }

  df <- data

  for (i in seq_along(criteria)) {

    var <- criteria[i]

    if (type[i] == "max") {
      X <- df[[var]]
    } else if (type[i] == "min") {
      X <- 1 - ((abs(df[[var]]) + 1) /
                  (max(abs(df[[var]])) + 1))
    } else {
      stop("type must be 'max' or 'min'")
    }

    df[[paste0(var, "_Y")]] <- scale01(X)

  }

  Ycols <- paste0(criteria, "_Y")

  df$RPI <- rowMeans(df[, Ycols], na.rm = TRUE)
  df$sRPI <- scale01(df$RPI)
  df$Rank <- rank(-df$sRPI)

  return(df)
}
