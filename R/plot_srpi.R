utils::globalVariables(c("Model","sRPI"))

#' Plot sRPI
#'
#' @param combined Data frame
#' @param title Plot title
#'
#' @return No return value. This function generates a plot.
#'
#' @examples
#' data(cal_example)
#' data(val_example)
#' criteria <- c("R2","dindex","MBE","RMSE")
#' type <- c("max","max","min","min")
#' cal_res <- srpi(cal_example, criteria, type)
#' val_res <- srpi(val_example, criteria, type)
#' combined <- combine_srpi(cal_res, val_res)
#' plot_srpi(combined)
#'
#' @export
plot_srpi <- function(combined,
                      title = "sRPI Plot"){

  plot_data <- rbind(
    data.frame(Model = combined$Model, Stage = "Calibration", sRPI = combined$sRPI_Cal),
    data.frame(Model = combined$Model, Stage = "Validation", sRPI = combined$sRPI_Val),
    data.frame(Model = combined$Model, Stage = "Overall", sRPI = combined$sRPI_combined)
  )

  plot_data$Stage <- factor(
    plot_data$Stage,
    levels = c("Calibration","Validation","Overall")
  )

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = stats::reorder(Model, sRPI),
      y = sRPI,
      fill = sRPI
    )
  ) +
    ggplot2::facet_wrap(~Stage, nrow = 1) +
    ggplot2::coord_flip() +
    ggplot2::geom_col() +
    ggplot2::geom_text(
      ggplot2::aes(label = round(sRPI, 3)),
      hjust = -0.1
    ) +
    ggplot2::scale_fill_gradient(low = "white", high = "darkgreen") +
    ggplot2::theme_bw() +
    ggplot2::labs(
      x = "Models",
      y = "sRPI",
      title = title
    )
}

