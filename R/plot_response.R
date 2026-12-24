#' Plot partial responses from MaxEnt models
#'
#' @param resp.data Data from [resp_data_pull()].
#' @param ncol,nrow Optional facet dimensions.
#' @param color,linewidth,alpha Line colour, width and opacity.
#' @return A ggplot object, with separate panels for multiple species.
#' @export
plot_response <- function(resp.data, ncol = NULL, nrow = NULL, color = "cornflowerblue",
                          linewidth = 1.2, alpha = 0.4) {
  # Check the curve columns returned by resp_data_pull() and the line settings
  # before building the plot.
  .ew_check(is.data.frame(resp.data) && nrow(resp.data) > 0 &&
              all(c("x", "y", "var") %in% names(resp.data)), "Supply response data with x, y and var columns.")
  .ew_positive(linewidth, "linewidth")
  .ew_check(is.numeric(alpha) && length(alpha) == 1L && is.finite(alpha) && alpha >= 0 && alpha <= 1,
            "alpha must be between zero and one.")

  # Give each predictor its own scale. If curves from several species were
  # combined, split the panels by species too so their lines stay separate.
  panels <- if ("Species" %in% names(resp.data) && length(unique(resp.data$Species)) > 1L)
    ~Species + var else ~var
  ggplot2::ggplot(resp.data, ggplot2::aes(x = .data$x, y = .data$y, group = 1)) +
    ggplot2::facet_wrap(panels, scales = "free", ncol = ncol, nrow = nrow) +
    ggplot2::geom_line(colour = color, linewidth = linewidth, alpha = alpha) +
    ggplot2::labs(x = "Variable", y = "Suitability") +
    ggplot2::theme_bw()
}
