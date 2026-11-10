#' @export
print.GRIN <- function(x, ...) {
  print(as.numeric(x))
}

#' Visualize data regularity
#'
#' @param x a \code{GRIN} object
#' @param x_breaks a function to select the desired x-axis values
#' @param x_labels a function to determine the label format for each x-axis value
#' @param ... arguments passed to other methods (currently unused)
#'
#' @note Requires installation of the \code{ggplot2} package
#'
#' @returns A date-by-time tile plot of categories in \code{x}
#'
#' @examples
#' n <- 12*3
#' set.seed(1919)
#' x <- sample(c(TRUE, FALSE), n, TRUE)
#' timestamps <- structure(1793910793, class = c("POSIXct", "POSIXt")) + 7200*1:n
#' grin_value <- GRIN(x, timestamps, days = "pairwise", trim_days = TRUE, warn_na = FALSE)
#' plot(grin_value)
#'
#' @export
plot.GRIN <- function(
  x, x_breaks = function(x) x[seq(1, length(x), by = 60)],
  x_labels = function(x) gsub(":00$", "", x), ...
) {

  if (!isTRUE(requireNamespace("ggplot2", quietly = TRUE))) {
    stop("GRIN objects can only be plotted if the `ggplot2` package is installed")
  }

  attr(x, "info") %>%
  stats::setNames(., gsub("^x$", "Categories", names(.))) %>%
  ggplot2::ggplot(ggplot2::aes(
    x = strftime(Timestamp, "%H:%M:%S", get_tz(Timestamp)),
    y = factor(as.Date(Timestamp)),
    fill = Categories
  )) +
    ggplot2::geom_tile() +
    ggplot2::scale_x_discrete(
      name = "Time",
      breaks = x_breaks,
      labels = x_labels
    ) +
    ggplot2::scale_y_discrete(name = "Date", limits = rev) +
    ggplot2::theme_minimal(16) +
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = 18, face = "bold"),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )

}
