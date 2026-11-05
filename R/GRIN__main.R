#' @encoding UTF-8
#'
#' @title Calculate the generalized regularity index (GRIN)
#'
#' @param x input data. Must be \code{logical} or \code{factor}
#' @param timestamps corresponding timestamps for each element of \code{x}.
#'   Accordingly, length must equal that of \code{x}. Must also inherit from
#'   \code{POSIXt}. Sorting is recommended before running the command (though
#'   if needed, GRIN will do so on the user's behalf with a warning)
#' @param weighted logical. Should comparability scores be computed with
#'   distance-based weighting (\code{ϵ}, i.e., \code{TRUE}, the default) or not
#'   (\code{δ}, i.e., \code{FALSE})?
#' @param days character. Which pairs of days should be included in the
#'   calculation? Can be either \code{"consecutive"} (the default, which favors
#'   a prospective interpretation, in keeping with the original Sleep Regularity
#'   Index) or \code{"pairwise"} (favoring a retrospective interpretation).
#' @param min_score desired minimum score. By default, \code{-100}, in keeping
#'   with conventions for the Sleep Regularity Index
#' @param max_score desired maximum score. By default, \code{+100}, in keeping
#'   with the same conventions
#' @param trim_days logical. Should incomplete days be removed from the start
#'   and end of the data (if applicable)?
#' @param na_warn logical. Should R issue warnings when removing missing values?
#'
#' @returns
#' A numeric scalar between \code{min_score} and \code{max_score}, indicating
#' the day-to-day regularity of values from \code{x}.
#'
#' @export
#'
#' @references
#'
#' Phillips et al. (2017) \doi{10.1038/s41598-017-03171-4}
#'
#' Lunsford-Avery et al. (2018) \doi{10.1038/s41598-018-32402-5}
#'
#' @examples
#' n <- 12*3
#' set.seed(1919)
#' x <- sample(c(TRUE, FALSE), n, TRUE)
#' timestamps <- structure(1793910793, class = c("POSIXct", "POSIXt")) + 7200*1:n
#' GRIN(x, timestamps, days = "pairwise", trim_days = TRUE, na_warn = FALSE)
GRIN <- function(
  x, timestamps, weighted = TRUE, days = c("consecutive", "pairwise"),
  min_score = -100, max_score = 100, trim_days = FALSE, na_warn = TRUE
) {

  ## Check/prep the inputs

    if ( !(  is.factor(x) | is.logical(x) )  ) stop(
      "\n`x` must be factor or logical.\n-->If it's continuous instead, you can",
      " polytomize it with `base::cut`.\n-->If not, you can coerce it with",
      " `base::as.factor`.\n-->Either way, make sure you understand the factor",
      " you get\n   (including its levels and the implications for your chosen",
      " setting of `weighted`)."
    )

    if (is.logical(x)) x %<>% as.factor(.)

    check_times(timestamps)

    i <- order(timestamps)

    needs_sorting <-
      diff(i) %>%
      base::`!=`(1) %>%
      any(.)

    if (needs_sorting) {

      warning(
        "`timestamps` must be sorted.\n-->GRIN will do so in a way that",
        " preserves synchrony between `timestamps` and `x`.", call. = FALSE
      )

      x %<>% .[i]
      timestamps %<>% .[i]

    }

    days <- match.arg(days)


  ## Make the calculations

    get_cases(timestamps, days, trim_days, na_warn) %>%
    mean_score(x, weighted, na_warn) %>%
    scale_to_range(
      low_out = min_score,
      high_out = max_score,
      low_obs = 0,
      high_obs = 1
    )

}
