scale_to_range <- function(x, low_out, high_out, ...) {

  UseMethod("scale_to_range", x)

}


#' @exportS3Method GRIN::scale_to_range
scale_to_range.default <- function(
  x, low_out, high_out,
  low_obs, high_obs,
  ...
) {

  if (missing(low_obs)) low_obs <- min(x, na.rm = TRUE)
  if (missing(high_obs)) high_obs <- max(x, na.rm = TRUE)

  assertthat::assert_that(
    is.numeric(x),
    !anyNA(c(low_obs, high_obs, low_out, high_out)),
    !any(c(low_obs, high_obs, low_out, high_out) %in% c(-Inf, Inf)),
    high_out > low_out,
    high_obs > low_obs,
    all(stats::na.omit(x) >= low_obs),
    all(stats::na.omit(x) <= high_obs),
    msg = "Requested settings are non-compliant with scaling requirements"
  )

  slope <- (high_out - low_out) / (high_obs - low_obs)

  relative_x <- x - low_obs

  result <- low_out + slope*relative_x

  if (any(!is.na(result))) assertthat::assert_that(
    all(stats::na.omit(result) >= low_out),
    all(stats::na.omit(result) <= high_out),
    msg = "Scaled output meets expectations"
  )

  result

}


#' @exportS3Method GRIN::scale_to_range
scale_to_range.factor <- function(
  x, low_out, high_out,
  low_obs = 1, high_obs = nlevels(x),
  ...
) {

  scale_to_range.default(
    x = as.numeric(x),
    low_out = low_out,
    high_out = high_out,
    low_obs = low_obs,
    high_obs = high_obs
  )

}
