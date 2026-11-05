get_tz <- function(timestamps) {

  stopifnot(inherits(timestamps, "POSIXt"))

  tz <- attr(timestamps, "tzone")

  if (is.null(tz)) tz <- ""

  tz

}

check_times <- function(timestamps) {

  assertthat::assert_that(
    inherits(timestamps, "POSIXt"),
    anyDuplicated(timestamps) == 0,
    msg = "`timestamps` must be a POSIX-formatted object with no duplicate values"
  )

  timezone <- get_tz(timestamps)

  case_count <-
    table(
      #Times of day:
      strftime(timestamps, "%H:%M:%S", timezone),
      #Dates:
      strftime(timestamps, "%Y-%m-%d", timezone),
      #Exclude missing values
      useNA = 'no'
    ) %>%
    rowSums(.) %>%
    stats::na.omit(.) %>% ##Should be unnecessary...
    unname(.)

  assertthat::assert_that(
    length(case_count) != 0,
    msg = "All date/time combinations are missing"
  )

  assertthat::assert_that(
    any(case_count >= 2),
    msg = "Insufficient data. No recurring times across multiple days"
  )

  invisible()

}
