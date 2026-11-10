# Get cases ---------------------------------------------------------------


  get_cases <- function(timestamps, days, trim_days, warn_na) {


    #* Retrieve character representations of key timing details

      timezone <- get_tz(timestamps)

      all_dates <- strftime(timestamps, "%Y-%m-%d", timezone)

      all_times <- strftime(timestamps, "%H:%M:%S", timezone)


    #* Ensure character representation sorting is chronological, not alphabetical

      dates <-
        as.Date(all_dates) %>%
        order(.) %>%
        all_dates[.] %>%
        unique(.)

      times <-
        as.POSIXct(all_times, timezone, format = "%H:%M:%S") %>%
        order(.) %>%
        all_times[.] %>%
        unique(.)


    #* Address the potential for partial days at the start/end of the data

      if (trim_days) {

        ##Starting portion:

          start_day_i <-
            times[1] %>% #Earliest time of day
            {which(all_times == .)[1]} %T>% ##First place it occurs
            {stopifnot(!is.na(.), . >= 1)}

          if (start_day_i != 1) {

            #^^Only intervene if the first case
            #  occurs after the start of the data

            start_removal <-
              start_day_i %>%
              base::`-`(1) %>% #This locates the end of the first partial day
              {all_dates[1:.]} %>%
              unique(.)

            if (length(start_removal) != 1) {

              stop(
                "`trim_days` should remove exactly one partial day from the",
                " start of the data.\n-->Is something wrong with the timestamps",
                " (irregular spacing, perhaps)?", call. = FALSE
              )

            } else {

              dates %<>% setdiff(start_removal)

              if (warn_na) warning(
                "Removed ", start_removal, " from the data",
                " (partial starting day)", call. = FALSE
              )

            }

          }

        ##Ending portion:

          end_day_i <-
            rev(times)[1] %>% #Latest time of day
            {rev(which(all_times == .))[1]} %T>% ##Last place it occurs
            {stopifnot(!is.na(.), . <= length(all_times))}

          if (end_day_i != length(all_times)) {

            #^^Only intervene if the last case
            ##occurs before the end of the data

            end_removal <-
              end_day_i %>% #This locates the end of the last full day
              {all_dates[-c(1:.)]} %>%
              unique(.)

            if (length(end_removal) != 1) {

              stop(
                "`trim_days` should remove exactly one partial day from the",
                " end of the data.\n-->Is something wrong with the timestamps",
                " (irregular spacing, perhaps)?", call. = FALSE
              )

            } else {

              dates %<>% setdiff(end_removal)

              if (warn_na) warning(
                "Removed ", end_removal, " from the data",
                " (partial ending day)", call. = FALSE
              )

            }

          }

      }


    #* Set up for pairing (log all times for all days--sapply gives *named* list)

      all_timestamps <- sapply(
        dates,
        function(Date, Time, tz){
          paste(Date, Time) %>%
          as.POSIXct(tz)
        },
        Time = times,
        tz = timezone,
        simplify = FALSE
      )


    #* Assemble a data frame of all applicable timestamp pairs,
    #  then label the actual indices that correspond with each timestamp

      switch(
        days,
        "consecutive" = get_cases.consecutive(all_timestamps),
        "pairwise" = get_cases.pairwise(all_timestamps),
        stop(
          "`days` must be either ", dQuote("consecutive"),
          " or ", dQuote("pairwise"), call. = FALSE
        )
      ) %>%
      add_indices(timestamps, timezone)


  }



  get_cases.consecutive <- function(all_timestamps) {

    # `all_timestamps` is a day-by-day list where each
    # element contains all expected times for that day
    # (constructed identically for every day, so the sets are identical)

    seq(all_timestamps) %>% #1, 2, 3, ... , n [days]
    utils::head(-1) %>% #1, 2, 3, ... , n - 1 [days]
    lapply(function(day, choices = all_timestamps) {
      data.frame(
        t1 = choices[[day]],
        t2 = choices[[day + 1]]
      )
    }) %>%
    do.call(rbind, .)

  }



  get_cases.pairwise <- function(all_timestamps) {

    # `all_timestamps` is a day-by-day list where each
    # element contains all expected times for that day
    # (constructed identically for every day, so the sets are identical)

    seq(all_timestamps) %>% #1, 2, 3, ... , n [days]
    utils::combn(2, simplify = FALSE) %>%
    lapply(function(day, choices = all_timestamps) {
      data.frame(
        t1 = choices[[day[1]]],
        t2 = choices[[day[2]]]
      )
    }) %>%
    do.call(rbind, .)

  }



# Prune cases -------------------------------------------------------------

  prune_cases <- function(cases, x, timestamps, target_class, warn_pruning) {

    include <-
      timestamps[x==target_class] %>%
      strftime(., "%H:%M:%S", get_tz(.)) %>%
      unique(.)

    ##In `cases`, all rows represent a single time.
    ##So we only need to look at t1 or t2 (not both)
    cases$t1 %>%
    strftime(., "%H:%M:%S", get_tz(.)) %>%
    {. %in% include} %T>%
    {if (any(!.) & warn_pruning) warning(
      "Removing ", sum(!.), " day/time pairs for which ",
      sQuote(target_class), " has no representation", call. = FALSE
    )} %>%
    cases[., ] %>%
    structure(row.names = 1:nrow(.))

  }



# Helpers -----------------------------------------------------------------

  add_indices <- function(cases, timestamps, timezone) {

    ##First get the indices (using `strftime` for careful character matching)

      indices <-
        lapply(
          cases,
          function(x, original, tz) {
            strftime(x, "%Y-%m-%d %H:%M:%S", tz) %>%
            match(original)
          },
          original = strftime(timestamps, "%Y-%m-%d %H:%M:%S", timezone),
          tz = timezone
        ) %>%
        do.call(data.frame, .) %>%
        stats::setNames(c("h", "i"))

    ##Then merge with the original case information

      assertthat::assert_that(
        nrow(cases) == nrow(indices),
        msg = "Something failed when converting timestamps to indices"
      )

      merged <- cbind(cases, indices)

    ##Check missing values (with `indices` as the reference point throughout,
    ##just in case of a matching breakdown)

      is_missing <- apply(indices, 1, anyNA)

      if (any(is_missing)) warning(
        "Removing ", sum(is_missing), " of ", nrow(indices), " day/time pairs,",
        " because timestamp(s) are unexpectedly missing.\n-->The most likely cause",
        " is partial start/end day(s).\n-->You can fix this by setting `trim_days = TRUE`",
        " (plus `warn_na = FALSE` to suppress warnings).\n-->The current warning",
        " is unavoidable while `trim_days=FALSE`. It can also \n   arise",
        " independently if there's something unexpected in the data.", call. = FALSE
      )

      old_n <- nrow(indices)

      merged %<>%
        ##Again, use `indices` as the reference here
        .[stats::complete.cases(indices), ] %T>%
        {stopifnot(all(stats::complete.cases(.)))}

      stopifnot(old_n - nrow(merged) == sum(is_missing))

    ##Check duplicates

      is_duplicated <- duplicated(cases)

      if (any(is_duplicated)) stop(
        "Detected duplicate timestamp pairs",
        "--Troubleshooting needed.\n-->Is it a",
        " problem with the data? (E.g., sub-second readings that",
        " are mapping to the same second?)", call. = FALSE
      )

    ##Return

      merged

  }
