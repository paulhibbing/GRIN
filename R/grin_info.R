get_info <- function(x, timestamps, cases, trim_days) {

  final_indices <-
    c(cases$t1, cases$t2) %>%
    unique(.) %>%
    match(timestamps)

  info <- data.frame(
    Timestamp = timestamps[final_indices],
    x = x[final_indices]
  )

  epoch_length <-
    nrow(info) %>%
    min(3000) %>% #Use a small number of timestamps to determine the epoch length
    seq(.) %>%
    info$Timestamp[.] %>%
    diff(.) %>%
    as.numeric("secs") %>%
    table(.) %T>%
    {stopifnot(length(.) > 0)} %>% ##This *should* be a safe assumption, unless the file is unreasonably short
    {names(.)[which.max(.)]} %>%
    paste("sec")

  start_time <- min(info$Timestamp)
  end_time <- max(info$Timestamp)

  if (trim_days) {

    timezone <- get_tz(info$Timestamp)

    start_time %<>%
      as.Date(.) %>%
      as.character(.) %>%
      as.POSIXct(tz = timezone)

    end_time %<>%
      as.Date(.) %>%
      base::`+`(1) %>%
      as.character(.) %>%
      as.POSIXct(tz = timezone) %>%
      {. - as.numeric(gsub(" sec$", "", epoch_length))}

  }

  seq.POSIXt(from = start_time, to = end_time, by = epoch_length) %>%
  .[as.Date(.) %in% as.Date(info$Timestamp)] %>% ##No sense including any days that were fully missing
  sort(.) %>%
  data.frame(Timestamp = .) %>%
  merge(info, ., all = TRUE)

}
