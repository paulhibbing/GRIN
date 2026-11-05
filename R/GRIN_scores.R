mean_score <- function(cases, x, weighted, na_warn) {

  scores <-
    mapply(
      function(x, h, i) x[c(h, i)],
      h = cases$h,
      i = cases$i,
      MoreArgs = list(x = x),
      SIMPLIFY = FALSE
    ) %>%
    sapply(
      function(pair, weighted) {

        if (!weighted) return(
          as.numeric( pair[1] == pair[2] )
        )

        ##(else)
        scale_to_range(pair, 0, 1) %>%
        diff(.) %>%
        abs(.) %>%
        base::`-`(1, .)

      },
      weighted = weighted
    )

  if (anyNA(scores) & na_warn) warning(
    "Removing ", sum(is.na(scores)), " score(s) that are missing due to issues",
    " with `x`\n-->Most likely NA/NaN/Inf values in the original data",
    call. = FALSE
  )

  mean(scores, na.rm = TRUE)

}
