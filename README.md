
# GRIN

This resource provides users with access to the generalized regularity index
(GRIN), an extension of the Sleep Regularity Index (SRI)

## Installation

You can install the development version of GRIN like so:

``` r
remotes::install_github("paulhibbing/GRIN")
```

## Example

``` r
n <- 12*3
set.seed(1919)
x <- sample(c(TRUE, FALSE), n, TRUE)
timestamps <- structure(1793910793, class = c("POSIXct", "POSIXt")) + 7200*1:n
GRIN(x, timestamps, days = "pairwise", trim_days = TRUE, na_warn = FALSE)
```
