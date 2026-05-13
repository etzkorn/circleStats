#' Circular Standard deviation
#'
#' @description Calculate the circular standard deviation of a phase time variable.
#'
#' @param x vector of values.
#' @param min.val value of x corresponding to a phase start.
#' @param max.val value of x corresponding to the next phase start.
#' @param na.rm remove na values prior to calculation.
#'
#' @return Numeric.
#'
#' @examples
#' # generate some data with a known cycle duration of 1440, scaled 0 to 1440
#' x <- rnorm(1000, mean = 1200, sd = 300)%%1440
#' hist(x)
#' mean_circle(x, min.val = 0, max.val = 1440)
#' sd_circle(x, min.val = 0, max.val = 1440)
#' # contrast this with the regular mean
#' mean(x)
#' sd(x)
#'
#' # generate some data with a known cycle duration of 24, scaled -12 to 12
#' x <- (rnorm(1000, mean = -5, sd = 3)%%24)-12
#' hist(x)
#' mean_circle(x, min.val = -12, max.val = 12)
#' sd_circle(x, min.val = -12, max.val = 12)
#' # contrast this with the regular mean
#' mean(x)
#' sd(x)
#'
#' # when the data is centered half way through the cycle,
#' # the usual mean will be close to the circular mean
#' x <- (rnorm(1000, mean = 12, sd = 1)%%24)-12
#' hist(x)
#' mean_circle(x, min.val = -12, max.val = 12)
#' sd_circle(x, min.val = -12, max.val = 12)
#' # contrast this with the regular mean
#' mean(x)
#' sd(x)
#'
#' @export
sd_circle <- function(
        x,
        min.val = 0,
        max.val = 1440,
        na.rm = TRUE
){
    stats::sd(
        circleStats::circle.recenter(
            x,
            min.val = min.val,
            max.val = max.val,
            recenter.at = "mean"
        ),
        na.rm = na.rm
    )
}

