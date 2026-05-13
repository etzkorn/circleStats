#' Circular Quantiles
#'
#' @description Calculate the circular quantiles after centering the data at the
#' circular mean.
#'
#' @param x vector of values.
#' @param min.val value of x corresponding to a phase start.
#' @param max.val value of x corresponding to the next phase start.
#' @param na.rm remove na values prior to calculation.
#' @param probs percentiles to calculate
#'
#' @return Numeric vector with length length(probs)+1. A 0th percentile is
#' always added to mark where the data was cut (at the mean plus half the phase duration).
#' Note that the method for calculating these quantiles is slightly different than
#' the method used in median, so median_circle will return a different result
#' than quantile_circle with probs = c(0.5).
#'
#' @examples
#' # generate some data with a known cycle duration of 1440, scaled 0 to 1440
#' x <- rnorm(10000, mean = 1200, sd = 300)%%1440
#' hist(x)
#' quant.out <- quantile_circle(
#'     x, min.val = 0, max.val = 1440,
#'     probs = c(0.25,0.5,0.75)
#' )
#' print(quant.out)
#' quant.out <- sort(quant.out)
#' mean((x>=quant.out[1])&(x<=quant.out[2]))
#' mean((x>quant.out[2])&(x<=quant.out[3]))
#' mean((x>quant.out[3])&(x<=quant.out[4]))
#' mean((x<quant.out[1])|(x>=quant.out[4]))
#'
#' # Note that sometimes higher percentiles correspond to lower values when
#' # the mean is close to the end of the cycle. Note also that that the method
#' # for calculating these quantiles is slightly different than
#' # the method used in median, so median_circle will return a different result
#' # than quantile_circle with probs = c(0.5).
#' x <- (rnorm(1000, mean = 22, sd = 4)%%24)-12
#' hist(x)
#' mean_circle(x, min.val = -12, max.val = 12)
#' median_circle(x, min.val = -12, max.val = 12)
#' quant.out <- quantile_circle(
#'     x, min.val = -12, max.val = 12,
#'     probs = c(0.25,0.5,0.75)
#' )
#' print(quant.out)
#' quant.out <- sort(quant.out)
#' mean((x>=quant.out[1])&(x<=quant.out[2]))
#' mean((x>quant.out[2])&(x<=quant.out[3]))
#' mean((x>quant.out[3])&(x<=quant.out[4]))
#' mean((x<quant.out[1])|(x>=quant.out[4]))
#'
#' @export
quantile_circle <- function(
        x,
        probs,
        min.val = 0,
        max.val = 1440,
        na.rm = TRUE
){
    mean.x <- circleStats::mean_circle(
        x,
        min.val=min.val,
        max.val=max.val,
        na.rm = na.rm
    )
    x1 <- circleStats::circle.recenter(
        x,
        min.val = min.val,
        max.val = max.val,
        recenter.at = mean.x
    )
    quants <- stats::quantile(x1, probs = probs, na.rm = na.rm)
    quants <- c("0%" = min.val, quants)
    quants <- circleStats::circle.recenter(
        quants,
        min.val = min.val,
        max.val = max.val,
        recenter.at = -mean.x
    )
    return(quants)
}
