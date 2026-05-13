#' Circular Mean
#'
#' @description Calculate the circular mean of a phase time variable.
#'
#' @param x vector of values.
#' @param min.val value of x corresponding to a phase start.
#' @param max.val value of x corresponding to the next phase start.
#' @param return.mrl should the output be a two element vector with the
#' mean resultant length as the second element?#'
#' @param na.rm remove na values prior to calculation.
#'
#' @return Numeric.
#'
#' @examples
#' # generate some data with a known cycle duration of 1440, scaled 0 to 1440
#' x <- rnorm(10000, mean = 1200, sd = 300)%%1440
#' hist(x)
#' mean_circle(x, min.val = 0, max.val = 1440)
#' # contrast this with the regular mean
#' mean(x)
#'
#' # generate some data with a known cycle duration of 24, scaled -12 to 12
#' x <- (rnorm(1000, mean = -5, sd = 3)%%24)-12
#' hist(x)
#' mean_circle(x, min.val = -12, max.val = 12)
#' # contrast this with the regular mean
#' mean(x)
#'
#' # when the data is centered half way through the cycle,
#' # and doesn't near the cycle start/end,
#' # the usual mean will be close to the circular mean.
#' x <- (rnorm(1000, mean = 12, sd = 1)%%24)-12
#' hist(x)
#' mean_circle(x, min.val = -12, max.val = 12)
#' # contrast this with the regular mean
#' mean(x)
#'
#' @export
mean_circle <- function(
        x,
        min.val = 0,
        max.val = 1440,
        na.rm = TRUE,
        return.mrl = FALSE
){
    x <- circleStats::orig2rad(x, min.val = min.val, max.val = max.val)
    x.coord <- cos(x)
    y.coord <- sin(x)
    x.mean <- mean(x.coord, na.rm = na.rm)
    y.mean <- mean(y.coord, na.rm = na.rm)
    mrl <- sqrt(x.mean^2 + y.mean^2)
    x.mean <- x.mean/mrl
    y.mean <- y.mean/mrl
    angle.mean <- atan2(y.mean, x.mean)
    out <- circleStats::rad2orig(angle.mean, min.val = min.val, max.val = max.val)
    if(return.mrl) {
        return(c(mean = out, mrl = mrl))
    }else{
        return(out)
    }
}
