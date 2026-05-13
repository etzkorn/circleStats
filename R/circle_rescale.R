#' Convert circular measures from original scale to radians
#'
#' @description Helper function
#'
#' @param x vector of values on original cycle scale.
#' @param rad vector of values in radians.
#' @param min.val value of x corresponding to a phase start.
#' @param max.val value of x corresponding to the next phase start.
#' @param recenter.at which value should the data be recentered at?
#' Use "mean" or "median" will call those circular functions internally.
#' Using a number will center the data around that number.
#'
#' @return Numeric.
#'
#' @examples
#' # Generate some data with a known cycle duration of 1440, scaled 0 to 1440.
#' # Demonstrate that the transformations are invertible.
#'
#' x <- rnorm(1000, mean = 1200, sd = 300)%%1440
#' par(mfrow = c(2,2))
#' hist(x)
#' hist(orig2rad(x, min.val = 0, max.val = 1440))
#' hist(rad2orig(orig2rad(x, min.val = 0, max.val = 1440), min.val = 0, max.val = 1440))
#' plot(x~rad2orig(orig2rad(x, min.val = 0, max.val = 1440), min.val = 0, max.val = 1440))
#' abline(0:1, col = "red")
#'
#' # Recentering data at the mean forces the mean to half way through the cycle
#' mean_circle(x, min.val = 0, max.val = 1440)
#' mean_circle(
#'     circle.recenter(x, min.val = 0, max.val = 1440, recenter.at = "mean"),
#'     min.val = 0, max.val = 1440
#' )
#' hist(x)
#' hist(circle.recenter(x, min.val = 0, max.val = 1440, recenter.at = "mean"))
#' plot(x~circle.recenter(x, min.val = 0, max.val = 1440, recenter.at = "mean"))
#' par(mfrow = c(1,1))
#'
#' # Demonstrate the inversion also works when the cycle goes from -12 to 12.
#' x <- (rnorm(1000, mean = 12, sd = 5)%%24)-12
#' plot(x~rad2orig(orig2rad(x, min.val = -12, max.val = 12), min.val = -12, max.val = 12))
#' abline(0:1, col = "red")
#' @name circle_tools
NULL

#' @rdname circle_tools
#' @export
orig2rad <- function(
        x,
        min.val,
        max.val
    ){
        2*pi*(x-min.val)/(max.val-min.val)
}

#' @rdname circle_tools
#' @export
rad2orig <- function(
        rad,
        min.val,
        max.val
){
    ((rad/2/pi*(max.val-min.val))%%(max.val-min.val))+min.val
}

#' @rdname circle_tools
#' @export
circle.recenter <- function(
        x,
        min.val,
        max.val,
        recenter.at = c("mean", "median")
){
    if(recenter.at == "mean"){
        new.center <- circleStats::mean_circle(x, min.val = min.val, max.val = max.val, na.rm = FALSE)
    }else if(recenter.at == "median"){
        new.center <- circleStats::median_circle(x, min.val = min.val, max.val = max.val, na.rm = FALSE)
    }else if(is.numeric(recenter.at[1])){
        new.center <- recenter.at[1]
    }
    new.center <- ((new.center - min.val)%%(max.val - min.val))+min.val
    ((x - new.center + (max.val - min.val)/2)%%(max.val - min.val)) + min.val
}
