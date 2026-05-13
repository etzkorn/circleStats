#' Cut circular measurements into quantile groups
#'
#' @description Create circular quantile based groups.
#'
#' @param x vector of values.
#' @param min.val value of x corresponding to a phase start.
#' @param max.val value of x corresponding to the next phase start.
#' @param probs percentiles used to perform the cuts.
#' @param na.rm should na values be removed
#'
#' @return Numeric.
#'
#' @examples
#' # create tertile groups
#' x <- rnorm(10000, mean = 1200, sd = 300)%%1440
#' hist(x)
#' quant.out <- quantile_circle(
#'     x, min.val = 0, max.val = 1440,
#'     probs = c(0.5-0.33, 0.50, 0.5 + 0.33)
#' )
#' cut.out <- cut_circle(
#'     x, min.val = 0, max.val = 1440,
#'     probs = c(0.5-0.33, 0.50, 0.5 + 0.33)
#' )
#' table(cut.out)
#'
#' # Verify it works for the -12 to 12 data
#' x <- (rnorm(1000, mean = 22, sd = 4)%%24)-12
#' hist(x)
#' mean_circle(x, min.val = -12, max.val = 12)
#' quantile_circle(
#'     x, min.val = -12, max.val = 12,
#'     probs = c(0.25,0.5,0.75)
#' )
#' cut.out <- cut_circle(
#'     x, min.val = -12, max.val = 12,
#'     probs = c(0.25,0.5,0.75)
#' )
#' table(cut.out)
#'
#' @export
cut_circle <- function(
        x,
        probs,
        min.val = 0,
        max.val = 1440,
        na.rm = TRUE
){
    cut.points <- circleStats::quantile_circle(
        x, min.val = min.val, max.val = max.val,
        na.rm = na.rm,
        probs = probs
    )[-1]
    cut.points <- sort(cut.points)
    cut.points2 <- c(min.val, cut.points, max.val)
    x.cut <- cut(x,breaks = cut.points2, include.lowest = TRUE)
    x.levels <- levels(x.cut)
    x2.levels <- x.levels[c(-1, -length(x.levels))]
    x2.levels <- c(
        x2.levels,
        paste0(
            "(",
            gsub("\\(","",gsub("\\,.*","",x.levels[length(x.levels)])),
            ",",
            gsub("\\]","",gsub(".*\\,","",x.levels[1])),
            "]"
        )
    )
    x2.levels <- paste0(
        names(cut.points),
        " to ",
        names(c(cut.points[-1],cut.points[1])), " ",
        x2.levels
    )

    x.cut <- as.numeric(x.cut)
    x.cut <- ifelse(
        (!is.na(x.cut))&(x.cut==1),
        length(x.levels),
        x.cut
    )
    x.cut <- factor(
        x.cut,
        levels = 2:length(x.levels),
        labels = x2.levels
    )
    return(x.cut)
}
