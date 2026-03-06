#' Complete Statistical Summary
#'
#' @description
#' Returns a complete descriptive statistics summary of a numeric vector,
#' including mean, median, mode, standard deviation, CV, min, max and outliers.
#'
#' @param x A numeric vector.
#' @param na.rm Logical. Should missing values be removed? Default is TRUE.
#'
#' @return A list with all descriptive statistics.
#'
#' @examples
#' resume(c(10, 20, 30, 40, 50, 100))
#' resume(c(5, 7, 7, 8, 9, 10))
#'
#' @export
resume <- function(x, na.rm = TRUE) {
  if (!is.numeric(x)) stop("x must be a numeric vector")
  list(
    mean     = round(mean(x, na.rm = na.rm), 2),
    median   = round(median(x, na.rm = na.rm), 2),
    mode     = mode_stat(x),
    sd       = round(sd(x, na.rm = na.rm), 2),
    cv       = cv(x, na.rm = na.rm),
    min      = min(x, na.rm = na.rm),
    max      = max(x, na.rm = na.rm),
    outliers = outliers(x, na.rm = na.rm)
  )
}
