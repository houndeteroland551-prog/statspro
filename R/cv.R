#' Calculate the Coefficient of Variation
#'
#' @description
#' Returns the coefficient of variation (CV) of a numeric vector,
#' expressed as a percentage. CV = (sd / mean) * 100
#'
#' @param x A numeric vector.
#' @param na.rm Logical. Should missing values be removed? Default is TRUE.
#'
#' @return A numeric value representing the CV in percentage.
#'
#' @examples
#' cv(c(10, 20, 30, 40, 50))
#' cv(c(5, 5, 5, 5))
#'
#' @export
cv <- function(x, na.rm = TRUE) {
  if (!is.numeric(x)) stop("x must be a numeric vector")
  result <- (sd(x, na.rm = na.rm) / mean(x, na.rm = na.rm)) * 100
  round(result, 2)
}
