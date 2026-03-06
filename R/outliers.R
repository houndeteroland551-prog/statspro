#' Detect Outliers in a Numeric Vector
#'
#' @description
#' Detects outliers using the IQR (Interquartile Range) method.
#' A value is considered an outlier if it is below Q1 - 1.5*IQR
#' or above Q3 + 1.5*IQR.
#'
#' @param x A numeric vector.
#' @param na.rm Logical. Should missing values be removed? Default is TRUE.
#'
#' @return A numeric vector containing the outlier values.
#'
#' @examples
#' outliers(c(1, 2, 3, 4, 5, 100))
#' outliers(c(10, 12, 11, 13, 50, 9))
#'
#' @export
outliers <- function(x, na.rm = TRUE) {
  if (!is.numeric(x)) stop("x must be a numeric vector")
  Q1 <- quantile(x, 0.25, na.rm = na.rm)
  Q3 <- quantile(x, 0.75, na.rm = na.rm)
  IQR_val <- IQR(x, na.rm = na.rm)
  borne_inf <- Q1 - 1.5 * IQR_val
  borne_sup <- Q3 + 1.5 * IQR_val
  x[x < borne_inf | x > borne_sup]
}
