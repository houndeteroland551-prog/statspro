#' Calculate the Statistical Mode
#'
#' @description
#' Returns the most frequent value(s) in a vector.
#'
#' @param x A numeric or character vector.
#'
#' @return The mode value(s) of the vector.
#'
#' @examples
#' mode_stat(c(1, 2, 2, 3, 3, 3))
#' mode_stat(c("a", "b", "a", "c"))
#'
#' @export
mode_stat <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}
