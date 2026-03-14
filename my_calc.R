#' Perform basic calculations on two objects
#'
#' `my_calc()` performs element-wise arithmetic operations on two
#' vectors or matrices based on the function specified.
#'
#' @param x A numeric vector or matrix.
#' @param y A numeric vector or matrix of the same dimensions as `x`.
#' @param fun A character string specifying the operation to perform.
#'   Must be one of "sum", "subtract", "divide", or "multiply".
#'
#' @return A vector or matrix containing the result of the operation.
#'   Returns a character message if `fun` is not recognized.
#'
#' @examples
#' x <- 1:5
#' y <- c(5, 2, 3, 10, 2)
#' my_calc(x, y, "divide")
#' #> [1] 0.2 1.0 1.0 0.4 2.5
#'
#' @export
my_calc <- function(x, y, fun) {
  if (fun == "sum") {
    out <- x + y
  } else if (fun == "subtract") {
    out <- x - y
  } else if (fun == "divide") {
    out <- x / y
  } else if (fun == "multiply") {
    out <- x * y
  } else {
    out <- "Not a recognized function"
  }
st_transf
