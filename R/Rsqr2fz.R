#' Fisher z transformation of R-squared value
#'
#' \code{Rsqr2fz} Fisher z transformation of R squared value
#'
#' @param R2est R-squared value.
#'
#' @return Fisher Z value.
#'
#' @author Martijn Heymans, 2024
#'
#' @examples
#'  Rsqr2fz(R2est=0.16)
#'
#' @export
Rsqr2fz <- function(R2est){
  z <- 1/2 * log(( 1 + sqrt(R2est)) / ( 1 - sqrt(R2est)))
  return(z)
}
