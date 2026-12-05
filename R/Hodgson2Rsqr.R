#' Transformation from Hodgson to R-squared value
#'
#' \code{Hodgson2Rsqr} Transformation from Hodgson to R-squared value
#'
#' @param Hvalue Value of Hodgson.
#' @param n sample size of hypothetically complete data.
#' @param p number of parameters in model (equal to
#'  numerator degrees of freedom).
#' @param R2hyp R2 value under null hypothesis (mostly 0)
#'
#' @return R-squared value.
#'
#' @references A. Chaurasia. Combining rules for F- and Beta-statistics from
#'  multiply-imputed data. Econometrics and Statistics. 2023.
#'
#' @author Martijn Heymans, 2024
#'
#' @examples
#'  Hodgson2Rsqr(Hvalue=0.9291573, n=75, p=2)
#'
#' @export
Hodgson2Rsqr <- function(Hvalue, n, p, R2hyp=0){
  h <-
    1/2
  R2est <-
    1-(Hvalue^(1/h))*(n-p-1)*(1-R2hyp)/(n-1)
  return(R2est)
}
