#' Hodgson transformation of R-squared value
#'
#' \code{Rsqr2Hodgson} Hodgson transformation of R squared value
#'
#' @param R2est value of the R-squared value.
#' @param n sample size of hypothetically complete data.
#' @param p number of parameters in model (equal to
#'  numerator degrees of freedom).
#' @param R2hyp R2 value under null hypothesis (mostly 0), i.e. the
#'  hypothesised R squared (rho0^2 in Chaurasia, 2023, eq. 5).
#'
#' @return list object containing the Hodgson transformed values (x) and
#'  the related values for sigma, one for each R squared value. Sigma is
#'  evaluated under the null hypothesis and is therefore the same for all
#'  R squared values.
#'
#' @references A. Chaurasia. Combining rules for F- and Beta-statistics from
#'  multiply-imputed data. Econometrics and Statistics. 2023.
#'
#' @author Martijn Heymans, 2024
#'
#' @examples
#'  Rsqr2Hodgson(R2est=0.16, n=75, p=2)
#'
#' @export
Rsqr2Hodgson <- function(R2est, n, p, R2hyp=0){
  x <-
    (((n-1)*(1-R2est))/((n-p-1)*(1-R2hyp)))^(1/2)
  sigma <-
    rep(sqrt( (p+2*(n-p-1)*R2hyp)/(2*(n-1)*(n-p-1)) ), length(R2est))
  obj <-
    list(x=x, sigma=sigma)
  return(obj)
}
