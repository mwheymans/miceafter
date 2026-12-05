#' Combines the Chi Square statistics across Multiply Imputed datasets
#'
#' \code{pool_D2} The D2 statistic to combine the Chi square values
#'  across Multiply Imputed datasets (Li, Meng, Raghunathan and Rubin, 1991).
#'
#' @param dw a vector of chi square values obtained after multiple imputation,
#'  one value per imputed dataset (at least 2), without missing or negative values.
#' @param v single positive value for the degrees of freedom of the chi square
#'  statistic (the number of parameters tested, k). Used as the numerator
#'  degrees of freedom (df1) of the F-test.
#'
#' @return A named numeric vector with \code{D2} (the pooled test statistic,
#'  compared with an F distribution), \code{p} (the p-value), \code{df1}
#'  (numerator degrees of freedom, equal to \code{v}) and \code{df2}
#'  (denominator degrees of freedom).
#'
#' @details The D2 statistic can be negative when the chi square values
#'  differ strongly between imputed datasets. The p-value is then 1. When all
#'  chi square values are equal, df2 is infinite.
#'
#' @references Li, K. H., Xiao-Li Meng, Trivellore E. Raghunathan and Donald B. Rubin.
#'  Significance levels from repeated p-values with multiply imputed data.
#'  Statistica Sinica 1991:65-92.
#' @references Eekhout I, van de Wiel MA, Heymans MW. Methods for significance testing of categorical
#'   covariates in logistic regression models after multiple imputation: power and applicability
#'   analysis. BMC Med Res Methodol. 2017;17(1):129.
#' @references Van Buuren S. (2018). Flexible Imputation of Missing Data. 2nd Edition. Chapman & Hall/CRC
#'   Interdisciplinary Statistics. Boca Raton.
#'
#' @author Martijn Heymans, 2021
#'
#' @examples
#'   pool_D2(c(2.25, 3.95, 6.24, 5.27, 2.81), 4)
#'
#' @export
pool_D2 <- function(dw, v){

  # Input check for dw
  dw <- as.numeric(dw)
  if(length(dw) < 2)
    stop("At least 2 chi square values (one per imputed dataset) are needed")
  if(anyNA(dw))
    stop("dw contains missing values")
  if(any(dw < 0))
    stop("Chi square values in dw cannot be negative")

  # input check for v
  v <- unname(as.numeric(v))
  if(length(v) != 1 || is.na(v) || v <= 0)
    stop("v must be a single positive value (degrees of freedom of the chi square statistic)")

  m <-
    length(dw)
  dw_sqrt <-
    sqrt(dw)
  # Li et al. 1991, eq. 2.2
  r <-
    (1 + 1/m) * var(dw_sqrt)
  # Li et al. 1991, eq. 2.1
  D2 <-
    (mean(dw)/v - (m + 1)/(m - 1) * r) / (1 + r)
  # Li et al. 1991, eq. 2.16 - 2.17
  # df2 = k^(-3/m) * (m - 1) * (1 + 1/r)^2
  v2 <-
    1/v^(3/m) * ((m - 1) * (1 + 1/r)^2)
  p_value <-
    stats::pf(D2, df1 = v, df2 = v2, lower.tail = FALSE)
  res <-
    c(D2=D2, p=p_value, df1 = v, df2 = v2)
  return(res)
}
