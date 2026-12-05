#' Pooling F-values across multiply imputed datasets using Hodgson's
#'  transformation
#'
#' \code{pool_Fvalue} Pooling F-values across multiply imputed datasets
#'  with Hodgson's transformation
#'
#' @param fvalues F-values, one per imputed dataset.
#' @param df_num Numerator degrees of freedom (number of tested parameters).
#' @param df_denom Denominator degrees of freedom (n - k - 1).
#'
#' @return A list with \code{Fvalue} (pooled F-value), \code{Fvalue_test}
#'  (test statistic), \code{df1} and \code{df2} (its degrees of freedom) and
#'  \code{p_value}.
#'
#' @details The F-values are transformed to Beta values and normalized with
#'  Hodgson's transformation, pooled with Rubin's rules (Barnard-Rubin degrees
#'  of freedom) and transformed back to a pooled F-value (Chaurasia, 2023).
#'  The p-value is based on a normal approximation. It is accurate for the
#'  test decision at the usual significance levels, but for non-significant
#'  results it can be much larger than the p-value of the F-test.
#'
#' @references A. Chaurasia. Combining rules for F- and Beta-statistics from
#'  multiply-imputed data. Econometrics and Statistics. 2023;25:51-65.
#' @references Hodgson, V. Some Normalizing Transformations of the Multiple
#'  Correlation Coefficient. Technical Report. Florida State University
#'  Tallahassee, Department of Statistics. 1968.
#'
#' @author Martijn Heymans, 2024
#'
#' @examples
#'  pool_Fvalue(c(18.69234, 16.76746, 16.35206),
#'              df_num=2,
#'              df_denom=156)
#'
#' @export
pool_Fvalue <- function(fvalues, df_num, df_denom){

  if(length(fvalues) < 2)
    stop("At least 2 F-values (one per imputed dataset) are needed")

  # n - 1 = df_num + df_denom (a + b in Beta terms), n is the sample size
  # for the overall F-test of a regression model
  n <- df_num + df_denom + 1

  # F to Beta: B equals R squared (Chaurasia 2023, section 2.1)
  R2 <- F2Beta(fvalues, df_num, df_denom)$B_value

  # Hodgson transformation (Chaurasia 2023, eq. 5)
  H <- Rsqr2Hodgson(R2est=R2, n=n, p=df_num, R2hyp=0)

  # Rubin's rules with Barnard-Rubin df, dfcom = n - k - 1
  poolH <- pool_scalar_RR(est=H$x,
                          se=H$sigma,
                          dfcom=df_denom,
                          df_small=TRUE)

  tstats_H <- (poolH$pool_est - 1) / poolH$pool_se
  Fvalue_test <- tstats_H^2
  p_value <- pf(Fvalue_test, 1, poolH$df, lower.tail = FALSE)

  # Back-transformation to the pooled F-value (Chaurasia 2023, p. 56)
  Fvalue_pooled <- df_denom /
    (df_num * ((1 - (df_denom / (n - 1)) * poolH$pool_est^2)^(-1) - 1))

  obj <- list(Fvalue=Fvalue_pooled, Fvalue_test=Fvalue_test,
              df1=1, df2=poolH$df, p_value=p_value)
  return(obj)
}
