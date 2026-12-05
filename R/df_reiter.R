#' Calculates the small sample degrees of freedom according to Reiter for
#'  multi-parameter tests.
#'
#' \code{df_reiter} the small sample degrees of freedom according to Reiter for
#'  multi-parameter tests.
#'
#' @param dfcom Complete data degrees of freedom (dfcom = n - k - 1, the
#'  residual degrees of freedom of the model in the hypothetical complete data,
#'  with n the sample size and k the number of tested parameters).
#' @param m number of multiply imputed data sets.
#' @param r value for the average relative increase in variance (Li et al. 1991)
#' @param k Number of parameters in the model (without intercept and same as numerator
#'  degrees of freedom).
#'
#' @details Requires k*(m-1) > 4.
#'
#' @references Li, K. H., Xiao-Li Meng, Trivellore E. Raghunathan and Donald B. Rubin.
#'  Significance levels from repeated p-values with multiply imputed data.
#'  Statistica Sinica 1991:65-92.
#' @references Reiter, Jerome P. Small-Sample Degrees of Freedom for Multi-Component
#'  Significance Tests with Multiple Imputation for Missing Data. Biometrika. 2007;94(2):502–8.
#'
#' @author Martijn Heymans, 2024
#'
#' @keywords internal
#'
#' @export
df_reiter <- function(dfcom,
                      m,
                      r,
                      k){

  call <- match.call()

  t <- k*(m-1)

  # check on dfcom
  if(is.null(dfcom) || length(dfcom) != 1 || !is.finite(dfcom) || dfcom <= 0)
    stop("A single positive value for dfcom is needed")
  if(t <= 4)
    stop("Reiter's degrees of freedom require k*(m-1) > 4")

  a <- r*t/(t-2)
  v_star <- ( (dfcom + 1) / (dfcom + 3) ) * dfcom

  c0 <- 1 / (t-4)
  c1 <- v_star - 2 * (1+a)
  c2 <- v_star - 4 * (1+a)

  z <- 1 / c2 +
    c0 * (a^2 * c1 / ((1+a)^2 * c2)) +
    c0 * (8*a^2 * c1 / ((1+a) * c2^2) + 4*a^2 / ((1+a) * c2)) +
    c0 * (4*a^2 / (c2 * c1) + 16*a^2 * c1 / c2^3) +
    c0 * (8*a^2 / c2^2)

  res <- 4 + 1/z
  return(res)
}
