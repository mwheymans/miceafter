#' Calculates the adjusted degrees of freedom according to Barnard and Rubin.
#'
#' \code{df_reiter} the small sample degrees of freedom according to Reiter for
#'  multi-parameter tests.
#'
#' @param dfcom Complete data degrees of freedom (dfcom=n-k, with n the hypothetical
#'  complete data. Same as denominator degrees of freedom).
#' @param m number of multiply imputed data sets.
#' @param r value for the average relative increase in variance (Li et al. 1991)
#'
#' @references Li, K. H., Xiao-Li Meng, Trivellore E. Raghunathan and Donald B. Rubin.
#'  Significance levels from repeated p-values with multiply imputed data.
#'  Statistica Sinica1991:65-92.
#' @references Reiter, Jerome P. “Small-Sample Degrees of Freedom for Multi-Component
#'  Significance Tests with Multiple Imputation for Missing Data.”
#'  Biometrika. 2007;94(2):502–8.
#'
#' @author Martijn Heymans, 2024
#'
#' @keywords internal
#'
#' @export
df_barnardrubin <- function(dfcom,
                      m,
                      r,
                      k){

  call <- match.call()

  r <-
    (1 + (1 / m)) * (var_b / var_w)
  v_old <-
    (m - 1) * (1 + (1/r))^2
  lambda <-
    (var_b + (var_b/m))/var_T
  if(df_small){
    # Adjustment according to Barnard & Rubin (1999)
    v_obs <-
      (((dfcom) + 1) / ((dfcom) + 3)) * (dfcom) * (1-lambda)
    v_adj <-
      (v_old * v_obs) / (v_old + v_obs)
  return(res)
  }
}
