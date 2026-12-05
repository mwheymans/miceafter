#'  Rubin's Rules for scalar estimates
#'
#' \code{pool_scalar_RR} Applies Rubin's pooling Rules for scalar
#'  estimates
#'
#' @param est a numerical vector of parameter estimates.
#' @param se a numerical vector of standard error estimates.
#' @param dfcom The complete data analysis degrees of freedom.
#'  (dfcom=n-k, with n the hypothetical complete data and k the number of
#'  fitted parameters).
#' @param statistic if TRUE the test statistic and p-value are
#'  provided, if FALSE (default) these are not shown.
#' @param df_small if TRUE (default) the (Barnard & Rubin) small sample
#'  correction for the degrees of freedom is applied, if FALSE the old
#'  number of degrees of freedom is calculated.
#'
#'@return A list object from which the following objects are extracted:
#'  \itemize{
#'  \item  \code{pool_est} the pooled parameter value.
#'  \item  \code{pool_se} the pooled standard error value.
#'  \item  \code{riv} relative increase in variance.
#'   (ratio of between imputation variance to complete-data sampling variance)
#'  \item  \code{lambda} (ratio of between imputation variance to total
#'   sampling variance)
#'  \item  \code{fmi} fraction missing information.
#'   (ratio of between imputation variance to total sampling variance,
#'   controlled for finite number of imputations)
#'  \item  \code{var_w} within imputation variance.
#'  \item  \code{var_b} between imputation variance.
#'  \item  \code{var_t} total variance.
#'  \item  \code{m} number of multiply imputed datasets.
#'  \item  \code{dfcom} complete data degrees of freedom.
#'  \item  \code{df} small sample degrees of freedom
#'}
#'
#' @details Rubin's rules are applied to the estimates and their standard
#'  errors. With df_small = TRUE the degrees of freedom of Barnard and Rubin
#'  (1999) are used. When statistic is TRUE the test statistic is
#'  \eqn{pool_est / pool_se}, with a two-sided p-value from the t-distribution
#'  with \code{df} degrees of freedom. A confidence interval can be calculated
#'  as \eqn{pool_est +/- qt(0.975, df) * pool_se}.
#'
#' @author Martijn Heymans, 2021
#'
#' @examples
#' est <- c(0.4, 0.6, 0.8)
#' se <- c(0.02, 0.05, 0.03)
#' res <- pool_scalar_RR(est, se, dfcom=500)
#' res
#'
#' @export
pool_scalar_RR <- function(est,
                           se,
                           statistic = FALSE,
                           dfcom = NULL,
                           df_small = TRUE) {

  if (is.null(dfcom))
    stop("dfcom (complete data degrees of freedom) must be defined.")
  if (!is.numeric(est) || !is.numeric(se))
    stop("est and se must be numeric.")
  if (length(est) != length(se))
    stop("est and se must have the same length.")
  if (length(est) < 2)
    stop("At least two imputations are needed.")
  if (any(se < 0))
    stop("se cannot contain negative values.")

  m        <-
    length(est)
  pool_est <-
    mean(est)
  var_w    <-
    mean(se^2)                      # Within-imputation variance
  var_b    <-
    stats::var(est)                 # Between-imputation variance
  var_t    <-
    var_w + (1 + 1 / m) * var_b    # Total variance
  pool_se  <-
    sqrt(var_t)

  if (var_b == 0) {
    r      <- 0
    lambda <- 0
    df     <- if (df_small && is.finite(dfcom)) ((dfcom + 1) / (dfcom + 3)) * dfcom else Inf
    fmi    <- (r + 2/(df + 3))/(1 + r)
  } else if (var_w == 0) {
    r      <- 0
    lambda <- 0
    df     <- dfcom
    fmi    <- (r + 2/(df + 3))/(1 + r)
  } else {
    # Standard Rubin's Rules
    r      <- (1 + 1 / m) * (var_b / var_w)
    lambda <- ((1 + 1 / m) * var_b) / var_t
    df_old  <- (m - 1) * (1 + 1 / r)^2

    if (df_small && !is.null(dfcom)) {
      # Barnard & Rubin (1999) adjustment
      df_obs   <- ((dfcom + 1) / (dfcom + 3)) * dfcom * (1 - lambda)
      df <- (df_old * df_obs) / (df_old + df_obs)
    } else {
      df <- df_old
    }
    fmi <- (r + 2/(df + 3))/(1 + r)
  }

  res <- list(
    pool_est  = pool_est,
    pool_se   = pool_se,
    riv       = r,
    lambda    = lambda,
    fmi       = fmi,
    var_w     = var_w,
    var_b     = var_b,
    var_t     = var_t,
    m         = m,
    dfcom     = dfcom,
    df        = df
  )

  if (statistic) {
    stat_val <-
      pool_est / pool_se
    p_val    <-
      2 * stats::pt(abs(stat_val), df = df, lower.tail = FALSE)
    res$statistic <- stat_val
    res$pval      <- p_val
  }
  res
}
