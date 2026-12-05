#' Calculates the pooled R squared value and conducts related
#'  multi-parameter test
#'
#' \code{pool_Rsquared} Calculates the pooled R squared value
#'  and conducts related multi-parameter test according to
#'  transformation methods "Hodgson", "Fisher" or "Direct"
#'  (untransformed) for statistical inference.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis'.) from function \code{Rsquared_est}.
#' @param method If "Hodgson" (default) the Hodgson transformation method is used,
#'  if "Fisher" Fisher Z transformation is applied, if "Direct", the R squared
#'  values are directly combined. See details.
#' @param dfcom Number of completed-data analysis degrees of freedom (N - k - 1),
#'  only used by method "Direct". Default is extracted from the fitted model
#'  from function \code{Rsquared_est}.
#' @param reiter Logical, only used by method "Direct". If FALSE (default), the
#'  degrees of freedom of Li et al. are used, if TRUE Reiter's small sample
#'  degrees of freedom.
#'
#' @details The following combination rules and test procedures are used:
#'  1. method = "Hodgson": the R squared values are normalized with Hodgson's
#'    transformation, pooled with Rubin's rules (Barnard-Rubin df) and
#'    transformed back (Chaurasia, 2023). The p-value is based on a normal
#'    approximation. It is accurate for the test decision at the usual
#'    significance levels, but for non-significant results it can be much
#'    larger than the p-value of the F-test.
#'  2. method = "Fisher": Fisher z transformation of the square root of the
#'    R squared values (Harel, 2009). The significance test has inflated type I
#'    error rates (van Ginkel, 2019; Chaurasia, 2023) and is not advised; a
#'    warning is given.
#'  3. method = "Direct": mean of the R squared values, tested with the D1
#'    multi-parameter test (van Ginkel, 2019), with the degrees of freedom of
#'    Li et al. (default) or of Reiter (reiter = TRUE, as advised by
#'    van Ginkel, 2019).
#'
#' @return An object of class \code{mipool}. For methods "Hodgson" and
#'  "Fisher" a list with \code{R2} (pooled R squared), \code{Fvalue}
#'  (test statistic), \code{df1}, \code{df2} and \code{p_value}. For method
#'  "Direct" a list with \code{R2} (mean R squared) and \code{D1} (the result
#'  of \code{pool_D1}).
#'
#' @references A. Chaurasia. Combining rules for F- and Beta-statistics from
#'  multiply-imputed data. Econometrics and Statistics. 2023;25:51-65.
#' @references van Ginkel, J. R. Significance tests and estimates for R²
#'  for multiple regression in multiply imputed datasets: A cautionary note on
#'  earlier findings, and alternative solutions. Multivariate Behavioral Research.
#'  2019;54(4):514–529.
#' @references Ofer Harel. The estimation of R² and adjusted R² in incomplete data
#'  sets using multiple imputation. Journal of Applied Statistics.
#'  2009;36:10, 1109-1118.
#' @references Li, K. H., Xiao-Li Meng, Trivellore E. Raghunathan and Donald B. Rubin.
#'  Significance levels from repeated p-values with multiply imputed data.
#'  Statistica Sinica 1991:65-92.
#' @references Li, K. H., T. E. Raghunathan, and D. B. Rubin. Large-Sample Significance
#'  Levels from Multiply Imputed Data Using Moment-Based Statistics and an F Reference
#'   Distribution. Journal of the American Statistical Association. 1991; 86(416):1065–73.
#' @references Reiter, Jerome P. Small-Sample Degrees of Freedom for Multi-Component
#'  Significance Tests with Multiple Imputation for Missing Data. Biometrika. 2007;94(2):502–8.
#'
#' @author Martijn Heymans, 2024
#'
#' @seealso \code{\link{with.milist}}, \code{\link{cor_est}}
#'
#' @examples
#'
#' imp_dat <-
#'   df2milist(lbpmilr, impvar="Impnr")
#' ra <-
#'   with(imp_dat, expr=Rsquared_est(Pain ~ Gender + Age + Chronic))
#' res <- pool_Rsquared(ra)
#'
#' @export
pool_Rsquared <- function(object,
                          method=c("Hodgson", "Fisher", "Direct"),
                          dfcom=NULL,
                          reiter=FALSE){

  method <- match.arg(method)

  if(inherits(object, 'mistats')){
    rastats <- data.frame(do.call("rbind",
                                  lapply(object$statistics,
                                         function(x) x[[1]])))
  } else {
    stop("object must be of class 'mistats'")
  }

  n_obs <- rastats$dfcom[1]      # sample size (column dfcom of Rsquared_est)
  k     <- rastats$df_num[1]     # number of predictors

  if(is_empty(dfcom)){
    dfcom <- rastats$df_denom[1] # N - k - 1
  }

  if(method=="Hodgson"){

    Hvalue_R2 <- Rsqr2Hodgson(R2est=rastats$R2stats,
                              n=n_obs,
                              p=k,
                              R2hyp=0)

    poolH_R2 <- pool_scalar_RR(est=Hvalue_R2$x,
                               se=Hvalue_R2$sigma,
                               dfcom=rastats$df_denom[1],
                               df_small=TRUE)

    R2mean <- Hodgson2Rsqr(Hvalue=poolH_R2$pool_est,
                           n=n_obs,
                           p=k)

    tstats_H <- (poolH_R2$pool_est - 1) / poolH_R2$pool_se
    Fvalue <- tstats_H^2
    p_value <- pf(Fvalue, 1, poolH_R2$df, lower.tail = FALSE)
    obj <- list(R2=R2mean, Fvalue=Fvalue, df1=1, df2=poolH_R2$df,
                p_value=p_value)
  }
  if(method=="Fisher"){

    warning("The Fisher z test for R squared has inflated type I error rates ",
            "(van Ginkel, 2019; Chaurasia, 2023). Use method = \"Hodgson\" or ",
            "\"Direct\" for significance testing.")

    # Fisher z transformation
    z_est <-
      Rsqr2fz(rastats$R2stats)
    z_var <-
      1/(rastats$dfcom - 3)

    # Pooling Fisher z values
    pool_est <- pool_scalar_RR(est=z_est,
                               se=sqrt(z_var),
                               statistic = TRUE,
                               dfcom=rastats$dfcom[1]-1,
                               df_small=TRUE)

    Fvalue <- pool_est$statistic^2
    p_value <- pf(Fvalue, 1, pool_est$df, lower.tail = FALSE)

    # Back transform
    Rsqr <-
      fz2Rsqr(pool_est$pool_est)

    obj <- list(R2=Rsqr, Fvalue=Fvalue, df1=1, df2=pool_est$df,
                p_value=p_value)
  }

  if(method=="Direct"){

    Rsqr_mean <-
      mean(rastats$R2stats)

    # Coefficients are passed by name and the
    # intercept is removed in pool_D1 by name.
    ra_qhat <-
      lapply(object$statistics,
             function(x) x[[2]])

    ra_vcov <-
      lapply(object$statistics,
             function(x) x[[3]])

    res_D1 <-
      pool_D1(ra_qhat=ra_qhat, ra_vcov=ra_vcov, dfcom=dfcom, reiter=reiter)

    # Old obj <- list(R2=Rsqr_mean, res_D1)
    obj <- list(R2=Rsqr_mean, D1=res_D1)
  }

  class(obj) <- 'mipool'
  return(obj)
}
