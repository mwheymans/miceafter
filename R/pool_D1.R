#' Method D1 (combines the multivariate coefficients and variance-covariance
#'  matrices across Multiply Imputed data sets)
#'
#' \code{pool_D1} Method D1 (combines the multivariate coefficients and
#'  variance-covariance matrices across Multiply Imputed data sets). Tests
#'  the null hypothesis that all (non-intercept) coefficients are equal to 0.
#'
#' @param ra_qhat list of multivariable coefficients, one named vector per
#'  imputed data set, e.g. obtained by \code{coef}. Coefficients named in
#'  \code{exclude} are removed before testing; all other coefficients are tested.
#' @param ra_vcov list of variance-covariance matrices, one per imputed data
#'  set, e.g. obtained by \code{vcov}, in the same order as \code{ra_qhat}.
#' @param dfcom Number of completed-data analysis degrees of freedom, i.e. the
#'  residual degrees of freedom of the model in the hypothetical complete data
#'  (n - k - 1, with n the sample size and k the number of tested coefficients).
#'  Required when \code{reiter = TRUE}.
#' @param reiter Logical vector. if FALSE (default), degrees of freedom are
#'   calculated according to Li et al., if TRUE Reiter's small sample degrees
#'   of freedom are used.
#' @param exclude Character vector with the names of coefficients that are not
#'  tested. The default removes the intercept as it is named by most model
#'  functions: "(Intercept)" (e.g. \code{lm}, \code{glm}, \code{lme4}) or
#'  "Intercept" (e.g. \code{rms}); models without an intercept, such as
#'  \code{coxph} and \code{cph}, need no change. Use other names for other
#'  intercept terms, e.g. \code{exclude = c("1|2", "2|3")} for the thresholds
#'  of \code{ordinal::clm}, or \code{exclude = NULL} to test all coefficients.
#'  Names given by the user that are not among the coefficients give an error.
#'
#' @details With the default \code{exclude}, a warning is given when a
#'  coefficient that is tested has "intercept" in its name or looks like a
#'  threshold (e.g. "1|2"). A warning is also given when the coefficients have
#'  no names (all coefficients are then tested).
#'
#' @return A matrix with one row and the columns \code{F_value} (the D1
#'  statistic), \code{df1} (numerator degrees of freedom, k), \code{df2}
#'  (denominator degrees of freedom), \code{P(>F)} (p-value) and \code{RIV}
#'  (average relative increase in variance due to nonresponse, r).
#'
#' @references Li, K. H., Xiao-Li Meng, Trivellore E. Raghunathan and Donald B. Rubin.
#'  Significance levels from repeated p-values with multiply imputed data.
#'  Statistica Sinica 1991:65-92.
#' @references Li, K. H., T. E. Raghunathan, and D. B. Rubin. Large-Sample Significance
#'  Levels from Multiply Imputed Data Using Moment-Based Statistics and an F Reference
#'   Distribution. Journal of the American Statistical Association. 1991;86(416):1065–73.
#' @references Reiter, Jerome P. Small-Sample Degrees of Freedom for Multi-Component
#'  Significance Tests with Multiple Imputation for Missing Data. Biometrika. 2007;94(2):502–8.
#'
#' @author Martijn Heymans, 2024
#'
#' @examples
#'   imp_list <- df2milist(lbpmilr, impvar="Impnr")
#'   object <- with(data=imp_list, glm(Pain ~ factor(Carrying)))
#'   ra_qhat <- lapply(object$statistics, function(x) coef(x))
#'   ra_vcov <- lapply(object$statistics, function(x) vcov(x))
#'   res_D1 <- pool_D1(ra_qhat=ra_qhat,
#'                     ra_vcov=ra_vcov,
#'                     dfcom=156,
#'                     reiter=TRUE)
#'
#' @export
pool_D1 <- function(ra_qhat,
                    ra_vcov,
                    dfcom=NULL,
                    reiter=FALSE,
                    exclude=c("(Intercept)", "Intercept")){

  # exclude argument added.
  exclude_default <- missing(exclude)

  m <- length(ra_qhat)

  if(m < 2)
    stop("At least 2 imputed data sets are needed (length(ra_qhat) >= 2)")
  if(length(ra_vcov) != m)
    stop("ra_qhat and ra_vcov must have the same length (one per imputed data set)")
  coef_names <- names(ra_qhat[[1]])
  for(i in seq_len(m)){
    if(!identical(names(ra_qhat[[i]]), coef_names))
      stop("Coefficient names (or number of coefficients) differ between imputed data sets")
    if(NROW(ra_vcov[[i]]) != length(ra_qhat[[i]]) ||
       NCOL(ra_vcov[[i]]) != length(ra_qhat[[i]]))
      stop("Dimensions of ra_vcov do not match the number of coefficients in ra_qhat")
  }

  # check on dfcom
  if(reiter && (is.null(dfcom) || length(dfcom) != 1 || !is.finite(dfcom) || dfcom <= 0))
    stop("A single positive value for dfcom is needed when reiter = TRUE")

  # Intercept removed by name
  if(!is.null(exclude) && !is.character(exclude))
    stop("exclude must be a character vector with coefficient names, or NULL")
  if(is.null(coef_names)){
    if(!exclude_default && length(exclude) > 0)
      stop("exclude cannot be used because the coefficients in ra_qhat have no names")
    warning("The coefficients in ra_qhat have no names; all coefficients are tested, ",
            "including an intercept if present")
    drop_id <- NULL
  } else {
    if(!exclude_default){
      not_found <- setdiff(exclude, coef_names)
      if(length(not_found) > 0)
        stop("Names in exclude not found among the coefficients: ",
             paste(not_found, collapse = ", "))
    }
    drop_id <- which(coef_names %in% exclude)
    if(length(drop_id) == 0) drop_id <- NULL
    tested <- if(is.null(drop_id)) coef_names else coef_names[-drop_id]
    # Warn only with the default exclude: a user-given exclude is a deliberate choice
    if(exclude_default){
      is_icpt <- grepl("intercept", tested, ignore.case = TRUE) |
        grepl("^[^|]+\\|[^|]+$", tested)   # thresholds, e.g. "1|2" (clm, polr)
      if(any(is_icpt))
        warning("Coefficient(s) that look like an intercept or threshold are tested: ",
                paste(tested[is_icpt], collapse = ", "),
                ". Use the argument exclude to leave them out of the test")
    }
  }

  ra_qhat <- do.call("rbind",
                     lapply(ra_qhat,
                            function(x) if(is.null(drop_id)) x else x[-drop_id]
                     ))

  vcov_u <- lapply(ra_vcov,
                   function(x) {
                     x <- as.matrix(x)
                     if(is.null(drop_id)) x else x[-drop_id, -drop_id, drop = FALSE]
                   })

  # Average coefficient estimate
  qbar <- apply(ra_qhat, 2, mean)
  k <- length(qbar)
  if(k < 1)
    stop("No coefficients left to test after removing the coefficients in exclude")

  par_names <- paste0("x", 1:k)
  u <- array(NA, dim = c(m, k, k), dimnames = list(1:m, par_names,
                                                   par_names))
  for(i in 1:m){
    ui <- vcov_u[[i]]
    u[i, , ] <- ui
  }

  # Within imputation covariance
  ubar <- apply(u, c(2, 3), mean)

  # Between imputation covariance
  e <-
    ra_qhat - matrix(qbar, nrow = m, ncol = k, byrow = TRUE)
  b <-
    (t(e) %*% e)/(m - 1)

  # r Calculation according to package mitml (Li et al. 1991, eq. 1.18)
  r <-
    (1+m^(-1))*sum(diag(b%*%solve(ubar)))/k

  # More stable estimate of total variance
  T.stable <- (1+r)*ubar

  # FIX small (scalar result). Old: est was a 1 x 1 matrix.
  est <- as.numeric(t(qbar) %*% solve(T.stable) %*% qbar / k)

  t <- k*(m-1)

  # Reiter df: when t = k(m-1) <= 4 than Li et al. df with a warning.
  if(reiter && t <= 4){
    warning("Reiter's degrees of freedom require k*(m-1) > 4; ",
            "degrees of freedom of Li et al. are used instead")
    reiter <- FALSE
  }

  if(reiter){
  v <- df_reiter(dfcom=dfcom,
                   m=m,
                   k=k,
                   r=r)
  } else {

    if (t > 4){
      v <- 4 + (t-4) * (1 + (1 - 2*t^(-1)) * (r^(-1)))^2
    }else{
      v <- t * (1 + k^(-1)) * ((1 + r^(-1))^2) / 2
    }
  }

  pval <-
    pf(est, k, v, lower.tail = FALSE)
  output <-
    matrix(c(est, k, v, pval, r), ncol = 5)
  colnames(output) <- c("F_value", "df1", "df2",
                        "P(>F)", "RIV")
  return(output)
}
