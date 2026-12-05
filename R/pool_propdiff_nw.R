#'  Calculates the pooled difference between proportions and confidence
#'  intervals according to Newcombe-Wilson (NW) across multiply imputed datasets.
#'
#' \code{pool_propdiff_nw} Calculates the pooled difference between proportions
#'  and confidence intervals according to Newcombe-Wilson (NW) across
#'  multiply imputed datasets.
#'
#' @param object An object of class 'mistats' ('Multiply Imputed
#'  Statistical Analysis'.).
#' @param conf.level Confidence level of the confidence intervals.
#'  Mostly set at 0.95.
#'
#' @details The \code{pool_propdiff_nw} function uses information from separate
#'  exposure groups. It is therefore important to first use the \code{propdiff_wald}
#'  function and to set strata = TRUE in that function.
#'
#' @return The Proportion and the Confidence intervals according to Newcombe-Wilson.
#'
#' @references Yulia Sidi & Ofer Harel (2021): Difference Between Binomial
#'  Proportions Using Newcombe’s Method With Multiple Imputation for Incomplete
#'  Data, The American Statistician, DOI:10.1080/00031305.2021.1898468
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{propdiff_wald}}
#'
#' @examples
#'
#' library(magrittr)
#' lbpmilr %>%
#'   df2milist(impvar="Impnr") %>%
#'     with(expr=propdiff_wald(Chronic ~ Radiation, strata = TRUE)) %>%
#'       pool_propdiff_nw()
#'
#' # Same as
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' res <- with(imp_dat, expr=propdiff_wald(Chronic ~ Radiation, strata = TRUE))
#' res <- pool_propdiff_nw(res)
#'
#' @export
pool_propdiff_nw <- function(object,
                             conf.level = 0.95) {

  if (!inherits(object, "mistats"))
    stop("'object' must be of class 'mistats'")
  if (!is.list(object$statistics))
    stop("'object$statistics' must be a list")

  # Check if strata = TRUE
  if (!isTRUE(object$statistics[[1L]]$strata))
    stop("'object' must be the result of propdiff_wald(..., strata = TRUE)")

  # Extract per-group results
  obj1 <- lapply(object$statistics, `[[`, "gr1")
  obj0 <- lapply(object$statistics, `[[`, "gr0")

  obj1 <- structure(list(statistics = obj1), class = "mistats")
  obj0 <- structure(list(statistics = obj0), class = "mistats")

  # Pool proportions with Wilson
  p1_pool <- pool_prop_wilson(obj1,
                              conf.level = conf.level)
  p0_pool <- pool_prop_wilson(obj0,
                              conf.level = conf.level)

  phat1 <- p1_pool[1L, "Prop"]
  phat0 <- p0_pool[1L, "Prop"]
  l1    <- p1_pool[1L, 2L]
  u1    <- p1_pool[1L, 3L]
  l0    <- p0_pool[1L, 2L]
  u0    <- p0_pool[1L, 3L]

  # Newcombe-Wilson formula
  prop_diff <- phat1 - phat0
  lower     <- prop_diff - sqrt((phat1 - l1)^2 + (u0 - phat0)^2)
  upper     <- prop_diff + sqrt((phat0 - l0)^2 + (u1 - phat1)^2)

  ci_names <- c(
    paste0(conf.level * 100, "% CI low"),
    paste0(conf.level * 100, "% CI high")
  )

  output <- matrix(
    c(prop_diff, lower, upper),
    nrow = 1L, ncol = 3L
  )
  colnames(output) <- c("Prop diff", ci_names)

  class(output) <- "mipool"
  return(output)
}
