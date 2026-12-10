#' @importFrom generics glance
#' @export
generics::glance

#' @title Summarise DataSHIELD regression models in one row
#' @description Turns the output of \code{ds.glm}, \code{ds.glmSLMA}, \code{ds.lmerSLMA} or
#' \code{ds.glmerSLMA} into a one-row tibble of model-level statistics, in the style of the
#' \code{broom} package, so that \code{modelsummary} can show a goodness-of-fit block. For the SLMA
#' functions the row describes the pooled analysis: the numbers of observations, missing values and
#' cohorts pooled, and whether every cohort converged. There is no pooled likelihood, so the fit
#' statistics are \code{NA} on that row. \code{type = "split"} gives one row per cohort with that
#' cohort's fit statistics instead.
#' @details Cohorts that returned no estimates are left out with a warning. For the generalised
#' linear models \code{logLik} and \code{BIC} are derived from \code{AIC} and the rank as
#' \code{stats::logLik} does; for the mixed models they come from the \code{logLik} of each fit, and
#' \code{REMLcrit} replaces \code{deviance} when the model was fitted by REML, as in
#' \code{broom.mixed}. \code{modelsummary} hides \code{deviance}, \code{df.residual}, \code{sigma} and
#' \code{converged} by default; pass them in \code{gof_map} to show them. Requires dsBaseClient 7.0.0
#' or later, which gives its results the classes these methods dispatch on.
#' @param x The output of \code{ds.glm}, \code{ds.glmSLMA}, \code{ds.lmerSLMA} or
#' \code{ds.glmerSLMA}.
#' @param type Which rows to return: \code{"combine"} (the default) gives one row for the pooled
#' analysis, \code{"split"} one row per cohort and \code{"both"} the cohort rows followed by the
#' pooled row, each labelled in a \code{cohort} column.
#' @param ... Not used.
#' @return A tibble with the columns \code{nobs}, \code{nmissing} and \code{ncohorts}, then the fit
#' statistics: \code{deviance} and \code{df.residual} for \code{ds.glm}; \code{null.deviance},
#' \code{df.null}, \code{logLik}, \code{AIC}, \code{BIC}, \code{deviance}, \code{df.residual} and
#' \code{converged} for \code{ds.glmSLMA}; \code{sigma}, \code{logLik}, \code{AIC}, \code{BIC},
#' \code{REMLcrit} or \code{deviance}, \code{df.residual} and \code{converged} for the mixed models.
#' @importFrom cli cli_abort
#' @importFrom tibble as_tibble
#' @examples
#' \dontrun{
#' ## First log in to a DataSHIELD session with the CNSIM datasets loaded as "D".
#'
#' fit <- ds.glmSLMA("D$LAB_TSC ~ D$LAB_TRIG", family = "gaussian")
#' glance(fit)
#' glance(fit, type = "split")
#' modelsummary::modelsummary(fit, shape = term + cohort ~ model, gof_map = c("nobs", "ncohorts"))
#' }
#' @export
glance.dsGlm <- function(x, type = c("combine", "split", "both"), ...) {
  type <- match.arg(type)
  if (type == "split") {
    cli_abort(c(
      "{.fn ds.glm} fits one model across all cohorts, so there are no cohort rows.",
      "i" = "Use {.code type = \"both\"} or {.code type = \"combine\"}."
    ))
  }
  statistics <- data.frame(
    nobs = x[["Nvalid"]], nmissing = x[["Nmissing"]], ncohorts = nrow(x[["disclosure.risk"]]),
    deviance = x[["dev"]], df.residual = x[["df"]]
  )
  if (type == "both") {
    statistics <- cbind(cohort = "pooled", statistics, stringsAsFactors = FALSE)
  }
  as_tibble(statistics)
}

#' @rdname glance.dsGlm
#' @export
glance.dsGlmSLMA <- function(x, type = c("combine", "split", "both"), ...) {
  as_tibble(.glance_rows(x, match.arg(type), .glm_fit_statistics))
}

#' @rdname glance.dsGlm
#' @export
glance.dsLmerSLMA <- function(x, type = c("combine", "split", "both"), ...) {
  as_tibble(.glance_rows(x, match.arg(type), .mixed_fit_statistics))
}

#' @rdname glance.dsGlm
#' @export
glance.dsGlmerSLMA <- glance.dsLmerSLMA
