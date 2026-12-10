#' Make the glance rows of an SLMA result for the requested type
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @param type "combine", "split" or "both".
#' @param fit_statistics Function making a one-row data frame from one cohort's summary, with the
#'   columns nobs and nmissing first and converged last.
#' @return A data frame: the pooled row, the cohort rows, or both with the cohort column first.
#' @noRd
.glance_rows <- function(x, type, fit_statistics) {
  .warn_failed_studies(x)
  studies <- .valid_studies(x)
  cohorts <- do.call(rbind, lapply(studies, fit_statistics))
  cohorts <- cbind(cohorts[1:2], ncohorts = NA_integer_, cohorts[-(1:2)])
  pooled <- .pooled_fit_statistics(cohorts, x)
  if (type == "combine") {
    return(pooled)
  }
  cohorts <- cbind(cohort = names(studies), cohorts, stringsAsFactors = FALSE)
  if (type == "split") {
    return(cohorts)
  }
  rbind(cohorts, cbind(cohort = "pooled", pooled, stringsAsFactors = FALSE))
}

#' Make the glance row of the pooled analysis from the cohort rows
#' @param cohorts The cohort rows made by .glance_rows.
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @return A one-row data frame with the columns of `cohorts`: the counts summed, converged
#'   combined, and the fit statistics NA.
#' @noRd
.pooled_fit_statistics <- function(cohorts, x) {
  pooled <- cohorts[1, , drop = FALSE]
  pooled[] <- lapply(pooled, function(column) column[NA])
  pooled$nobs <- sum(cohorts$nobs)
  pooled$nmissing <- sum(cohorts$nmissing)
  pooled$ncohorts <- x[["num.valid.studies"]]
  pooled$converged <- all(cohorts$converged)
  rownames(pooled) <- NULL
  pooled
}

#' Make the fit statistics of one cohort of a generalised linear model
#'
#' `logLik` and `BIC` are derived from `aic` and the rank as `stats::logLik.glm` does.
#' @param study The summary of a glm fitted in one cohort.
#' @return A one-row data frame.
#' @noRd
.glm_fit_statistics <- function(study) {
  parameters <- study[["rank"]] + (study[["family"]][["family"]] %in% c("gaussian", "Gamma", "inverse.gaussian"))
  log_lik <- parameters - study[["aic"]] / 2
  data.frame(
    nobs = study[["Nvalid"]], nmissing = study[["Nmissing"]],
    null.deviance = study[["deviance.null"]], df.null = study[["df.null"]],
    logLik = log_lik, AIC = study[["aic"]], BIC = -2 * log_lik + log(study[["Nvalid"]]) * parameters,
    deviance = study[["deviance.resid"]], df.residual = study[["df.resid"]], converged = study[["converged"]]
  )
}

#' Make the fit statistics of one cohort of a mixed model
#'
#' `REMLcrit` replaces `deviance` for REML fits, as in `broom.mixed`.
#' @param study The summary of a mixed model fitted in one cohort.
#' @return A one-row data frame.
#' @noRd
.mixed_fit_statistics <- function(study) {
  parameters <- attr(study[["logLik"]], "df")
  log_lik <- as.numeric(study[["logLik"]])
  observations <- study[["Nvalid"]]
  statistics <- data.frame(
    nobs = observations, nmissing = study[["Nmissing"]], sigma = study[["sigma"]], logLik = log_lik,
    AIC = -2 * log_lik + 2 * parameters, BIC = -2 * log_lik + log(observations) * parameters
  )
  statistics[[if (study[["devcomp"]][["dims"]][["REML"]] > 0) "REMLcrit" else "deviance"]] <- -2 * log_lik
  statistics$df.residual <- observations - parameters
  statistics$converged <- .is_converged(study[["optinfo"]][["conv"]])
  statistics
}

#' Check whether lme4 reported convergence
#'
#' A singular fit is reported as a message without a code, so it counts as converged.
#' @param conv The `optinfo$conv` element of a lme4 model summary.
#' @return TRUE or FALSE.
#' @noRd
.is_converged <- function(conv) {
  conv[["opt"]] == 0 && is.null(conv[["lme4"]][["code"]])
}
