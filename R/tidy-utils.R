#' Get the per-cohort summaries of an SLMA result that returned estimates
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @return A named list with one element per cohort that returned coefficients.
#' @noRd
.studies_with_estimates <- function(x) {
  Filter(function(study) !is.null(study[["coefficients"]]), x[["output.summary"]])
}

#' Warn about the cohorts of an SLMA result that returned no estimates
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @importFrom cli cli_warn
#' @noRd
.warn_failed_studies <- function(x) {
  failed <- setdiff(names(x[["output.summary"]]), names(.studies_with_estimates(x)))
  if (length(failed) > 0) {
    cli_warn("Cohort{?s} {.val {failed}} returned no estimates and {?is/are} left out.")
  }
}

#' Get the per-cohort summaries that returned estimates, or fail if there are none
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @return A named list with one element per cohort that returned coefficients.
#' @importFrom cli cli_abort
#' @noRd
.valid_studies <- function(x) {
  studies <- .studies_with_estimates(x)
  if (length(studies) == 0) {
    cli_abort("No cohort returned model estimates.")
  }
  studies
}

#' Make the tidy rows of an SLMA result for the requested type
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @param type "both", "combine" or "split".
#' @param method The pooling method: "REML", "ML" or "FE".
#' @param tidy_study Function making the rows of one cohort from its summary.
#' @param tidy_pooled Function finishing the pooled rows made by .pooled_rows.
#' @return A data frame with the cohort column first.
#' @noRd
.slma_rows <- function(x, type, method, tidy_study, tidy_pooled) {
  .warn_failed_studies(x)
  rows <- if (type == "combine") list() else lapply(.valid_studies(x), tidy_study)
  if (type != "split" && .has_pooled_estimates(x, type)) {
    rows$pooled <- tidy_pooled(.pooled_rows(x, method))
  }
  .bind_cohorts(rows)
}

#' Check whether an SLMA result has pooled estimates, failing or informing when it has none
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @param type "both" or "combine".
#' @return TRUE or FALSE.
#' @importFrom cli cli_abort cli_inform
#' @noRd
.has_pooled_estimates <- function(x, type) {
  if (!is.null(x[["SLMA.pooled.ests.matrix"]])) {
    return(TRUE)
  }
  bullets <- c(
    "{.arg x} has no pooled estimates.",
    "i" = "Was the model run with {.code combine.with.metafor = FALSE}?"
  )
  if (type == "combine") {
    cli_abort(bullets)
  }
  cli_inform(c(bullets, "i" = "Returning the cohort rows only."))
  FALSE
}

#' Make one row per term from the pooled estimates of an SLMA result
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA, with pooled estimates.
#' @param method The pooling method: "REML", "ML" or "FE".
#' @return A data frame with the columns term, estimate, std.error, statistic and p.value.
#' @noRd
.pooled_rows <- function(x, method) {
  pooled <- x[["SLMA.pooled.ests.matrix"]]
  tests <- x[["SLMA.heterogeneity"]]
  tests <- tests[tests$method == method, ]
  tests <- tests[match(rownames(pooled), tests$coefficient), ]
  data.frame(
    term = rownames(pooled),
    estimate = unname(pooled[, paste0("pooled.", method)]),
    std.error = unname(pooled[, paste0("se.", method)]),
    statistic = tests$z,
    p.value = tests$p,
    row.names = NULL, stringsAsFactors = FALSE
  )
}

#' Add the heterogeneity statistics of the pooled estimates
#' @param rows Tidy rows with the columns cohort and term.
#' @param x The output of ds.glmSLMA, ds.lmerSLMA or ds.glmerSLMA.
#' @param method The pooling method: "REML", "ML" or "FE".
#' @return `rows` with the columns tau2, I2, Q and Qp, filled on the pooled rows and NA elsewhere.
#' @noRd
.add_heterogeneity <- function(rows, x, method) {
  tests <- x[["SLMA.heterogeneity"]]
  pooled <- rows$cohort == "pooled"
  for (column in c("tau2", "I2", "Q", "Qp")) {
    rows[[column]] <- rep(NA_real_, nrow(rows))
  }
  if (is.null(tests) || !any(pooled)) {
    return(rows)
  }
  tests <- tests[tests$method == method, ]
  matched <- tests[match(rows$term[pooled], tests$coefficient), ]
  for (column in c("tau2", "I2", "Q", "Qp")) {
    rows[[column]][pooled] <- matched[[column]]
  }
  rows
}

#' Make one row per term from a coefficient matrix
#' @param coefficients Matrix with estimates, standard errors, test statistics and, optionally,
#'   p-values in its first four columns, and the terms as row names.
#' @return A data frame with the columns term, estimate, std.error, statistic and p.value.
#' @noRd
.coefficient_rows <- function(coefficients) {
  data.frame(
    term = rownames(coefficients),
    estimate = coefficients[, 1],
    std.error = coefficients[, 2],
    statistic = coefficients[, 3],
    p.value = if (ncol(coefficients) > 3) coefficients[, 4] else NA_real_,
    row.names = NULL, stringsAsFactors = FALSE
  )
}

#' Make the fixed- and random-effect rows of one cohort of a mixed model
#' @param study The summary of a mixed model fitted in one cohort.
#' @return A data frame with the columns effect, group and those of .coefficient_rows.
#' @noRd
.mixed_study_rows <- function(study) {
  rbind(
    .fixed_effect_rows(.coefficient_rows(study[["coefficients"]])),
    .random_effect_rows(study[["varcor"]])
  )
}

#' Mark coefficient rows as fixed effects in broom.mixed form
#' @param rows A data frame made by .coefficient_rows or .pooled_rows.
#' @return `rows` with the columns effect and group in front.
#' @noRd
.fixed_effect_rows <- function(rows) {
  cbind(effect = "fixed", group = NA_character_, rows)
}

#' Make the random-effect standard deviation and correlation rows of a mixed model in broom.mixed form
#' @param varcor The `varcor` element of a lme4 model summary.
#' @return A data frame with the same columns as .fixed_effect_rows.
#' @noRd
.random_effect_rows <- function(varcor) {
  rows <- lapply(names(varcor), function(group) .group_sd_cor(varcor[[group]], group))
  if (isTRUE(attr(varcor, "useSc"))) {
    residual <- data.frame(
      group = "Residual", term = "sd__Observation", estimate = attr(varcor, "sc"), stringsAsFactors = FALSE
    )
    rows <- c(rows, list(residual))
  }
  rows <- do.call(rbind, rows)
  data.frame(
    effect = "ran_pars", group = rows$group, term = rows$term, estimate = rows$estimate,
    std.error = NA_real_, statistic = NA_real_, p.value = NA_real_, stringsAsFactors = FALSE
  )
}

#' Get the standard deviations and correlations of one grouping factor's random effects
#' @param covariance The covariance matrix of the group, with the attributes `stddev` and `correlation`.
#' @param group The name of the grouping factor.
#' @return A data frame with the columns group, term and estimate.
#' @noRd
.group_sd_cor <- function(covariance, group) {
  sds <- attr(covariance, "stddev")
  correlations <- attr(covariance, "correlation")
  lower <- which(lower.tri(correlations), arr.ind = TRUE)
  data.frame(
    group = group,
    term = c(paste0("sd__", names(sds)), sprintf("cor__%s.%s", names(sds)[lower[, "col"]], names(sds)[lower[, "row"]])),
    estimate = c(unname(sds), correlations[lower]),
    row.names = NULL, stringsAsFactors = FALSE
  )
}

#' Stack per-cohort data frames, adding a cohort column
#' @param rows A named list of data frames, named by cohort.
#' @return A data frame with the cohort column first.
#' @noRd
.bind_cohorts <- function(rows) {
  cohorts <- rep(names(rows), vapply(rows, nrow, integer(1)))
  cbind(cohort = cohorts, do.call(rbind, unname(rows)))
}

#' Add Wald confidence intervals using the normal approximation
#' @param rows A data frame with the columns estimate and std.error.
#' @param conf.int Logical: whether to add the interval.
#' @param conf.level The confidence level.
#' @return `rows`, with the columns conf.low and conf.high if `conf.int` is TRUE.
#' @noRd
.add_conf_int <- function(rows, conf.int, conf.level) {
  if (!conf.int) {
    return(rows)
  }
  z <- stats::qnorm(1 - (1 - conf.level) / 2)
  rows$conf.low <- rows$estimate - z * rows$std.error
  rows$conf.high <- rows$estimate + z * rows$std.error
  rows
}

#' Add confidence intervals, exponentiate if asked, and return a tibble
#' @param rows A data frame of tidy rows.
#' @param conf.int Logical: whether to add confidence intervals.
#' @param conf.level The confidence level.
#' @param exponentiate Logical: whether to exponentiate estimates and intervals.
#' @return A tibble.
#' @importFrom tibble as_tibble
#' @noRd
.format_tidy_rows <- function(rows, conf.int, conf.level, exponentiate) {
  rows <- .add_conf_int(rows, conf.int, conf.level)
  if (exponentiate) {
    rows <- .exponentiate(rows)
  }
  as_tibble(rows)
}

#' Exponentiate estimates and confidence limits, leaving standard errors and random-effect parameters
#' @param rows A data frame of tidy rows.
#' @return `rows` with estimate, conf.low and conf.high exponentiated.
#' @noRd
.exponentiate <- function(rows) {
  fixed <- if (is.null(rows$effect)) rep(TRUE, nrow(rows)) else rows$effect == "fixed"
  for (column in intersect(c("estimate", "conf.low", "conf.high"), names(rows))) {
    rows[[column]][fixed] <- exp(rows[[column]][fixed])
  }
  rows
}
