read_fixture <- function(name) readRDS(test_path("fixtures", paste0(name, ".rds")))
glm_gaussian <- read_fixture("glm_gaussian")
glm_binomial <- read_fixture("glm_binomial")
glmSLMA <- read_fixture("glmSLMA_full")
glmSLMA_binomial <- read_fixture("glmSLMA_binomial")
glmSLMA_no_metafor <- read_fixture("glmSLMA_no_metafor")
glmSLMA_study1_failed <- read_fixture("glmSLMA_study1_failed")
lmerSLMA <- read_fixture("lmerSLMA_full")
lmerSLMA_one_study <- read_fixture("lmerSLMA_one_study")
glmerSLMA <- read_fixture("glmerSLMA_full")

test_that("glance.dsGlm returns one row of counts and fit statistics", {
  out <- glance(glm_gaussian)

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 1)
  expect_named(out, c("nobs", "nmissing", "ncohorts", "deviance", "df.residual"))
  expect_equal(out$nobs, glm_gaussian$Nvalid)
  expect_equal(out$nmissing, glm_gaussian$Nmissing)
  expect_equal(out$ncohorts, 3)
  expect_equal(out$deviance, glm_gaussian$dev)
  expect_equal(out$df.residual, glm_gaussian$df)
  expect_equal(glance(glm_binomial)$nobs, glm_binomial$Nvalid)
})

test_that("glance.dsGlm labels the row for type both and errors for type split", {
  both <- glance(glm_gaussian, type = "both")

  expect_equal(both$cohort, "pooled")
  expect_equal(both[-1], glance(glm_gaussian))
  expect_error(glance(glm_gaussian, type = "split"), "no cohort rows")
})

test_that("glance.dsGlmSLMA returns one pooled row by default", {
  out <- glance(glmSLMA)

  expect_s3_class(out, "tbl_df")
  expect_equal(nrow(out), 1)
  expect_named(out, c(
    "nobs", "nmissing", "ncohorts", "null.deviance", "df.null", "logLik", "AIC", "BIC", "deviance", "df.residual",
    "converged"
  ))
  expect_equal(out$nobs, glm_gaussian$Nvalid)
  expect_equal(out$nmissing, glm_gaussian$Nmissing)
  expect_equal(out$ncohorts, 3)
  expect_true(out$converged)
  expect_true(all(is.na(out[c("null.deviance", "df.null", "logLik", "AIC", "BIC", "deviance", "df.residual")])))
})

test_that("glance.dsGlmSLMA gives one row per cohort for type split", {
  out <- glance(glmSLMA, type = "split")
  server_1 <- glmSLMA$output.summary$server_1
  log_lik <- server_1$rank + 1 - server_1$aic / 2

  expect_equal(out$cohort, c("server_1", "server_2", "server_3"))
  expect_true(all(is.na(out$ncohorts)))
  expect_equal(out$nobs[1], server_1$Nvalid)
  expect_equal(out$null.deviance[1], server_1$deviance.null)
  expect_equal(out$df.null[1], server_1$df.null)
  expect_equal(out$AIC[1], server_1$aic)
  expect_equal(out$logLik[1], log_lik)
  expect_equal(out$BIC[1], -2 * log_lik + log(server_1$Nvalid) * (server_1$rank + 1))
  expect_equal(out$deviance[1], server_1$deviance.resid)
  expect_equal(out$df.residual[1], server_1$df.resid)
  expect_equal(out$converged, rep(TRUE, 3))

  binomial <- glmSLMA_binomial$output.summary$server_1
  expect_equal(glance(glmSLMA_binomial, type = "split")$logLik[1], binomial$rank - binomial$aic / 2)
})

test_that("glance.dsGlmSLMA type both is split followed by the pooled row", {
  both <- glance(glmSLMA, type = "both")
  pooled <- glance(glmSLMA)

  expect_equal(both[1:3, ], glance(glmSLMA, type = "split"))
  expect_equal(both$cohort[4], "pooled")
  expect_equal(both[4, -1], pooled)
})

test_that("glance.dsGlmSLMA warns about and leaves out cohorts without estimates", {
  expect_warning(out <- glance(glmSLMA_study1_failed, type = "split"), "server_1")
  expect_equal(out$cohort, c("server_2", "server_3"))

  expect_warning(pooled <- glance(glmSLMA_study1_failed), "server_1")
  expect_equal(pooled$ncohorts, 2)
  expect_equal(pooled$nobs, sum(out$nobs))
})

test_that("glance.dsGlmSLMA reports a cohort that did not converge", {
  failed <- glmSLMA
  failed$output.summary$server_2$converged <- FALSE

  expect_equal(glance(failed, type = "split")$converged, c(TRUE, FALSE, TRUE))
  expect_false(glance(failed)$converged)
})

test_that("glance.dsGlmSLMA does not need pooled estimates", {
  expect_no_message(out <- glance(glmSLMA_no_metafor))
  expect_equal(out$nobs, glm_gaussian$Nvalid)
})

test_that("glance.dsLmerSLMA returns broom.mixed fit statistics per cohort", {
  out <- glance(lmerSLMA, type = "split")
  server_1 <- lmerSLMA$output.summary$server_1
  log_lik <- as.numeric(server_1$logLik)
  parameters <- attr(server_1$logLik, "df")

  expect_named(out, c(
    "cohort", "nobs", "nmissing", "ncohorts", "sigma", "logLik", "AIC", "BIC", "REMLcrit", "df.residual", "converged"
  ))
  expect_equal(out$nobs[1], server_1$Nvalid)
  expect_equal(out$sigma[1], server_1$sigma)
  expect_equal(out$logLik[1], log_lik)
  expect_equal(out$AIC[1], -2 * log_lik + 2 * parameters)
  expect_equal(out$BIC[1], -2 * log_lik + log(server_1$Nvalid) * parameters)
  expect_equal(out$REMLcrit[1], unname(server_1$AICtab[["REML"]]))
  expect_equal(out$df.residual[1], server_1$Nvalid - parameters)
  expect_equal(out$converged, rep(FALSE, 3))
})

test_that("glance.dsLmerSLMA pools the counts and convergence", {
  out <- glance(lmerSLMA)

  expect_equal(out$nobs, sum(vapply(lmerSLMA$output.summary, `[[`, numeric(1), "Nvalid")))
  expect_equal(out$ncohorts, 3)
  expect_false(out$converged)
  expect_true(all(is.na(out[c("sigma", "logLik", "AIC", "BIC", "REMLcrit", "df.residual")])))

  one <- glance(lmerSLMA_one_study)
  expect_equal(one$ncohorts, 1)
  expect_true(one$converged)
  expect_equal(glance(lmerSLMA, type = "both")[4, -1], out)
})

test_that("glance.dsLmerSLMA reports the deviance for a model fitted by maximum likelihood", {
  ml <- lmerSLMA
  for (cohort in names(ml$output.summary)) {
    ml$output.summary[[cohort]]$devcomp$dims[["REML"]] <- 0
  }
  out <- glance(ml, type = "split")

  expect_false("REMLcrit" %in% names(out))
  log_liks <- vapply(ml$output.summary, function(study) as.numeric(study$logLik), numeric(1))
  expect_equal(out$deviance, -2 * unname(log_liks))
})

test_that("glance.dsGlmerSLMA matches the fit statistics lme4 reports", {
  out <- glance(glmerSLMA, type = "split")
  aic_table <- glmerSLMA$output.summary$server_1$AICtab

  expect_s3_class(glmerSLMA, "dsGlmerSLMA")
  expect_equal(out$AIC[1], unname(aic_table[["AIC"]]))
  expect_equal(out$BIC[1], unname(aic_table[["BIC"]]))
  expect_equal(out$deviance[1], unname(aic_table[["-2*log(L)"]]))
  expect_equal(out$df.residual[1], unname(aic_table[["df.resid"]]))
  expect_equal(out$sigma[1], 1)
  expect_false("REMLcrit" %in% names(out))
  expect_equal(out$converged, rep(TRUE, 3))
})

test_that("modelsummary shows a goodness-of-fit block for DataSHIELD models", {
  skip_if_not_installed("modelsummary")
  withr::local_envvar(R_USER_CONFIG_DIR = tempdir())

  expect_no_warning(out <- modelsummary::modelsummary(
    list(gaussian = glm_gaussian, binomial = glm_binomial), output = "data.frame"
  ))
  expect_true("Num.Obs." %in% out$term)
  expect_equal(out$gaussian[out$term == "Num.Obs."], as.character(glm_gaussian$Nvalid))

  slma <- modelsummary::modelsummary(
    glmSLMA, shape = term + cohort ~ model, output = "data.frame", gof_map = c("nobs", "AIC", "converged")
  )
  expect_true(all(c("Num.Obs.", "Converged") %in% slma$term))
})
