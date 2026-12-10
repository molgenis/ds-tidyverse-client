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

heterogeneity <- function(x, method) {
  rows <- x$SLMA.heterogeneity
  rows[rows$method == method, ]
}

test_that("tidy.dsGlm returns the coefficients as one pooled block", {
  out <- tidy(glm_gaussian)

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("cohort", "term", "estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high"))
  expect_equal(out$cohort, rep("pooled", 2))
  expect_equal(out$term, c("(Intercept)", "D$LAB_TRIG"))
  expect_equal(out$estimate, unname(glm_gaussian$coefficients[, "Estimate"]))
  expect_equal(out$std.error, unname(glm_gaussian$coefficients[, "Std. Error"]))
  expect_equal(out$statistic, unname(glm_gaussian$coefficients[, "z-value"]))
  expect_equal(out$p.value, unname(glm_gaussian$coefficients[, "p-value"]))
  expect_equal(tidy(glm_gaussian, type = "combine"), out)
})

test_that("tidy.dsGlm errors for type split", {
  expect_error(tidy(glm_gaussian, type = "split"), "no cohort rows")
})

test_that("tidy.dsGlm confidence intervals match those of ds.glm", {
  out <- tidy(glm_gaussian)
  expect_equal(out$conf.low, unname(glm_gaussian$coefficients[, "low0.95CI"]))
  expect_false("conf.low" %in% names(tidy(glm_gaussian, conf.int = FALSE)))
  expect_equal(out$conf.high, unname(glm_gaussian$coefficients[, "high0.95CI"]))

  narrower <- tidy(glm_gaussian, conf.int = TRUE, conf.level = 0.9)
  expect_true(all(narrower$conf.low > out$conf.low))
  expect_true(all(narrower$conf.high < out$conf.high))

  binomial <- tidy(glm_binomial)
  expect_equal(binomial$conf.low, unname(glm_binomial$coefficients[, "low0.95CI.LP"]))
  expect_equal(binomial$conf.high, unname(glm_binomial$coefficients[, "high0.95CI.LP"]))
})

test_that("tidy.dsGlm exponentiates estimates and intervals on request", {
  coefficients <- glm_binomial$coefficients
  out <- tidy(glm_binomial, exponentiate = TRUE)

  expect_equal(out$estimate, exp(unname(coefficients[, "Estimate"])))
  expect_equal(out$estimate[-1], unname(coefficients[-1, "P_OR"]))
  expect_equal(out$std.error, unname(coefficients[, "Std. Error"]))
  expect_equal(out$conf.low, exp(unname(coefficients[, "low0.95CI.LP"])))
  expect_equal(out$conf.high, exp(unname(coefficients[, "high0.95CI.LP"])))
  expect_equal(tidy(glm_binomial)$estimate, unname(coefficients[, "Estimate"]))
  expect_equal(tidy(glm_gaussian, exponentiate = TRUE)$estimate, exp(unname(glm_gaussian$coefficients[, "Estimate"])))
})

test_that("tidy.dsGlm keeps the term of a one-term model", {
  one_term <- glm_gaussian
  one_term$coefficients <- one_term$coefficients[1, , drop = FALSE]

  expect_equal(tidy(one_term)$term, "(Intercept)")
})

test_that("tidy.dsGlmSLMA returns a block per cohort then the pooled rows", {
  out <- tidy(glmSLMA)
  server_2 <- glmSLMA$output.summary$server_2$coefficients

  expect_s3_class(out, "tbl_df")
  expect_named(out, c("cohort", "term", "estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high"))
  expect_equal(out$cohort, rep(c("server_1", "server_2", "server_3", "pooled"), each = 2))
  expect_equal(out$term, rep(c("(Intercept)", "D$LAB_TRIG"), 4))
  expect_equal(out$estimate[3:4], unname(server_2[, "Estimate"]))
  expect_equal(out$std.error[3:4], unname(server_2[, "Std. Error"]))
  expect_equal(out$statistic[3:4], unname(server_2[, "t value"]))
  expect_equal(out$p.value[3:4], unname(server_2[, "Pr(>|t|)"]))
})

test_that("tidy.dsGlmSLMA takes the pooled rows from the chosen method", {
  for (method in c("REML", "ML", "FE")) {
    out <- tidy(glmSLMA, type = "combine", method = method)
    tests <- heterogeneity(glmSLMA, method)

    expect_equal(out$cohort, rep("pooled", 2))
    expect_equal(out$term, tests$coefficient)
    expect_equal(out$estimate, unname(glmSLMA$SLMA.pooled.ests.matrix[, paste0("pooled.", method)]))
    expect_equal(out$std.error, unname(glmSLMA$SLMA.pooled.ests.matrix[, paste0("se.", method)]))
    expect_equal(out$statistic, tests$z)
    expect_equal(out$p.value, tests$p)
  }
  expect_equal(tidy(glmSLMA, type = "combine"), tidy(glmSLMA, type = "combine", method = "REML"))
})

test_that("tidy.dsGlmSLMA type both is split followed by combine", {
  expect_equal(tidy(glmSLMA), rbind(tidy(glmSLMA, type = "split"), tidy(glmSLMA, type = "combine")))
})

test_that("tidy.dsGlmSLMA exponentiates cohort and pooled rows on request", {
  out <- tidy(glmSLMA_binomial, exponentiate = TRUE)
  server_1 <- glmSLMA_binomial$output.summary$server_1$coefficients
  pooled <- glmSLMA_binomial$SLMA.pooled.ests.matrix

  expect_equal(out$estimate[1:3], exp(unname(server_1[, "Estimate"])))
  expect_equal(out$std.error[1:3], unname(server_1[, "Std. Error"]))
  expect_equal(out$estimate[10:12], exp(unname(pooled[, "pooled.REML"])))
  expect_equal(tidy(glmSLMA_binomial)$estimate[1:3], unname(server_1[, "Estimate"]))
})

test_that("tidy.dsGlmSLMA adds heterogeneity statistics to the pooled rows on request", {
  out <- tidy(glmSLMA, heterogeneity = TRUE, method = "FE")
  tests <- heterogeneity(glmSLMA, "FE")
  pooled <- out$cohort == "pooled"

  expect_equal(names(out)[9:12], c("tau2", "I2", "Q", "Qp"))
  expect_equal(out$tau2[pooled], tests$tau2)
  expect_equal(out$I2[pooled], tests$I2)
  expect_equal(out$Q[pooled], tests$Q)
  expect_equal(out$Qp[pooled], tests$Qp)
  expect_true(all(is.na(out$Q[!pooled])))
  expect_false("tau2" %in% names(tidy(glmSLMA)))
  expect_true(all(is.na(suppressMessages(tidy(glmSLMA_no_metafor, heterogeneity = TRUE))$Q)))
})

test_that("tidy.dsLmerSLMA adds heterogeneity statistics to the pooled fixed effects only", {
  out <- tidy(lmerSLMA, heterogeneity = TRUE)
  pooled <- out$cohort == "pooled"

  expect_equal(out$I2[pooled], heterogeneity(lmerSLMA, "REML")$I2)
  expect_true(all(is.na(out$I2[!pooled])))
})

test_that("tidy.dsGlmSLMA informs and returns the cohort rows when there are no pooled estimates", {
  expect_message(out <- tidy(glmSLMA_no_metafor), "no pooled estimates")
  expect_equal(unique(out$cohort), c("server_1", "server_2", "server_3"))
  expect_error(tidy(glmSLMA_no_metafor, type = "combine"), "no pooled estimates")
  expect_no_message(tidy(glmSLMA_no_metafor, type = "split"))
})

test_that("tidy.dsGlmSLMA warns about and leaves out cohorts without estimates", {
  expect_warning(out <- tidy(glmSLMA_study1_failed), "server_1")

  expect_equal(unique(out$cohort), c("server_2", "server_3", "pooled"))
  expect_equal(out$term[out$cohort == "pooled"], c("(Intercept)", "LAB_TRIG"))
  expect_warning(tidy(glmSLMA_study1_failed, type = "combine"), "server_1")
})

test_that("tidy.dsGlmSLMA still pools when every cohort summary failed, and errors when nothing is left", {
  failed <- glmSLMA_study1_failed$output.summary$server_1
  pooled_only <- glmSLMA_study1_failed
  pooled_only$output.summary <- list(server_1 = failed, server_2 = failed, server_3 = failed)
  expect_warning(out <- tidy(pooled_only, type = "combine"), "server_1")
  expect_equal(out$cohort, rep("pooled", 2))

  none <- pooled_only
  none$SLMA.pooled.ests.matrix <- NULL
  none$SLMA.heterogeneity <- NULL

  expect_error(suppressWarnings(tidy(none, type = "split")), "No cohort returned")
  expect_error(suppressWarnings(tidy(none, type = "combine")), "no pooled estimates")
})

test_that("tidy.dsLmerSLMA returns fixed and random-effect rows in broom.mixed form", {
  out <- tidy(lmerSLMA, conf.int = TRUE)
  server_1 <- lmerSLMA$output.summary$server_1
  first <- out[out$cohort == "server_1", ]

  expect_named(out, c(
    "cohort", "effect", "group", "term", "estimate", "std.error", "statistic", "p.value", "conf.low", "conf.high"
  ))
  expect_equal(first$effect, c(rep("fixed", 3), rep("ran_pars", 4)))
  expect_equal(first$group, c(NA, NA, NA, "idDoctor", "idDoctor", "idDoctor", "Residual"))
  expect_equal(first$term, c(
    "(Intercept)", "trtGrp1", "Male1", "sd__(Intercept)", "sd__trtGrp1", "cor__(Intercept).trtGrp1", "sd__Observation"
  ))
  expect_equal(first$estimate[1:3], unname(server_1$coefficients[, "Estimate"]))
  expect_equal(first$statistic[1:3], unname(server_1$coefficients[, "t value"]))
  expect_equal(first$estimate[4:5], unname(attr(server_1$varcor$idDoctor, "stddev")))
  expect_equal(first$estimate[6], attr(server_1$varcor$idDoctor, "correlation")[2, 1])
  expect_equal(first$estimate[7], attr(server_1$varcor, "sc"))
  expect_true(all(is.na(first$p.value)))
  expect_true(all(is.na(first$std.error[4:7])))
  expect_true(all(is.na(first$conf.low[4:7])))
  expect_false(anyNA(first$conf.low[1:3]))
})

test_that("tidy.dsLmerSLMA pools the fixed effects only", {
  out <- tidy(lmerSLMA, type = "combine")

  expect_equal(out$cohort, rep("pooled", 3))
  expect_equal(out$effect, rep("fixed", 3))
  expect_equal(out$estimate, unname(lmerSLMA$SLMA.pooled.ests.matrix[, "pooled.REML"]))
  expect_equal(out$p.value, heterogeneity(lmerSLMA, "REML")$p)
  expect_false(anyNA(out$p.value))
})

test_that("tidy.dsLmerSLMA exponentiates the fixed effects only", {
  plain <- tidy(lmerSLMA)
  out <- tidy(lmerSLMA, exponentiate = TRUE)
  fixed <- plain$effect == "fixed"

  expect_equal(out$estimate[fixed], exp(plain$estimate[fixed]))
  expect_equal(out$estimate[!fixed], plain$estimate[!fixed])
  expect_equal(out$std.error, plain$std.error)
})

test_that("tidy.dsLmerSLMA handles one cohort with a random intercept", {
  out <- tidy(lmerSLMA_one_study)

  expect_equal(unique(out$cohort), c("server_1", "pooled"))
  expect_equal(out$term[out$effect == "ran_pars"], c("sd__(Intercept)", "sd__Observation"))
  expect_equal(out$estimate[out$cohort == "pooled"], out$estimate[out$cohort == "server_1" & out$effect == "fixed"])
})

test_that("tidy.dsLmerSLMA type both is split followed by combine", {
  expect_equal(tidy(lmerSLMA), rbind(tidy(lmerSLMA, type = "split"), tidy(lmerSLMA, type = "combine")))
})

test_that("tidy.dsGlmerSLMA returns z tests and no residual row", {
  out <- tidy(glmerSLMA)
  server_1 <- glmerSLMA$output.summary$server_1
  first <- out[out$cohort == "server_1", ]

  expect_s3_class(glmerSLMA, "dsGlmerSLMA")
  expect_equal(first$term, c("(Intercept)", "trtGrp1", "Male1", "sd__(Intercept)"))
  expect_equal(first$estimate[1:3], unname(server_1$coefficients[, "Estimate"]))
  expect_equal(first$statistic[1:3], unname(server_1$coefficients[, "z value"]))
  expect_equal(first$p.value[1:3], unname(server_1$coefficients[, "Pr(>|z|)"]))
  expect_false("sd__Observation" %in% out$term)
  expect_equal(out, rbind(tidy(glmerSLMA, type = "split"), tidy(glmerSLMA, type = "combine")))
})

test_that("modelsummary renders ds.glm models", {
  skip_if_not_installed("modelsummary")

  one <- suppressWarnings(modelsummary::modelsummary(glm_gaussian, output = "data.frame", gof_map = NA))
  expect_true("D$LAB_TRIG" %in% one$term)

  two <- suppressWarnings(modelsummary::modelsummary(
    list(gaussian = glm_gaussian, binomial = glm_binomial), output = "data.frame", gof_map = NA
  ))
  expect_true(all(c("gaussian", "binomial") %in% names(two)))
})

test_that("modelsummary renders SLMA models with a cohort layout", {
  skip_if_not_installed("modelsummary")

  glm_table <- suppressWarnings(modelsummary::modelsummary(
    glmSLMA, shape = term + cohort ~ model, output = "data.frame", gof_map = NA
  ))
  expect_true(all(c("server_1", "server_2", "server_3", "pooled") %in% glm_table$cohort))

  mixed_table <- suppressWarnings(modelsummary::modelsummary(
    lmerSLMA, shape = term + group + cohort ~ model, output = "data.frame", gof_map = NA
  ))
  expect_true("sd__Observation" %in% mixed_table$term)
})
