# Captures ds.glm, ds.glmSLMA, ds.lmerSLMA and ds.glmerSLMA results as fixtures for the tidy() tests,
# so the tests run without a server and without the dsBaseClient version installed by CI.
# Needs a local Armadillo on http://localhost:8080 (admin/admin) holding dsBaseClient's test tables
# datashield/cnsim/CNSIM1-3 and datashield/cluster/CLUSTER_INT1-3, with dsBase 7.0.0.9000 on the
# default profile, and dsBaseClient >= 7.0.0. Set DSBASECLIENT_SRC to load dsBaseClient from source.
# Run from the package root: Rscript tests/testthat/fixtures/make-fixtures.R
suppressPackageStartupMessages({
  library(DSI)
  library(DSMolgenisArmadillo)
})
src <- Sys.getenv("DSBASECLIENT_SRC")
if (nzchar(src)) pkgload::load_all(src, quiet = TRUE) else library(dsBaseClient)
out_dir <- file.path("tests", "testthat", "fixtures")

login <- function(folder, table, variables) {
  builder <- newDSLoginBuilder()
  for (i in 1:3) {
    builder$append(
      server = paste0("server_", i), url = "http://localhost:8080", user = "admin", password = "admin",
      table = file.path("datashield", folder, paste0(table, i)), driver = "ArmadilloDriver"
    )
  }
  datashield.login(builder$build(), assign = TRUE, symbol = "D", variables = variables)
}

drop_envs <- function(x) {
  if (inherits(x, "formula")) {
    environment(x) <- globalenv()
  } else if (is.call(x)) {
    x <- as.call(lapply(as.list(x), drop_envs))
  } else if (is.list(x) && !is.data.frame(x)) {
    x[] <- lapply(x, drop_envs)
  }
  x
}
save_fixture <- function(x, name) saveRDS(drop_envs(x), file.path(out_dir, paste0(name, ".rds")))

conns <- login("cnsim", "CNSIM", c("LAB_TSC", "LAB_TRIG", "LAB_HDL", "GENDER", "DIS_DIAB"))
save_fixture(ds.glm("D$LAB_TSC ~ D$LAB_TRIG", family = "gaussian", datasources = conns), "glm_gaussian")
save_fixture(ds.glm("D$DIS_DIAB ~ D$LAB_HDL + D$GENDER", family = "binomial", datasources = conns), "glm_binomial")
save_fixture(ds.glmSLMA("D$LAB_TSC ~ D$LAB_TRIG", family = "gaussian", datasources = conns), "glmSLMA_full")
save_fixture(
  ds.glmSLMA("D$DIS_DIAB ~ D$LAB_HDL + D$GENDER", family = "binomial", datasources = conns),
  "glmSLMA_binomial"
)
save_fixture(
  ds.glmSLMA("D$LAB_TSC ~ D$LAB_TRIG", family = "gaussian", combine.with.metafor = FALSE, datasources = conns),
  "glmSLMA_no_metafor"
)
ds.assign(toAssign = "D", newobj = "D.small", datasources = conns[2:3])
ds.dataFrameSubset(
  df.name = "D", V1.name = "D$LAB_TSC", V2.name = "9.5", Boolean.operator = ">", keep.NAs = FALSE,
  newobj = "D.small", datasources = conns[1]
)
save_fixture(
  ds.glmSLMA("LAB_TSC ~ LAB_TRIG", family = "gaussian", dataName = "D.small", datasources = conns),
  "glmSLMA_study1_failed"
)
datashield.logout(conns)

conns <- login("cluster", "CLUSTER_INT", c("incid_rate", "trtGrp", "Male", "idDoctor", "BMI"))
save_fixture(
  ds.lmerSLMA("BMI ~ trtGrp + Male + (1 + trtGrp | idDoctor)", dataName = "D", datasources = conns),
  "lmerSLMA_full"
)
save_fixture(
  ds.lmerSLMA("BMI ~ trtGrp + Male + (1 | idDoctor)", dataName = "D", datasources = conns[1]),
  "lmerSLMA_one_study"
)
save_fixture(
  ds.glmerSLMA("incid_rate ~ trtGrp + Male + (1 | idDoctor)", family = "poisson", dataName = "D", datasources = conns),
  "glmerSLMA_full"
)
datashield.logout(conns)
