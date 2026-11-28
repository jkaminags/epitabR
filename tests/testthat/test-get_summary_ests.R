test_that("conf.level argument works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  epi_tab_ir <- readRDS(test_path("fixtures", "epi_tab_strat_ir.rds"))
  est.95 <- get_summary_ests(epi_tab, "CC", 0.95)[1]
  est.50 <- get_summary_ests(epi_tab, "CI", 0.50)[1]
  est.99 <- get_summary_ests(epi_tab_ir, "IR", 0.99)[1]

  expect_match(est.95, "2\\.18.+, 3\\.30")
  expect_match(est.50, "1\\.76.+, 1\\.92")
  expect_match(est.99, "0\\.80.+, 1\\.38")
})


test_that("case-control OR calculation works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.cc <- get_summary_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[1], "2\\.685")
})

test_that("case-control CI calculation works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.cc <- get_summary_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[1], "2\\.18.+, 3\\.30")
})

test_that("case-control homogeneity test works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.cc <- get_summary_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[3], "3\\.26")
  expect_match(est.cc[3], "p = 0\\.07")
})

test_that("case-control p-val and test stat calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.cc <- get_summary_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[2], "89\\.9")
  expect_match(est.cc[2], "p < 0\\.00")
})

test_that("case-noncase CID/CIR calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.ci <- get_summary_ests(epi_tab, "CI", 0.95)
  # CIR
  expect_match(est.ci[1], "1\\.84")
  # CID
  expect_match(est.ci[4], "0\\.22")
})

test_that("case-noncase CI calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.ci <- get_summary_ests(epi_tab, "CI", 0.95)
  # CIR
  expect_match(est.ci[1], "1\\.62.+, 2\\.08")
  # CID
  expect_match(est.ci[4], "0\\.18.+, 0\\.27")
})

test_that("case-noncase homogeneity test works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.ci <- get_summary_ests(epi_tab, "CI", 0.95)
  # CIR
  expect_match(est.ci[2], "3\\.0")
  expect_match(est.ci[2], "p = 0\\.08")
  # CID
  expect_match(est.ci[5], "3\\.3")
  expect_match(est.ci[5], "p = 0\\.06")
})

test_that("case-noncase p-val and test stat calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat.rds"))
  est.ci <- get_summary_ests(epi_tab, "CI", 0.95)
  expect_match(est.ci[7], "90\\.")
  expect_match(est.ci[7], "p < 0\\.00")
})

test_that("case-person-time IRD/IRR calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat_ir.rds"))
  est.ir <- get_summary_ests(epi_tab, "IR", 0.95)
  # IRR
  expect_match(est.ir[1], "1\\.05")
  # IRD
  expect_match(est.ir[4], "0\\.0003")
})

test_that("case-person-time CI calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat_ir.rds"))
  est.ir <- get_summary_ests(epi_tab, "IR", 0.95)
  # IRR
  expect_match(est.ir[1], "0\\.85.+, 1\\.30")
  # IRD
  expect_match(est.ir[4], "-0\\.0011.+, 0\\.001")
})

test_that("case-control homogeneity test works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat_ir.rds"))
  est.ir <- get_summary_ests(epi_tab, "IR", 0.95)
  # IRR
  expect_match(est.ir[2], "15\\.2")
  # IRD
  expect_match(est.ir[5], "13\\.8")
})

test_that("case-person-time p-val and test stat calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_strat_ir.rds"))
  est.ir <- get_summary_ests(epi_tab, "IR", 0.95)
  expect_match(est.ir[7], "0\\.2")
  expect_match(est.ir[7], "p = 0\\.61")
})

