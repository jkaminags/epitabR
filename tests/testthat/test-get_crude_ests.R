test_that("conf.level argument works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  epi_tab_ir <- readRDS(test_path("fixtures", "epi_tab_crude_ir.rds"))
  est.95 <- get_crude_ests(epi_tab, "CC", 0.95)[1]
  est.50 <- get_crude_ests(epi_tab, "CC", 0.50)[1]
  est.99 <- get_crude_ests(epi_tab, "CI", 0.99)[2]
  est.90 <- get_crude_ests(epi_tab_ir, "IR", 0.90)[2]

  expect_match(est.95, "2\\.19.+, 3\\.29")
  expect_match(est.50, "2\\.50.+, 2\\.88")
  expect_match(est.99, "1\\.56.+, 2\\.15")
  expect_match(est.90, "0\\.65.+, 0\\.99")
})


test_that("case-control OR calculation works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  est.cc <- get_crude_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[1], "2\\.687")
})

test_that("case-control CI calculation works", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  est.cc <- get_crude_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[1], "2\\.19.+, 3\\.29")
})

test_that("case-control p-val and test stat calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  est.cc <- get_crude_ests(epi_tab, "CC", 0.95)
  expect_match(est.cc[2], "92\\.6")
  expect_match(est.cc[2], "p < 0\\.00")
})

test_that("case-noncase CID/CIR calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  est.ci <- get_crude_ests(epi_tab, "CI", 0.95)
  # CID
  expect_match(est.ci[1], "0\\.22")
  # CIR
  expect_match(est.ci[2], "1\\.83")
})

test_that("case-noncase CI calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  est.ci <- get_crude_ests(epi_tab, "CI", 0.95)
  # CID
  expect_match(est.ci[1], "0\\.18.+, 0\\.27")
  # CIR
  expect_match(est.ci[2], "1\\.62.+, 2\\.07")
})

test_that("case-noncase p-val and test stat calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude.rds"))
  est.ci <- get_crude_ests(epi_tab, "CI", 0.95)
  expect_match(est.ci[3], "92\\.7")
  expect_match(est.ci[3], "p < 0\\.00")
})

test_that("case-person-time IRD/IRR calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude_ir.rds"))
  est.ir <- get_crude_ests(epi_tab, "IR", 0.95)
  # IRD
  expect_match(est.ir[1], "-0\\.0017")
  # IRR
  expect_match(est.ir[2], "0\\.80")
})

test_that("case-person-time CI calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude_ir.rds"))
  est.ir <- get_crude_ests(epi_tab, "IR", 0.95)
  # IRD
  expect_match(est.ir[1], "-0\\.003.+, 0\\.0002")
  # IRR
  expect_match(est.ir[2], "0\\.62.+, 1\\.03")
})

test_that("case-person-time p-val and test stat calculations work", {
  epi_tab <- readRDS(test_path("fixtures", "epi_tab_crude_ir.rds"))
  est.ir <- get_crude_ests(epi_tab, "IR", 0.95)
  expect_match(est.ir[3], "2\\.81")
  expect_match(est.ir[3], "p = 0\\.09")
})

