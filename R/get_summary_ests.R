#' Calculate Summary (Stratified) Epidemiological Estimates
#'
#' @description
#' Takes a list of 2x2 tables generated from `make_epi_table` and
#' prints calculated stratified estimates depending on data type
#' (odds ratio for case-control, cumulative incidence difference/ratios for
#' case-noncase, incidence rate difference/ratios for case-person-time). Meant
#' for internal use within `epitab` and `epitabi` function.
#'
#' @param epi_table_list A list of 2x2 table with margins, from `make_epi_table`
#' @param type Type of data. CI for case-noncase, CC for case-control,
#'  IR for case-person-time
#' @param conf.level Confidence level for construction of confidence intervals.
#'  Defaults to 0.95 (95% confidence).
#'
#' @export
#'
get_summary_ests <- function(epi_table_list, type=c("CI", "CC", "IR"),
                             conf.level = 0.95) {
  if(type == "CI") res <- get_summary_ests_ci(epi_table_list, conf.level)
  if(type == "CC") res <- get_summary_ests_cc(epi_table_list, conf.level)
  if(type == "IR") res <- get_summary_ests_ir(epi_table_list, conf.level)
  res
}

# Internal, does math for case-control math
get_summary_ests_cc <- function(epi_table_list, conf.level) {
  # Calculate Mantel-Haenszel odds ratio
  len_etl <- length(epi_table_list)
  numer_mh <- 0
  denom_mh <- 0

  # Calculate Robins-Greenland-Breslow variance for the MH odds ratio
  axdt_sum <- 0 # sum all then square
  bxct_sum <- 0 # sum all then square
  axdt <- 0
  apdt <- 0
  bxct <- 0
  bpct <- 0
  numer_1 <- 0
  numer_2 <- 0
  numer_3 <- 0
  numer_4 <- 0

  # Calculate test statistic for test of exposure-outcome assoc.
  x_sum <- 0
  ev_x0_sum <- 0
  var_x0_sum <- 0

  # Calculate test statistic for homogeneity test
  ln_or <- c()
  var_or <- c()

  for (i in 1:len_etl) {
    etl_i <- epi_table_list[[i]]
    # Quantities for MH OR
    numer_i <- (etl_i[1,1] * etl_i[2,2]) / etl_i[3,3]
    denom_i <- (etl_i[1,2] * etl_i[2,1]) / etl_i[3,3]
    numer_mh <- numer_mh + numer_i
    denom_mh <- denom_mh + denom_i

    # Quantities for RGB variance
    axdt_i <- (etl_i[[1,1]] * etl_i[[2,2]]) / etl_i[[3,3]]
    apdt_i <- (etl_i[[1,1]] + etl_i[[2,2]]) / etl_i[[3,3]]
    bxct_i <- (etl_i[[1,2]] * etl_i[[2,1]]) / etl_i[[3,3]]
    bpct_i <- (etl_i[[1,2]] + etl_i[[2,1]]) / etl_i[[3,3]]
    axdt_sum <- axdt_sum + axdt_i
    bxct_sum <- bxct_sum + bxct_i
    numer_1 <- numer_1 + (axdt_i * apdt_i)
    numer_2 <- numer_2 + (axdt_i * bpct_i)
    numer_3 <- numer_3 + (bxct_i * apdt_i)
    numer_4 <- numer_4 + (bxct_i * bpct_i)

    # Quantities for test of exposure-outcome association
    x <- etl_i[1,1]
    x_sum <- x_sum + x
    ev_x0 <- (etl_i[3,1] * etl_i[1,3]) / etl_i[3,3]
    ev_x0_sum <- ev_x0_sum + ev_x0
    var_x0 <- (etl_i[1,3] * etl_i[2,3] * etl_i[3,1] * etl_i[3,2]) /
      (etl_i[3,3]^2 * (etl_i[3,3] - 1))
    var_x0_sum <- var_x0_sum + var_x0

    # Quantities for test of homoegeneity
    ln_or_i <- log((etl_i[1,1] * etl_i[2,2]) / (etl_i[1,2] * etl_i[2,1]))
    ln_or <- c(ln_or, ln_or_i)
    var_or_i <- (1/etl_i[1,1]) + (1/etl_i[1,2]) + (1/etl_i[2,1]) + (1/etl_i[2,2])
    var_or <- c(var_or, var_or_i)

  }
  or_mh <- numer_mh / denom_mh


  numer_2_full <- numer_2 + numer_3
  denom_2 <- axdt_sum * bxct_sum
  var_full <- 0.5 * (
    (numer_1 / (axdt_sum)^2) +
    (numer_2_full / (axdt_sum * bxct_sum)) +
    (numer_4 / (bxct_sum)^2)
  )

  # Calculate confidence interval
  z_val <- stats::qnorm((1-conf.level)/2, lower.tail = FALSE)
  lower_bound <- exp(log(or_mh) - (z_val * sqrt(var_full)))
  upper_bound <- exp(log(or_mh) + (z_val * sqrt(var_full)))
  output1 <- paste0("Mantel-Haenszel summary odds ratio (", (conf.level*100),
                    "% confidence interval): ", round(or_mh, 5), " (",
                    round(lower_bound, 5), ", ", round(upper_bound, 5), ")\n")

  # Perform test of significance
  test_stat_assoc <- (x_sum - ev_x0_sum)^2 / var_x0_sum
  dfs <- len_etl - 1
  p_val_assoc <- stats::pchisq(test_stat_assoc, df = 1, lower.tail = FALSE)
  if(p_val_assoc < 0.0001) {
    output2 <- paste0("Test for summary exposure-outcome association: X^2 = ",
                      round(test_stat_assoc, 5), " (p < 0.0001 with 1 dof)\n")
  } else {
    output2 <- paste0("Test for summary exposure-outcome association: X^2 = ",
                      round(test_stat_assoc, 5), " (p = ", round(p_val_assoc, 5),
                      " with 1 dof)\n")
  }

  # Perform test of homogeneity
  test_stat_hom <- sum((ln_or - log(or_mh))^2 / var_or)
  p_val_hom <- stats::pchisq(test_stat_hom, df = dfs, lower.tail = FALSE)
  if(p_val_hom < 0.0001) {
    output3 <- paste0("Test for homogeneity across strata: X^2 = ",
                      round(test_stat_hom, 5), " (p < 0.0001 with ", dfs,
                      " dof)\n")
  } else {
    output3 <- paste0("Test for homogeneity across strata: X^2 = ",
                      round(test_stat_hom, 5), " (p = ", round(p_val_hom, 5),
                      " with ", dfs, " dof)\n")
  }
  return(c(output1, output2, output3))
}

# Internal, does math for cumulative incidence (case-noncase) data
get_summary_ests_ci <- function(epi_table_list, conf.level) {
  # get Mantel-Haenszel CI ratio and CID
  len_etl <- length(epi_table_list)
  numer_cir <- 0
  denom_cir <- 0
  numer_cid <- 0
  denom_cid <- 0

  # get variance of MH CIR
  numer_var_cir <- 0

  # get variance of MH CID
  numer_var_cid_1 <- 0
  numer_var_cid_2 <- 0
  denom_var_cid <- 0

  # get test stat for exposure-disease assoc
  x_sum <- 0
  ev_x0_sum <- 0
  var_x0_sum <- 0

  # get test stat for homogeneity
  # for CIR: sum( (ln(CIR) - ln(CIR MH))^2 ) / var(ln(CIR))
  # for CID: (CID - CID MH)^2 / var(CID) then sum
  ln_cir <- c()
  var_cir <- c()
  cid <- c()
  var_cid <- c()

  for (i in 1:len_etl) {
    etl_i <- epi_table_list[[i]]

    # MH CIR
    numer_cir <- numer_cir + ((etl_i[1,1] * etl_i[3,2]) / etl_i[3,3])
    denom_cir <- denom_cir + ((etl_i[1,2] * etl_i[3,1]) / etl_i[3,3])
    # MH CID
    numer_cid <- numer_cid +
      (((etl_i[1,1] * etl_i[3,2]) - (etl_i[1,2] * etl_i[3,1])) / etl_i[3,3])
    denom_cid <- denom_cid + ((etl_i[3,1] * etl_i[3,2])/ etl_i[3,3])

    # Variances of MH CIR and CID
    numer_var_cir <- numer_var_cir +
      (((etl_i[1,3] * etl_i[3,1] * etl_i[3,2]) -
          (etl_i[1,1] * etl_i[1,2] * etl_i[3,3])) / etl_i[3,3]^2)
    numer_var_cid_1 <- numer_var_cid_1 +
      ((etl_i[1,1]*etl_i[2,1]*etl_i[3,2]^2)/(etl_i[3,3]^2 * (etl_i[3,1] - 1)))
    numer_var_cid_2 <- numer_var_cid_2 +
      ((etl_i[1,2]*etl_i[2,2]*etl_i[3,1]^2)/(etl_i[3,3]^2 * (etl_i[3,2] - 1)))
    denom_var_cid <- denom_var_cid + ((etl_i[3,1] * etl_i[3,2])/etl_i[3,3])

    # Test of association
    x_sum <- x_sum + etl_i[1,1]
    ev_x0_sum <- ev_x0_sum + ((etl_i[1,3] * etl_i[3,1])/ etl_i[3,3])
    var_x0_sum <- var_x0_sum +
      ((etl_i[1,3] * etl_i[2,3] * etl_i[3,1] * etl_i[3,2])/etl_i[3,3]^3)

    # Test of homogeneity - CIR
    cir_i <- (etl_i[1,1] / etl_i[3,1]) / (etl_i[1,2] / etl_i[3,2])
    ln_cir <- c(ln_cir, log(cir_i))
    var_cir_i <- (etl_i[2,1] / (etl_i[1,1] * etl_i[3,1])) + (etl_i[2,2]/(etl_i[1,2]*etl_i[3,2]))
    var_cir <- c(var_cir, var_cir_i)

    # Test of homogeneity - CID
    cid_i <- (etl_i[1,1] / etl_i[3,1]) - (etl_i[1,2] / etl_i[3,2])
    cid <- c(cid, cid_i)
    var_cid_i <- ((etl_i[1,1]*etl_i[2,1])/etl_i[3,1]^3) + ((etl_i[1,2]*etl_i[2,2])/etl_i[3,2]^3)
    var_cid <- c(var_cid, var_cid_i)
  }

  cir_mh <- numer_cir / denom_cir
  cid_mh <- numer_cid / denom_cid
  denom_var_cir <- numer_cir * denom_cir
  var_cir_full <- numer_var_cir / denom_var_cir
  var_cid_full <- (numer_var_cid_1 + numer_var_cid_2) / denom_var_cid^2

  # Calculate CIs for CIR and CID
  z_val <- stats::qnorm((1-conf.level)/2, lower.tail = FALSE)
  dfs <- len_etl - 1
  lower_bound_cir <- exp(log(cir_mh) - (z_val * sqrt(var_cir_full)))
  upper_bound_cir <- exp(log(cir_mh) + (z_val * sqrt(var_cir_full)))
  lower_bound_cid <- cid_mh - (z_val * sqrt(var_cid_full))
  upper_bound_cid <- cid_mh + (z_val * sqrt(var_cid_full))

  # Summary CIR, CI, & homogeneity p-value
  test_stat_hom_cir <- sum((ln_cir - log(cir_mh))^2 / var_cir)
  p_val_hom_cir <- stats::pchisq(test_stat_hom_cir, df = dfs, lower.tail = FALSE)
  output1 <- paste0("Mantel-Haenszel summary CIR (", (conf.level*100),
                    "% confidence interval): ", round(cir_mh, 5), " (",
                    round(lower_bound_cir, 5), ", ", round(upper_bound_cir, 5), ")\n")
  if(p_val_hom_cir < 0.0001) {
    output2 <- paste0("Test for CIR homogeneity across strata: X^2 = ",
                      round(test_stat_hom_cir, 5), " (p < 0.0001 with ", dfs,
                      " dof)\n")
  } else {
    output2 <- paste0("Test for CIR homogeneity across strata: X^2 = ",
                      round(test_stat_hom_cir, 5), " (p = ", round(p_val_hom_cir, 5),
                      " with ", dfs, " dof)\n")
  }

  # Summary CID, CI, & homogeneity p-value
  test_stat_hom_cid <- sum((cid - cid_mh)^2 / var_cid)
  p_val_hom_cid <- stats::pchisq(test_stat_hom_cid, df = dfs, lower.tail = FALSE)
  output3 <- paste0("Mantel-Haenszel summary CID (", (conf.level*100),
                    "% confidence interval): ", round(cid_mh, 5), " (",
                    round(lower_bound_cid, 5), ", ", round(upper_bound_cid, 5), ")\n")

  if(p_val_hom_cid < 0.0001) {
    output4 <- paste0("Test for CID homogeneity across strata: X^2 = ",
                      round(test_stat_hom_cid, 5), " (p < 0.0001 with ", dfs,
                      " dof)\n")
  } else {
    output4 <- paste0("Test for CID homogeneity across strata: X^2 = ",
                      round(test_stat_hom_cid, 5), " (p = ", round(p_val_hom_cid, 5),
                      " with ", dfs, " dof)\n")
  }

  # Test of association
  test_stat_assoc <- (x_sum - ev_x0_sum)^2 / var_x0_sum
  p_val_assoc <- stats::pchisq(test_stat_assoc, df = 1, lower.tail = FALSE)
  if(p_val_assoc < 0.0001) {
    output5 <- paste0("Test for summary exposure-outcome association: X^2 = ",
                      round(test_stat_assoc, 5), " (p < 0.0001 with 1 dof)\n")
  } else {
    output5 <- paste0("Test for summary exposure-outcome association: X^2 = ",
                      round(test_stat_assoc, 5), " (p = ", round(p_val_assoc, 5),
                      " with 1 dof)\n")
  }
  return(c(output1, output2, "\n", output3, output4, "\n", output5))
}

# Internal, does math for incidence rate data
get_summary_ests_ir <- function(epi_table_list, conf.level) {
  len_etl <- length(epi_table_list)
  # Get MH IRR and IRD
  numer_irr <- 0
  denom_irr <- 0
  numer_ird <- 0
  denom_ird <- 0

  # get variance of MH CIR
  numer_var_irr <- 0

  # get variance of MH CID
  numer_var_ird <- 0
  denom_var_ird <- 0

  # get test stat for exposure-disease assoc
  x_sum <- 0
  ev_x0_sum <- 0
  var_x0_sum <- 0

  # get test stat for homogeneity
  ln_irr <- c()
  var_irr <- c()
  ird <- c()
  var_ird <- c()

  for(i in 1:len_etl) {
    etl_i <- epi_table_list[[i]]

    # MH IRR and IRR
    numer_irr <- numer_irr + ((etl_i[1,1]*etl_i[2,2])/etl_i[2,3])
    denom_irr <- denom_irr + ((etl_i[1,2]*etl_i[2,1])/etl_i[2,3])
    numer_ird <- numer_ird + (
      ((etl_i[1,1]*etl_i[2,2]) - (etl_i[1,2]*etl_i[2,1]))
      /etl_i[2,3])
    denom_ird <- denom_ird + ((etl_i[2,1]*etl_i[2,2])/etl_i[2,3])

    # MH IRR and IRD variances
    numer_var_irr <- numer_var_irr + ((etl_i[1,3]*etl_i[2,1]*etl_i[2,2])/etl_i[2,3]^2)
    numer_var_ird <- numer_var_ird + (((etl_i[1,1]*etl_i[2,2]^2)+(etl_i[1,2]*etl_i[2,1]^2))/etl_i[2,3]^2)
    denom_var_ird <- denom_var_ird + ((etl_i[2,1]*etl_i[2,2])/etl_i[2,3])

    # Test of association
    x_sum <- x_sum + etl_i[1,1]
    ev_x0_sum <- ev_x0_sum + ((etl_i[1,3]*etl_i[2,1])/etl_i[2,3])
    var_x0_sum <- var_x0_sum + ((etl_i[1,3]*etl_i[2,1]*etl_i[2,2])/etl_i[2,3]^2)

    # Test of homogeneity - IRR
    irr_i <- (etl_i[1,1]/etl_i[2,1])/(etl_i[1,2]/etl_i[2,2])
    ln_irr <- c(ln_irr, log(irr_i))
    var_irr <- c(var_irr, (1/etl_i[1,1]) + (1/etl_i[1,2]))

    # Test of homogeneity - IRD
    ird_i <- (etl_i[1,1]/etl_i[2,1]) - (etl_i[1,2]/etl_i[2,2])
    var_ird_i <- (etl_i[1,1]/etl_i[2,1]^2) + (etl_i[1,2]/etl_i[2,2]^2)
    ird <- c(ird, ird_i)
    var_ird <- c(var_ird, var_ird_i)
  }

  irr_mh <- numer_irr / denom_irr
  ird_mh <- numer_ird / denom_ird
  var_irr_full <- numer_var_irr / (numer_irr * denom_irr)
  var_ird_full <- numer_var_ird / denom_var_ird^2

  # Calculate CIs for IRR and IRD
  z_val <- stats::qnorm((1-conf.level)/2, lower.tail = FALSE)
  dfs <- len_etl - 1
  lower_bound_irr <- exp(log(irr_mh) - (z_val * sqrt(var_irr_full)))
  upper_bound_irr <- exp(log(irr_mh) + (z_val * sqrt(var_irr_full)))
  lower_bound_ird <- ird_mh - (z_val * sqrt(var_ird_full))
  upper_bound_ird <- ird_mh + (z_val * sqrt(var_ird_full))

  # Summary IRR, CI, & homogeneity p-value
  test_stat_hom_irr <- sum((ln_irr - log(irr_mh))^2 / var_irr)
  p_val_hom_irr <- stats::pchisq(test_stat_hom_irr, df = dfs, lower.tail = FALSE)
  output1 <- paste0("Mantel-Haenszel summary IRR (", (conf.level*100),
                    "% confidence interval): ", round(irr_mh, 5), " (",
                    round(lower_bound_irr, 5), ", ", round(upper_bound_irr, 5), ")\n")
  if(p_val_hom_irr < 0.0001) {
    output2 <- paste0("Test for IRR homogeneity across strata: X^2 = ",
                      round(test_stat_hom_irr, 5), " (p < 0.0001 with ", dfs,
                      " dof)\n")
  } else {
    output2 <- paste0("Test for IRR homogeneity across strata: X^2 = ",
                      round(test_stat_hom_irr, 5), " (p = ", round(p_val_hom_irr, 5),
                      " with ", dfs, " dof)\n")
  }

  # Summary IRD, CI, & homogeneity p-value
  test_stat_hom_ird <- sum((ird - ird_mh)^2 / var_ird)
  p_val_hom_ird <- stats::pchisq(test_stat_hom_ird, df = dfs, lower.tail = FALSE)
  output3 <- paste0("Mantel-Haenszel summary IRD (", (conf.level*100),
                    "% confidence interval): ", round(ird_mh, 5), " (",
                    round(lower_bound_ird, 5), ", ", round(upper_bound_ird, 5), ")\n")

  if(p_val_hom_ird < 0.0001) {
    output4 <- paste0("Test for IRD homogeneity across strata: X^2 = ",
                      round(test_stat_hom_ird, 5), " (p < 0.0001 with ", dfs,
                      " dof)\n")
  } else {
    output4 <- paste0("Test for IRD homogeneity across strata: X^2 = ",
                      round(test_stat_hom_ird, 5), " (p = ", round(p_val_hom_ird, 5),
                      " with ", dfs, " dof)\n")
  }

  # Test of association
  test_stat_assoc <- (x_sum - ev_x0_sum)^2 / var_x0_sum
  p_val_assoc <- stats::pchisq(test_stat_assoc, df = 1, lower.tail = FALSE)
  if(p_val_assoc < 0.0001) {
    output5 <- paste0("Test for summary exposure-outcome association: X^2 = ",
                      round(test_stat_assoc, 5), " (p < 0.0001 with 1 dof)\n")
  } else {
    output5 <- paste0("Test for summary exposure-outcome association: X^2 = ",
                      round(test_stat_assoc, 5), " (p = ", round(p_val_assoc, 5),
                      " with 1 dof)\n")
  }
  return(c(output1, output2, "\n", output3, output4, "\n", output5))
}
