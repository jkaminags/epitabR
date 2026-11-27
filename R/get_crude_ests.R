#' Calculate Crude Epidemiological Estimates
#'
#' @description
#' Takes a 2x2 table with margins generated from `make_epi_table` and
#' prints calculated crude estimates depending on data type
#' (odds ratio for case-control, cumulative incidence difference/ratios for
#' case-noncase, incidence rate difference/ratios for case-person-time)
#'
#' @param epi_table A 2x2 table with margins made from `make_epi_table`
#' @param type Type of data. CI for case-noncase, CC for case-control,
#'  IR for case-person-time
#' @param conf.level Confidence level for construction of confidence intervals.
#'  Defaults to 0.95 (95% confidence).
#'
#' @export
#'
#' @examples
#' print("hello world!")
get_crude_ests <- function(epi_table, type=c("CC", "CI", "IR"),
                           conf.level=0.95) {
  if(type == "CC") get_crude_ests_cc(epi_table, conf.level)
  if(type == "CI") get_crude_ests_ci(epi_table, conf.level)
  if(type == "IR") get_crude_ests_ir(epi_table, conf.level)
}


# Helper function for calculating odds ratio
get_crude_ests_cc <- function(epi_table, conf.level) {
  # Calculate crude odds ratio and confidence interval
  oddsr <- (epi_table[1,1] * epi_table[2,2]) / (epi_table[1,2] * epi_table[2,1])
  z_val <- qnorm((1-conf.level)/2, lower.tail = FALSE)
  var_cc <- (1/epi_table[1,1]) + (1/epi_table[1,2]) + (1/epi_table[2,1]) + (1/epi_table[2,2])
  sd_cc <- sqrt(var_cc)
  lower_bound <- exp(log(oddsr) - (z_val * sd_cc))
  upper_bound <- exp(log(oddsr) + (z_val * sd_cc))
  output1 <- sprintf("Crude odds ratio (%.0f%% confidence interval): %.4f (%.4f, %.4f)\n",
                     (conf.level*100), oddsr, lower_bound, upper_bound)
  cat(output1)

  # Perform test for significance
  x <- epi_table[1,1]
  ev_x0 <- (epi_table[3,1] * epi_table[1,3]) / epi_table[3,3]
  var_x0 <- (epi_table[1,3] * epi_table[2,3] * epi_table[3,1] * epi_table[3,2]) / (epi_table[3,3]^2 * (epi_table[3,3] - 1))
  test_stat <- (x - ev_x0)^2 / var_x0
  p_val <- pchisq(test_stat, df = 1, lower.tail = FALSE)
  if(p_val < 0.0001) {
    output2 <- sprintf("Test for exposure-outcome association: X^2 = %.4f (p %s)\n",
                       test_stat, "< 0.0001")
  } else {
    output2 <- sprintf("Test for exposure-outcome association: X^2 = %.4f (p = %.4f)\n",
                       test_stat, p_val)
  }
  cat(output2)
}

# Helper function for calculating cumulative incidence numbers
get_crude_ests_ci <- function(epi_table, conf.level) {
  # Calculate crude CID & confidence interval
  cid <- (epi_table[1,1] / epi_table[3,1]) - (epi_table[1,2] / epi_table[3,2])
  var_cid <- ((epi_table[1,1] * epi_table[2,1])/epi_table[3,1]^3) + ((epi_table[1,2] * epi_table[2,2])/epi_table[3,2]^3)
  z_val <- qnorm((1-conf.level)/2, lower.tail = FALSE)
  lower_bound_cid <- cid - (z_val * sqrt(var_cid))
  upper_bound_cid <- cid + (z_val * sqrt(var_cid))
  output1 <- sprintf("Crude CID (%.0f%% confidence interval): %.4f (%.4f, %.4f)\n",
                     (conf.level*100), cid, lower_bound_cid, upper_bound_cid)
  cat(output1)

  # Calculate crude CIR & confidence interval
  cir <- (epi_table[1,1] / epi_table[3,1]) / (epi_table[1,2] / epi_table[3,2])
  var_cir <- (epi_table[2,1] / (epi_table[1,1] * epi_table[3,1])) +
    (epi_table[2,2] / (epi_table[1,2] * epi_table[3,2]))
  lower_bound_cir <- exp(log(cir) - (z_val * sqrt(var_cir)))
  upper_bound_cir <- exp(log(cir) + (z_val * sqrt(var_cir)))
  output2 <- sprintf("Crude CIR (%.0f%% confidence interval): %.4f (%.4f, %.4f)\n",
                     (conf.level*100), cir, lower_bound_cir, upper_bound_cir)
  cat(output2)

  # Perform test for significance
  x <- epi_table[1,1]
  ev_x0 <- (epi_table[3,1] * epi_table[1,3]) / epi_table[3,3]
  var_x0 <- (epi_table[3,1] * epi_table[3,2] * epi_table[1,3] * epi_table[2,3]) / epi_table[3,3]^3
  test_stat <- (x - ev_x0)^2 / var_x0
  p_val <- pchisq(test_stat, df = 1, lower.tail = FALSE)
  if(p_val < 0.0001) {
    output3 <- sprintf("Test for exposure-outcome association: X^2 = %.4f (p %s)\n",
                       test_stat, "< 0.0001")
  } else {
    output3 <- sprintf("Test for exposure-outcome association: X^2 = %.4f (p = %.4f)\n",
                       test_stat, p_val)
  }
  cat(output3)
}

# Helper function for calculating incidence rate numbers
get_crude_ests_ir <- function(epi_table, conf.level) {
  # Calculate crude IRD & confidence interval
  ird <- (epi_table[1,1] / epi_table[2,1]) - (epi_table[1,2] / epi_table[2,2])
  var_ird <- (epi_table[1,1]/epi_table[2,1]^2) + (epi_table[1,2]/epi_table[2,2]^2)
  z_val <- qnorm((1-conf.level)/2, lower.tail = FALSE)
  lower_bound_ird <- ird - (z_val * sqrt(var_ird))
  upper_bound_ird <- ird + (z_val * sqrt(var_ird))
  output1 <- sprintf("Crude IRD (%.0f%% confidence interval): %.4f (%.4f, %.4f)\n",
                     (conf.level*100), ird, lower_bound_ird, upper_bound_ird)
  cat(output1)

  # Calculate crude IRR & confidence interval
  irr <- (epi_table[1,1] / epi_table[2,1]) / (epi_table[1,2] / epi_table[2,2])
  var_irr <- (1/epi_table[1,1]) + (1/epi_table[1,2])
  lower_bound_irr <- exp(log(irr) - (z_val * sqrt(var_irr)))
  upper_bound_irr <- exp(log(irr) + (z_val * sqrt(var_irr)))
  output2 <- sprintf("Crude IRR (%.0f%% confidence interval): %.4f (%.4f, %.4f)\n",
                     (conf.level*100), irr, lower_bound_irr, upper_bound_irr)
  cat(output2)

  # Perform test for significance
  x <- epi_table[1,1]
  ev_x0 <- (epi_table[2,1] * epi_table[1,3]) / epi_table[2,3]
  var_x0 <- (epi_table[2,1] * epi_table[2,2] * epi_table[1,3]) / epi_table[2,3]^2
  test_stat <- (x - ev_x0)^2 / var_x0
  p_val <- pchisq(test_stat, df = 1, lower.tail = FALSE)
  if(p_val < 0.0001) {
    output3 <- sprintf("Test for crude exposure-outcome association: X^2 = %.4f (p %s)\n",
                       test_stat, "< 0.0001")
  } else {
    output3 <- sprintf("Test for crude exposure-outcome association: X^2 = %.4f (p = %.4f)\n",
                       test_stat, p_val)
  }
  cat(output3)
}
