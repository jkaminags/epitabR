#' Calculate Crude Epidemiological Estimates
#'
#' @description
#' Takes a 2x2 table with margins generated from `make_epi_table` and
#' prints calculated crude estimates depending on data type
#' (odds ratio for case-control, cumulative incidence difference/ratios for
#' case-noncase, incidence rate difference/ratios for case-person-time). Meant
#' for internal use within `epitab` and `epitabi` function.
#'
#' @param epi_table A 2x2 table with margins made from `make_epi_table`
#' @param type Type of data. CI for case-noncase, CC for case-control,
#'  IR for case-person-time
#' @param conf.level Confidence level for construction of confidence intervals.
#'  Defaults to 0.95 (95% confidence).
#'
#' @export
#'
get_crude_ests <- function(epi_table, type=c("CC", "CI", "IR"),
                           conf.level=0.95) {
  type <- match.arg(type)
  if(type == "CC") res <- get_crude_ests_cc(epi_table, conf.level)
  if(type == "CI") res <- get_crude_ests_ci(epi_table, conf.level)
  if(type == "IR") res <- get_crude_ests_ir(epi_table, conf.level)
  res
}


# Internal, does math for case-control data
get_crude_ests_cc <- function(epi_table, conf.level) {
  # Calculate crude odds ratio and confidence interval
  oddsr <- (epi_table[1,1] * epi_table[2,2]) / (epi_table[1,2] * epi_table[2,1])
  z_val <- stats::qnorm((1-conf.level)/2, lower.tail = FALSE)
  var_cc <- (1/epi_table[1,1]) + (1/epi_table[1,2]) + (1/epi_table[2,1]) + (1/epi_table[2,2])
  sd_cc <- sqrt(var_cc)
  lower_bound <- exp(log(oddsr) - (z_val * sd_cc))
  upper_bound <- exp(log(oddsr) + (z_val * sd_cc))
  output1 <- paste0("Crude odds ratio (", (conf.level*100),
                    "% confidence interval): ", round(oddsr, 5),
                    " (", round(lower_bound, 5), ", ", round(upper_bound, 5),
                    ")\n")

  # Perform test for significance
  x <- epi_table[1,1]
  ev_x0 <- (epi_table[3,1] * epi_table[1,3]) / epi_table[3,3]
  var_x0 <- (epi_table[1,3] * epi_table[2,3] * epi_table[3,1] * epi_table[3,2]) / (epi_table[3,3]^2 * (epi_table[3,3] - 1))
  test_stat <- (x - ev_x0)^2 / var_x0
  p_val <- stats::pchisq(test_stat, df = 1, lower.tail = FALSE)
  if(p_val < 0.0001) {
    output2 <- paste0("Test for exposure-outcome association: X^2 = ",
                      round(test_stat, 5), " (p < 0.0001)\n")
  } else {
    output2 <- paste0("Test for exposure-outcome association: X^2 = ",
                      round(test_stat, 5), " (p = ", round(p_val, 4), ")\n")
  }

  return(c(output1, output2))
}

# Helper function for calculating cumulative incidence numbers
get_crude_ests_ci <- function(epi_table, conf.level) {
  # Calculate crude CID & confidence interval
  cid <- (epi_table[1,1] / epi_table[3,1]) - (epi_table[1,2] / epi_table[3,2])
  var_cid <- ((epi_table[1,1] * epi_table[2,1])/epi_table[3,1]^3) + ((epi_table[1,2] * epi_table[2,2])/epi_table[3,2]^3)
  z_val <- stats::qnorm((1-conf.level)/2, lower.tail = FALSE)
  lower_bound_cid <- cid - (z_val * sqrt(var_cid))
  upper_bound_cid <- cid + (z_val * sqrt(var_cid))
  output1 <- paste0("Crude CID (", (conf.level*100), "% confidence interval): ",
                    round(cid, 5), " (", round(lower_bound_cid, 5), ", ",
                    round(upper_bound_cid, 5), ")\n")

  # Calculate crude CIR & confidence interval
  cir <- (epi_table[1,1] / epi_table[3,1]) / (epi_table[1,2] / epi_table[3,2])
  var_cir <- (epi_table[2,1] / (epi_table[1,1] * epi_table[3,1])) +
    (epi_table[2,2] / (epi_table[1,2] * epi_table[3,2]))
  lower_bound_cir <- exp(log(cir) - (z_val * sqrt(var_cir)))
  upper_bound_cir <- exp(log(cir) + (z_val * sqrt(var_cir)))
  output2 <- paste0("Crude CIR (", (conf.level*100), "% confidence interval): ",
                    round(cir, 5), " (", round(lower_bound_cir, 5), ", ",
                    round(upper_bound_cir, 5), ")\n")

  # Perform test for significance
  x <- epi_table[1,1]
  ev_x0 <- (epi_table[3,1] * epi_table[1,3]) / epi_table[3,3]
  var_x0 <- (epi_table[3,1] * epi_table[3,2] * epi_table[1,3] * epi_table[2,3]) / epi_table[3,3]^3
  test_stat <- (x - ev_x0)^2 / var_x0
  p_val <- stats::pchisq(test_stat, df = 1, lower.tail = FALSE)
  if(p_val < 0.0001) {
    output3 <- paste0("Test for exposure-outcome association: X^2 = ",
                      round(test_stat, 5), " (p < 0.0001)\n")
  } else {
    output3 <- paste0("Test for exposure-outcome association: X^2 = ",
                      round(test_stat, 5), " (p = ", round(p_val, 4), ")\n")
  }
  return(c(output1, output2, output3))
}

# Helper function for calculating incidence rate numbers
get_crude_ests_ir <- function(epi_table, conf.level) {
  # Calculate crude IRD & confidence interval
  ird <- (epi_table[1,1] / epi_table[2,1]) - (epi_table[1,2] / epi_table[2,2])
  var_ird <- (epi_table[1,1]/epi_table[2,1]^2) + (epi_table[1,2]/epi_table[2,2]^2)
  z_val <- stats::qnorm((1-conf.level)/2, lower.tail = FALSE)
  lower_bound_ird <- ird - (z_val * sqrt(var_ird))
  upper_bound_ird <- ird + (z_val * sqrt(var_ird))
  output1 <- paste0("Crude IRD (", (conf.level*100), "% confidence interval): ",
                    round(ird, 5), " (", round(lower_bound_ird, 5), ", ",
                    round(upper_bound_ird, 5), ")\n")

  # Calculate crude IRR & confidence interval
  irr <- (epi_table[1,1] / epi_table[2,1]) / (epi_table[1,2] / epi_table[2,2])
  var_irr <- (1/epi_table[1,1]) + (1/epi_table[1,2])
  lower_bound_irr <- exp(log(irr) - (z_val * sqrt(var_irr)))
  upper_bound_irr <- exp(log(irr) + (z_val * sqrt(var_irr)))
  output2 <- paste0("Crude IRR (", (conf.level*100), "% confidence interval): ",
                    round(irr, 5), " (", round(lower_bound_irr, 5), ", ",
                    round(upper_bound_irr, 5), ")\n")

  # Perform test for significance
  x <- epi_table[1,1]
  ev_x0 <- (epi_table[2,1] * epi_table[1,3]) / epi_table[2,3]
  var_x0 <- (epi_table[2,1] * epi_table[2,2] * epi_table[1,3]) / epi_table[2,3]^2
  test_stat <- (x - ev_x0)^2 / var_x0
  p_val <- stats::pchisq(test_stat, df = 1, lower.tail = FALSE)
  if(p_val < 0.0001) {
    output3 <- paste0("Test for exposure-outcome association: X^2 = ",
                      round(test_stat, 5), " (p < 0.0001)\n")
  } else {
    output3 <- paste0("Test for exposure-outcome association: X^2 = ",
                      round(test_stat, 5), " (p = ", round(p_val, 4), ")\n")
  }
  return(c(output1, output2, output3))
}
