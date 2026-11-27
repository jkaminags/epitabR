
#' Make a 2x2 Contingency Table
#'
#' This function takes vectors of case, exposure, and time data to
#' produce 2x2 contingency tables for case-control, case-noncase, and
#' case-person time data. Syntax and output matches the format of ir,
#' cc, and cs functions in Stata. It is generally intended to be used as a
#' helper function for the main `epitab` function.
#'
#' @param cases A binary (0/1) numeric vector of either
#'    case-noncase or case-control data, where 1 is always a case and 0 is
#'    either a noncase or a control.
#' @param exposed A binary (0/1) numeric vector of exposure status.
#'    1 is always exposed and 0 is always unexposed.
#' @param time An optional numeric vector of person-time to event.
#' @param type Indicates type of contingency table to be made. Use CI
#'    for cumulative incidence, case-noncase data. Use CC for case-control data.
#'    Use IR for incidence rate, case + person-time data. If no type is provided,
#'    the function defaults to CI.
#'
#' @returns A 2x2 contingency table of case and exposure margins.
#' @export
#'
make_epi_table <- function(cases, exposed, time=NULL,
                           type = c("CI", "CC", "IR")) {
  type <- match.arg(type)

  if(type == "IR") {
    # Define numbers for table
    a <- sum(cases[exposed==1])
    b <- sum(cases[exposed==0])
    n1 <- sum(time[exposed==1])
    n0 <- sum(time[exposed==0])

    mat <- matrix(c(a, b, n1, n0), nrow = 2, byrow = TRUE)
    colnames(mat) <- c("Exposed", "Unexposed")
    rownames(mat) <- c("Cases", "Person-time")
    tab <- stats::addmargins(as.table(mat), margin = 2, FUN = list(Total = sum),
                 quiet = TRUE)
  }

  # Factorize cases & exposed to customize output
  exposed_f <- factor(exposed, levels = c(1, 0),
                      labels = c("Exposed", "Unexposed"))

  if(type == "CI") {
    cases_f <- factor(cases, levels = c(1, 0),
                      labels = c("Cases", "Noncases"))
    tab <- stats::addmargins(table(cases_f, exposed_f, dnn = NULL),
                             FUN = list(Total = sum),
                             quiet = TRUE)
  }

  if(type == "CC") {
    cases_f <- factor(cases, levels = c(1, 0),
                      labels = c("Cases", "Controls"))
    tab <- stats::addmargins(table(cases_f, exposed_f, dnn = NULL),
                             FUN = list(Total = sum),
                             quiet = TRUE)
  }

  return(tab)
}


#' Make a 2x2 Contingency Table
#'
#' This function takes cells of a 2x2 table to produce calculation-ready
#' contingency tables for case-control, case-noncase, and case-person time
#' data. Syntax and output matches the format of iri, cci, and csi functions
#' in Stata. It is generally intended to be used as a helper function for the
#' main `epitabi` function.
#'
#' @param a Numeric, exposed cases.
#' @param b Numeric, unexposed case.
#' @param c Numeric, exposed controls/non-cases/person-time
#' @param d Numeric, unexposed controls/non-cases/person-time
#' @param type Indicates type of contingency table to be made. Use CI
#'    for cumulative incidence, case-noncase data. Use CC for case-control data.
#'    Use IR for incidence rate, case + person-time data. If no type is provided,
#'    the function defaults to CI.
#'
#' @returns A 2x2 contingency table of case and exposure margins.
#' @export
#'
make_epi_tablei <- function(a, b, c, d, type = c("CI", "CC", "IR")) {
  type <- match.arg(type)
  mat <- matrix(c(a, b, c, d), nrow = 2, byrow = TRUE)
  colnames(mat) <- c("Exposed", "Unexposed")

  if(type == "IR") {
    rownames(mat) <- c("Cases", "Person-time")
    tab <- stats::addmargins(as.table(mat), margin = 2, FUN = list(Total = sum),
                             quiet = TRUE)
    return(tab)
  }

  if(type == "CI") rownames(mat) <- c("Cases", "Noncases")

  if(type == "CC") rownames(mat) <- c("Cases", "Controls")

  tab <- stats::addmargins(as.table(mat),
                           FUN = list(Total = sum),
                           quiet = TRUE)
  tab
}


