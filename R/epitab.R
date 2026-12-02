
#' Get crude and summary epidemiological estimates
#'
#' `epitab` constructs 2x2 tables and calculates crude and summarised
#' estimates of common epidemiological estimates. It handles case-control,
#' case-non-case, and case-person-time data, and respectively calculates
#' odds ratios, cumulative incidence differences/ratios, and incidence rate
#' differences/ratios.
#'
#' @param cases A binary (0/1) numeric vector of either
#'    case-noncase or case-control data, where 1 is always a case and 0 is
#'    either a noncase or a control.
#' @param exposed A binary (0/1) numeric vector of exposure status.
#'    1 is always exposed and 0 is always unexposed.
#' @param time An optional numeric vector of person-time to event.
#' @param strata An optional numeric/character vector (alternatively, a factor)
#'    indicating the levels to stratify data on for summary estimates.
#' @param type Indicates type of contingency table to be made. Use CI
#'    for cumulative incidence, case-noncase data. Use CC for case-control data.
#'    Use IR for incidence rate, case + person-time data. If no type is provided,
#'    the function defaults to CI.
#' @param conf.level An optional number between 0 and 1 indicating the
#'    desired confidence level for calculating confidence intervals.
#'    If not provided, defaults to 0.95 (95% confidence).
#'
#' @export
#'
#' @examples
#' # df_example is a toy dataset for examples only
#' epitab(df_example$cases, df_example$exposure,
#'       time = df_example$person_time, type = "IR")
#'
#' ## Stratified analysis
#' epitab(df_example$cases, df_example$exposure,
#'       time = df_example$person_time, strata = df_example$strata,
#'       type = "IR")
epitab <- function(cases, exposed, time=NULL, strata=NULL,
                   type = c("CI", "CC", "IR"), conf.level = 0.95) {
  type <- match.arg(type)

  # THROW ERRORS IF CASES, EXPOSED, OR TIME ARE NON-NUMERIC VARIABLES
  if(!is.numeric(cases)) cli::cli_abort(c("Case status must be a numeric 0/1 variable."))

  if(!is.numeric(exposed)) cli::cli_abort(c("Exposure status must be a numeric 0/1 variable."))
  if(!is.null(time) & type == "IR" & !is.numeric(time)) cli::cli_abort(c("Person-time must be a numeric variable."))

  # THROW ERROR IF USER SELECTS IR BUT DOESN'T PASS IN A TIME VARIABLE
  if(type=="IR" & is.null(time)) cli::cli_abort(c("A person-time variable must be included for incidence rate table calculations."))

  # THROW ERROR IF CASES/EXPOSED ARE NOT THE SAME LENGTH
  if(length(cases) != length(exposed)) cli::cli_abort(c("Cases and exposures must have the same number of observations.",
                                                        "i" = "There are {length(cases)} case observations.",
                                                        "i" = "There are {length(exposed)} exposure observations."))

  # THROW ERROR IF USER SELECTS IR & CASES/EXPOSED/TIME ARE NOT THE SAME LENGTH
  if(type == "IR" &
     (length(cases) + length(exposed) + length(time)) / 3 != length(cases)) cli::cli_abort(c("Cases, exposures, and person-time must have the same number of observations.",
                                                        "i" = "There are {length(cases)} case observations.",
                                                        "i" = "There are {length(exposed)} exposure observations.",
                                                        "i" = "There are {length(time)} person-time observations."))

  # THROW ERROR IF STRATA ARE NOT THE SAME LENGTH AS CASES/EXPOSED/TIME
  if(!is.null(strata) & !is.null(time) &
     (length(cases) + length(exposed) + length(time) +
      length(strata)) / 4 != length(cases)) cli::cli_abort(c("Cases, exposures, person-time, and strata must have the same number of observations.",
                                                             "i" = "There are {length(cases)} case observations.",
                                                             "i" = "There are {length(exposed)} exposure observations.",
                                                             "i" = "There are {length(time)} person-time observations.",
                                                             "i" = "There are {length(strata)} strata observations."))
  if(!is.null(strata) & is.null(time) &
     (length(cases) + length(exposed) +
      length(strata)) / 3 != length(cases)) cli::cli_abort(c("Cases, exposures, person-time, and strata must have the same number of observations.",
                                                             "i" = "There are {length(cases)} case observations.",
                                                             "i" = "There are {length(exposed)} exposure observations.",
                                                             "i" = "There are {length(time)} person-time observations.",
                                                             "i" = "There are {length(strata)} strata observations."))

  # THROW ERROR IF STRATA ARE NOT NUMERIC, CHARACTERS, OR FACTORS
  if(!is.null(strata) & !is.numeric(strata) &
     !is.character(strata) & !is.factor(strata)) cli::cli_abort(c("Strata must be a vector or factor of integers or characters."))

  # THROW ERROR IF CONFIDENCE LEVEL IS NOT NUMERIC
  if(!is.numeric(conf.level)) cli::cli_abort(c("Confidence level must be a number between 0 and 1."))

  if(anyNA(cases)) {
    nna_cases <- sum(is.na(cases))
    cli::cli_warn(c("There is at least 1 missing value in cases.",
                    "i" = "Removed {nna_cases} missing values from cases."))
  }
  if(anyNA(exposed)) {
    nna_exposed <- sum(is.na(exposed))
    cli::cli_warn(c("There is at least 1 missing value in exposure.",
                    "i" = "Removed {nna_exposed} missing values from exposures."))
  }
  if(!is.null(time) & anyNA(time)) {
    nna_time <- sum(is.na(time))
    cli::cli_warn(c("There is at least 1 missing value in person-time.",
                    "i" = "Removed {nna_time} missing values from person-time."))
  }
  if(!is.null(strata) & anyNA(strata)) {
    nna_strata <- sum(is.na(strata))
    cli::cli_warn(c("There is at least 1 missing value in strata.",
                    "i" = "Removed {nna_strata} missing values from strata."))
  }

  na_idx <- (is.na(cases) | is.na(exposed))
  if(!is.null(time)) na_idx <- na_idx | is.na(time)
  if(!is.null(strata)) na_idx <- na_idx | is.na(strata)

  cases <- cases[!na_idx]
  exposed <- exposed[!na_idx]
  if(!is.null(time)) time <- time[!na_idx]
  if(!is.null(strata)) strata <- strata[!na_idx]

  # Manipulate time variable for easier code
  if(is.null(time)) time <- rep(NA, times = length(cases))

  # Make dataframe to apply make_epi_table function to
  if(is.null(strata)) {
    df_tab <- data.frame(cases=cases, exposed=exposed,
                         time=time)
  } else {
    df_tab <- data.frame(cases=cases, exposed=exposed,
                              time=time, strata=strata)
  }

  # Get 2x2 tables if strata are not given
  if(is.null(strata)) {
    epi_table <- make_epi_table(cases, exposed, time, type)
  } else {   # Get 2x2 tables if strata are given
    epi_table <- by(df_tab, df_tab$strata,
                    function(df_tab) make_epi_table(df_tab$cases,
                                                    df_tab$exposed,
                                                    df_tab$time,
                                                    type = type))
  }


  # Print 2x2 table(s)
  if(is.null(strata)) {
    print(epi_table)
    cat(rep("-", times = 79), sep = "")
  } else {
    for (i in 1:length(epi_table)) {
      cat("Stratum:", names(epi_table)[i], "\n")
      print(epi_table[[i]])
      cat(rep("-", times = 79), sep = "")
      cat("\n")
    }
  }

  cat("\n")

  # Get crude estimates
  if(is.null(strata)) {
    res_crude <- get_crude_ests(epi_table, type = type, conf.level = conf.level)
  } else {
  # If strata provided, epi_table is a list of 2x2 tables for each strata.
  # Make full epi_table without stratification for cude analysis
    epi_table_crude <- make_epi_table(df_tab$cases,
                                      df_tab$exposed,
                                      df_tab$time,
                                      type = type)
    res_crude <- get_crude_ests(epi_table_crude, type = type, conf.level = conf.level)
  }
  cat(res_crude, sep = "")

  # calculate stratified estimate
  if(!is.null(strata)) {
    res_summary <- get_summary_ests(epi_table, type = type, conf.level = conf.level)
    cat(res_summary, sep = "")
  }
}


#' Get crude and summary epidemiological estimates
#'
#' `epitabi` calculates summary estimates when given the four main cells of a
#' 2x2 summary table. Like `epitab`, it handles case-control, case-non-case,
#' and case-person-time data, and respectively calculates odds ratios,
#' cumulative incidence differences/ratios, and incidence rate differences/ratios.
#' Use this function instead of `epitab` when the 2x2 cell numbers are already
#' available and quick calculation of summary estimates is needed. When
#' stratified analysis is required, input cells as vectors. See examples for
#' more details.
#'
#' @param a The number of exposed cases, either a single number or a
#'    numeric vector
#' @param b The number of unexposed cases, either a single number or a
#'    numeric vector
#' @param c The number of exposed non-cases (for CI data),
#'    controls (for CC data), or person-time (for IR data). Either a single
#'    number or a numeric vector.
#' @param d The number of unexposed non-cases (for CI data),
#'    controls (for CC data), or person-time (for IR data). Either a single
#'    number or a numeric vector.
#' @param strata Optional numeric or character vector indicating strata.
#' @param type Indicates type of contingency table to be made. Use CI
#'    for cumulative incidence, case-noncase data. Use CC for case-control data.
#'    Use IR for incidence rate, case + person-time data. If no type is provided,
#'    the function defaults to CI.
#' @param conf.level An optional number between 0 and 1 indicating the
#'    desired confidence level for calculating confidence intervals.
#'    If not provided, defaults to 0.95 (95% confidence).
#' @export
#' @examples
#' # 30 exposed cases, 20 unexposed cases
#' # 50 exposed controls, 70 unexposed controls
#' epitabi(30, 20, 50, 70, type = "CC") # Crude analysis
#'
#' # Stratified analysis
#' a <- c(10, 20)
#' b <- c(13, 7)
#' c <- c(30, 20)
#' d <- c(45, 25)
#' epitabi(a, b, c, d, strata = c("A", B"), type = "CC")
epitabi <- function(a, b, c, d, strata=NULL,
                    type = c("CI", "CC", "IR"), conf.level = 0.95) {
  type <- match.arg(type)

  # THROW ERRORS IF A, B, C, D ARE NOT NUMERIC
  if(!is.numeric(a)) cli::cli_abort(c("`a` must be a numeric singular or vector."))
  if(!is.numeric(b)) cli::cli_abort(c("`b` must be a numeric singular or vector."))
  if(!is.numeric(c)) cli::cli_abort(c("`c` must be a numeric singular or vector."))
  if(!is.numeric(d)) cli::cli_abort(c("`d` must be a numeric singular or vector."))

  # THROW ERRORS IF A, B, C, D ARE NOT THE SAME LENGTH
  if((length(a) + length(b) + length(c) +
      length(d))/4 != length(a)) cli::cli_abort(c("`a`, `b`, `c`, and `d` must be the same length.",
                                                  "i" = "`a` is length {length(a)}",
                                                  "i" = "`b` is length {length(b)}",
                                                  "i" = "`c` is length {length(c)}",
                                                  "i" = "`d` is length {length(d)}"))

  # THROW ERROR IF A, B, C, D HAVE LENGTH >1 BUT NO STRATA GIVEN
  if(length(a) > 1 & is.null(strata)) cli::cli_abort(c("Strata must be provided when `a`, `b`, `c`, and `d` are vectors."))

  # THROW ERRORS IF STRATA GIVEN & NOT THE SAME LENGTH AS OTHER ARGUMENTS
  if(!is.null(strata) & (length(a) + length(b) + length(c) +
      length(d) + length(strata))/5 != length(a)) cli::cli_abort(c("`a`, `b`, `c`, `d`, and `strata` must be the same length.",
                                                  "i" = "`a` is length {length(a)}",
                                                  "i" = "`b` is length {length(b)}",
                                                  "i" = "`c` is length {length(c)}",
                                                  "i" = "`d` is length {length(d)}",
                                                  "i" = "`strata` is length {length(strata)}"))

  # THROW ERROR IF STRATA ARE NOT NUMERIC, CHARACTERS, OR FACTORS
  if(!is.null(strata) & !is.numeric(strata) &
     !is.character(strata) & !is.factor(strata)) cli::cli_abort(c("Strata must be a vector or factor of integers or characters."))
  # THROW ERROR IF CONFIDENCE LEVEL IS NOT NUMERIC
  if(!is.numeric(conf.level)) cli::cli_abort(c("Confidence level must be a number between 0 and 1."))

  # THROW ERROR IF MISSING DATA IN A, B, C, D, OR STRATA
  if(anyNA(c(a, b, c, d, strata))) cli::cli_abort(c("There is at least 1 missing value in a, b, c, d, or strata."))

  if(length(a) == 1) {
    epi_table <- make_epi_tablei(a, b, c, d, type)
  } else {
    df_tab <- data.frame(a=a, b=b, c=c, d=d, strata=strata)
    epi_table <- by(df_tab, df_tab$strata,
                    function(df_tab) make_epi_tablei(df_tab$a, df_tab$b,
                                                     df_tab$c, df_tab$d,
                                                     type = type))
  }

  # Print 2x2 table(s)
  if(is.null(strata) || length(strata) == 1) {
    print(epi_table)
    cat(rep("-", times = 79), sep = "")
  } else {
    for (i in 1:length(epi_table)) {
      cat("Stratum:", names(epi_table)[i], "\n")
      print(epi_table[[i]])
      cat(rep("-", times = 79), sep = "")
      cat("\n")
    }
  }
  cat(" \n")

  # Get crude estimates
  if(is.null(strata)) {
    res_crude <- get_crude_ests(epi_table, type = type, conf.level = conf.level)
  } else {
    # If strata provided, epi_table is a list of 2x2 tables for each strata.
    # Make full epi_table without stratification for cude analysis
    epi_table_crude <- make_epi_tablei(sum(a), sum(b), sum(c), sum(d), type = type)
    res_crude <- get_crude_ests(epi_table_crude, type = type, conf.level = conf.level)
  }
  cat(res_crude, sep = "")
  cat("\n")

  # calculate stratified estimate
  if(!is.null(strata)) {
    res_summary <- get_summary_ests(epi_table, type = type, conf.level = conf.level)
    cat(res_summary, sep = "")
  }
}
