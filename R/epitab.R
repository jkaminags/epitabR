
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
#' @param by An optional numeric/character vector (alternatively, a factor)
#'    indicating the levels to stratify data on for summary estimates.
#' @param type Indicates type of contingency table to be made. Use CI
#'    for cumulative incidence, case-noncase data. Use CC for case-control data.
#'    Use IR for incidence rate, case + person-time data. If no type is provided,
#'    the function defaults to CI.
#' @param conf.level An optional number between 0 and 1 indicating the
#'    desired confidence level for calculating confidence intervals.
#'    If not provided, defaults to 0.95 (95% confidence).
#'
#' @returns Dude who knows
#' @export
#'
#' @examples
#' print("Hello world!")
epitab <- function(cases, exposed, time=NULL, by=NULL,
                   type = c("CI", "CC", "IR"), conf.level = 0.95) {
  type <- match.arg(type)

  # THROW ERRORS IF CASES, EXPOSED, OR TIME ARE NON-NUMERIC VARIABLES
  if(!is.numeric(cases)) cli::cli_abort(c("Case status must be a numeric 0/1 variable."))

  if(!is.numeric(exposed)) cli::cli_abort(c("Exposure status must be a numeric 0/1 variable."))
  if(!is.null(time) & !is.numeric(time)) cli::cli_abort(c("Person-time must be a numeric variable."))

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
  # CODE HERE


  # THROW ERROR IF STRATA ARE NOT NUMERIC, CHARACTERS, OR FACTORS
  if(
    !is.null(by) & !is.numeric(by) & !is.character(by) & !is.factor(by)
  ) cli::cli_abort(c("Strata must be a vector or factor of integers or characters."))

  # THROW ERROR IF CONFIDENCE LEVEL IS NOT NUMERIC
  if(!is.numeric(conf.level)) cli::cli_abort(c("Confidence level must be a number between 0 and 1."))

  # THROW ERRORS IF MISSING DATA IN CASES, EXPOSED, TIME, OR STRATA
  # CODE HERE

  # Manipulate time variable for easier code
  if(is.null(time)) time <- rep(NA, times = length(cases))

  # Make dataframe to apply make_epi_table function to
  if(is.null(by)) {
    df_tab <- data.frame(cases=cases, exposed=exposed,
                         time=time)
  } else {
    df_tab <- data.frame(cases=cases, exposed=exposed,
                              time=time, strata=by)
  }

  # Get 2x2 tables if strata are not given
  if(is.null(by)) {
    epi_table <- make_epi_table(cases, exposed, time, type)
  }

  # Get 2x2 tables if strata are given
  else {
    epi_table <- by(df_tab, df_tab$strata,
                    function(df_tab) make_epi_table(df_tab$cases,
                                                    df_tab$exposed,
                                                    df_tab$time,
                                                    type = type))
  }

  # Get crude estimates
  if(is.null(by)) {
    get_crude_ests(epi_table, type = type, conf.level = conf.level)
  } else {
  # If strata provided, epi_table is a list of 2x2 tables for each strata.
  # Make full epi_table without stratification for cude analysis
    epi_table_crude <- make_epi_table(df_tab$cases,
                                      df_tab$exposed,
                                      df_tab$time,
                                      type = type)
    get_crude_ests(epi_table_crude, type = type, conf.level = conf.level)
  }


  # calculate stratified estimate (this is another function)
  if(!is.null(by)) get_summary_ests(epi_table, type = type, conf.level = conf.level)


  # return all summary stats (mimic epi calc in excel)
}


epitabi <- function() {

}
