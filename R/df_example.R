#' Example dataset
#'
#' A dataframe with `cases`, `exposure`, `strata`, and `person_time` columns
#' for usage as an example for `epitab()`.
#'
#' @format ## `df_example`
#' A dataframe with 219 observations and 6 columns:
#' \describe{
#'  \item{CHD}{0/1 coded outcome}
#'  \item{exposure}{0/1 coded exposure status}
#'  \item{strata}{0/1 coded stratum assignment}
#'  \item{person_time}{Each individual's person-time at risk}
#'  \item{caco}{Character vector of case/control status}
#'  \item{cases}{0/1 coded vector, 0 for controls and 1 for cases}
#'}
#'@source Evans County dataset from EPI202 at Harvard T.H. Chan School of
#' Public Health
"df_example"
