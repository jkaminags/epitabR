
<!-- README.md is generated from README.Rmd. Please edit that file -->

# epitabR: A Package for Epidemiology Calculations in R

<!-- badges: start -->

<!-- badges: end -->

## Overview

epitabR emulates the behavior of the Stata epitab package. It produces
2x2 contingency tables and calculations for common epidemiological
quantities. Currently supports usage with dataframes and with direct
input of cell values from 2x2 contingency tables for calculation of odds
ratios, cumulative incidence ratio/differences, and incidence rate
ratio/differences. This package arose from the internal `epicalc`
package used for similar calculations in the EPI202 - Epidemiology
Methods course at Harvard T.H. Chan School of Public Health.

## Installation

To install the latest version from Github, run this code:

``` r
# Run this if you don't have the devtools package installed
# if(!require(devtools)) {
#   install.packages("devtools")
# }
library(devtools)
devtools::install_github("jkaminags/epitabR")
```

## Usage

Use the `epitab` function if your data is in a dataframe, and the
`epitabi` function if you already have cell values from 2x2 tables.
`epitab` assumes there is 1 row per individual, while `epitabi` assumes
individuals have been summarised into a table.

### With a dataframe

`epitab` must be given case and exposure data. Optionally, you can
include person-time and strata data. Specify the type of data with the
`type` argument. This package supports case-control (`type = "CC"`),
case-noncase (`type = "CI"`), and case-person-time (`type = "IR"`) data.
The confidence level for calculating confidence intervals around
ratio/difference parameters defaults to 0.95, but can be changed with
the `conf.level` argument.

``` r
library(epitabR)

## Use example dataset
# Without stratification - use type = "IR" because we have person-time data
epitab(cases = df_example$cases,
       exposed = df_example$exposure,
       time = df_example$person_time,
       type = "IR")

# This dataset can be stratified
epitab(cases = df_example$cases,
       exposed = df_example$exposure,
       time = df_example$person_time,
       strata = df_example$strata,
       type = "IR")

# Ignore person-time and change confidence level for different results
epitab(cases = df_example$cases,
       exposed = df_example$exposure,
       strata = df_example$strata,
       type = "CI", conf.level = 0.99)
```

### With 2x2 table values

`epitabi` takes four values representing the four cells in a 2x2 table.
These values are either single numbers for unstratified analysis or
vectors of numbers for stratified analysis. `type` and `conf.level`
function the same as `epitab`. The order of the values is as such:
exposed cases, unexposed cases, exposed controls/non-cases, and
unexposed controls/non-cases. If person-time data is given, the last two
arguments are exposed person-time and unexposed person-time
respectively.

``` r
# Unstratified analysis
# There are 85 unexposed controls, 63 exposed controls,
# 28 unexposed cases, and 43 exposed cases
table(df_example$caco, df_example$exposure)

epitabi(43, 28, 63, 85, type = "CC")

# Stratified analysis
df_example_strat0 <- df_example[df_example$strata==0,]
df_example_strat1 <- df_example[df_example$strata==1,]

# In stratum 0, there are 6 unexposed cases, 11 exposed cases,
# 35 unexposed controls, and 23 exposed controls
table(df_example_strat0$caco, df_example_strat0$exposure)
# In stratum 1, there are 22 unexposed cases, 32 exposed cases,
# 50 unexposed controls, and 40 exposed controls
table(df_example_strat1$caco, df_example_strat1$exposure)

epitabi(a = c(11, 32), b = c(6, 22), 
        c = c(23, 40), d = c(35, 50),
        strata = c(0, 1), type = "CC")

# Stratified person-time analysis
# How much person-time in stratum 0?
exp_pt_0 <- sum(df_example_strat0[df_example_strat0$exposure==1,4])
unexp_pt_0 <- sum(df_example_strat0[df_example_strat0$exposure==0,4])

# How much exposed person-time in stratum 1?
exp_pt_1 <- sum(df_example_strat1[df_example_strat1$exposure==1,4])
unexp_pt_1 <- sum(df_example_strat1[df_example_strat1$exposure==0,4])

epitabi(a = c(11, 32), b = c(6, 22),
        # c = exposed person-time in each strata
        # d = unexposed person-time in each strata
        c = c(exp_pt_0, exp_pt_1), d = c(unexp_pt_0, unexp_pt_1),
        strata = c(0, 1), type = "IR")
```

## Questions?

If you encounter any questions or errors while using this package,
please email any concerns to <jkaminaga@g.harvard.edu>.
