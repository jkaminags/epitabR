# Tests for make_epi_table
test_that("has correct dimensions when time is null", {
  df_test <- data.frame(cases = rep(c(0, 1), times = 10),
                        exposed = rep(c(1, 0, 0, 1), times = 5))
  tab <- make_epi_table(df_test$cases, df_test$exposed, type = "CI")
  expect_shape(tab, dim = c(3,3))
})

test_that("has correct dimensions when time is given", {
  df_test <- data.frame(cases = rep(c(0, 1), times = 10),
                        exposed = rep(c(1, 0, 0, 1), times = 5),
                        time = rep(5, times = 20))
  tab <- make_epi_table(df_test$cases, df_test$exposed, df_test$time,
                        type = "IR")
  expect_shape(tab, dim = c(2, 3))
})

test_that("has correct values when time is null", {
  df_test <- data.frame(cases = rep(c(0, 1), times = 10),
                        exposed = rep(c(1, 0, 0, 1), times = 5))
  tab <- make_epi_table(df_test$cases, df_test$exposed, type = "CI")
  expect_equal(tab[1,1], 5)
})

test_that("has correct values when time is given", {
  df_test <- data.frame(cases = rep(c(0, 1), times = 10),
                        exposed = rep(c(1, 0, 0, 1), times = 5),
                        time = rep(5, times = 20))
  tab <- make_epi_table(df_test$cases, df_test$exposed,
                        df_test$time, type = "IR")
  expect_equal(tab[2,3], 100)
})


# Tests for make_epi_tablei
test_that("has correct dimensions when type is CI/CC", {
  tab <- make_epi_tablei(93, 98, 289, 498, type = "CI")
  expect_shape(tab, dim = c(3,3))
})

test_that("has correct dimensions when type is IR", {
  tab <- make_epi_tablei(93, 98, 289, 498, type = "IR")
  expect_shape(tab, dim = c(2,3))
})

test_that("has correct values when type is CI/CC", {
  tab <- make_epi_tablei(93, 98, 289, 498, type = "CI")
  expect_equal(tab[3,3], 978)
})

test_that("has correct values when type is IR", {
  tab <- make_epi_tablei(93, 98, 289, 498, type = "IR")
  expect_equal(tab[2,3], 787)
})
