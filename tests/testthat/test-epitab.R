# Tests for epitab

# Giving non-numeric case, exposure, time data
test_that("Errors when given non-numeric cases", {
  expect_error(epitab(c("case", "control"), c(1, 1)), "numeric")
})

test_that("Errors when given non-numeric exposures", {
  expect_error(epitab(c(0, 1), c("exp", "unexp")), "numeric")
})

test_that("Errors when given non-numeric time", {
  expect_error(epitab(c(0, 1), c(1, 1), time = c("1 year", "2 years"),
                      type = "IR"), "numeric")
})

test_that("Doesn't error when time is non-numeric but type is NOT IR", {
  expect_no_error(
    epitab(cases = rep(c(0, 1, 1, 0), times = 5),
           exposed = rep(c(1, 0, 1, 0), times = 5),
           time = rep("5 years", times = 20), type = "CI")
    )
})

test_that("Errors when given non-numeric confidence level", {
  expect_error(epitab(c(0, 1), c(1, 1), conf.level = "0.95"))
})

# Giving non numeric non char non factor strata data
test_that("Errors if strata is not a character/numeric vector or factor", {
  expect_error(epitab(c(0, 1), c(1, 1), strata = c(TRUE, FALSE)))
})

test_that("Doesn't error if strata are compatible types", {
  expect_no_error(
    epitab(cases = rep(c(0, 1, 1, 0), times = 5),
           exposed = rep(c(1, 0, 1, 0), times = 5),
           strata = rep(c("a"), times = 20))
  )
  expect_no_error(
    epitab(cases = rep(c(0, 1, 1, 0), times = 5),
           exposed = rep(c(1, 0, 1, 0), times = 5),
           strata = factor(rep(c("a"), times = 20)))
  )
  expect_no_error(
    epitab(cases = rep(c(0, 1, 1, 0), times = 5),
           exposed = rep(c(1, 0, 1, 0), times = 5),
           strata = rep(c(1), times = 20))
  )}
)

# giving non-numeric conf.level
test_that("Errors when given non-numeric confidence level", {
  expect_error(epitab(cases = c(1, 0), exposed = c(0, 1), conf.level = "0.95"))
})

# Giving IR but no time
test_that("Errors when IR wanted but no time variable given", {
  expect_error(
    epitab(cases = c(1, 0), exposed = c(0, 1), type = "IR")
  )
})

# Giving case/exposure of different lengths
test_that("errors when length of case != length of exposure", {
  expect_error(
    epitab(cases = c(1, 0, 1), exposed = c(0, 1))
  )
})

# giving case/exposure/time of different lengths
test_that("errors when case, exposure, and time are different lengths", {
  expect_error(
    epitab(cases = c(1, 0, 1), exposed = c(0, 1, 0), time = c(5, 5))
  )
  expect_error(
    epitab(cases = c(1, 0), exposed = c(1, 1, 1), time = c(5, 5, 5))
  )
})
# giving case/exposure/time/strata of different lengths
test_that("errors when case, exposure, time, strata are different lengths", {
  expect_error(
    epitab(cases = c(1, 0, 1), exposed = c(0, 1, 0), time = c(5, 5, 5),
           strata = c("a", "a", "b", "b"))
  )
  expect_error(
    epitab(cases = c(1, 1, 0), exposed = c(0, 1, 0), strata = c("a", "b"))
  )
})

# giving missing data
test_that("errors when given missing data", {
  expect_error(
    epitab(cases = c(1, 0, NA), exposed = c(0, 1, 0))
  )
  expect_error(
    epitab(cases = c(1, 0, 1), exposed = c(1, NA, 0))
  )
  expect_error(
    epitab(cases = c(1, 0, 1), exposed = c(0, 1, 0), time = c(5, NA, 5),
           type = "IR")
  )
  expect_error(
    epitab(cases = c(1, 0, 1), exposed = c(0, 1, 0), strata = c(1, NA, 1))
  )
})



# Test for epitabi
# Giving non-numeric a, b, c, d, confidence level
test_that("Errors when a, b, c, or d are non-numeric", {
  expect_error(epitabi(30, 50, "20", 80))
  expect_error(epitabi("30", 50, 20, 80))
  expect_error(epitabi(30, TRUE, 20, 80))
  expect_error(epitabi(30, 50, "20", 80))
})

test_that("Errors when confidence level is non-numeric", {
  expect_error(epitabi(30, 50, 20, 80, conf.level = "0.50"))
})

# Giving a, b, c, d of different lengths
test_that("Errors when a, b, c, d are different lengths", {
  expect_error(epitabi(30, 50, c(20, 30), 80))
})

# Giving a, b, c, d, and strata of different lengths
test_that("Errors when a, b, c, d and strata are different lengths", {
  expect_error(epitabi(30, 50, 20, 80, strata = c("a", "b")))
  expect_error(epitabi(30, c(50, 30), 20, 80, strata = c("a")))
})

# Giving a, b, c, d as vectors but no strata
test_that("Errors when a, b, c, d are vectors and no strata given", {
  expect_error(epitabi(c(30, 40), c(50, 40), c(20, 30), c(80, 90)))
})

# Giving strata of incompatible types
test_that("Errors when strata are wrong type", {
  expect_error(epitabi(30, 50, 20, 80, strata = TRUE))
})

# Giving missing data
test_that("Errors when given missing data", {
  expect_error(epitabi(30, NA, 20, 80))
  expect_error(epitabi(c(30, NA), c(50, 40), c(20, 30), c(80, 90)))
  expect_error(epitabi(c(30, 40), c(50, 40), c(20, 30), c(80, 90),
                       strata = c("a", NA)))
})
