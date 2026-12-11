test_that("moles: n = m / M, with M as a number or a formula", {
  expect_equal(moles(36.03, 18.015), 2)
  expect_equal(moles(18.015, "H2O"), 1)
  expect_equal(moles(c(18.015, 36.03), "H2O"), c(1, 2))
  expect_equal(moles(0, "H2O"), 0)
})

test_that("mass_from_moles: m = n * M", {
  expect_equal(mass_from_moles(2, "H2O"), 36.03)
  expect_equal(mass_from_moles(0.5, 58.44), 29.22)
})

test_that("molarity: c = n / V", {
  expect_equal(molarity(0.5, 0.25), 2)
})

test_that("mass_for_solution: m = c * V * M", {
  expect_equal(mass_for_solution(c = 0.1, V = 0.25, M = "NaCl"), 1.461)
})

test_that("dilution calculates whichever value is missing", {
  expect_equal(dilution(c1 = 2, V1 = 10, c2 = 0.5), c(V2 = 40))
  expect_equal(dilution(c1 = 1, c2 = 0.1, V2 = 100), c(V1 = 10))
  expect_equal(dilution(c1 = 2, V1 = 10, V2 = 40), c(c2 = 0.5))
  expect_equal(dilution(V1 = 10, c2 = 0.5, V2 = 40), c(c1 = 2))
})

test_that("dilution needs exactly three values", {
  expect_error(dilution(c1 = 2, V1 = 10), "exactly three")
  expect_error(dilution(c1 = 2, V1 = 10, c2 = 1, V2 = 20), "exactly three")
})

test_that("dilution warns when it is actually concentrating", {
  expect_warning(dilution(c1 = 1, V1 = 10, c2 = 2), "concentrating")
})

test_that("invalid numbers give a clear error", {
  expect_error(moles(-1, "H2O"), "must not be negative")
  expect_error(moles("ten", 18), "must be a number")
  expect_error(moles(10, 0), "greater than zero")
  expect_error(molarity(1, 0), "greater than zero")
  expect_error(dilution(c1 = -2, V1 = 10, c2 = 1), "greater than zero")
  expect_error(moles(10, "Xy2"), "Unknown element")
})
