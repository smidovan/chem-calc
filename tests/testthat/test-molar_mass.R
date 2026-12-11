test_that("simple formulas (phase 1) still work", {
  expect_equal(molar_mass("H2O"), 18.015)
  expect_equal(molar_mass("NaCl"), 58.44)
  expect_equal(molar_mass("C6H12O6"), 180.156)
})

test_that("formulas with brackets work", {
  expect_equal(molar_mass("Ca(OH)2"), 74.092)
  expect_equal(molar_mass("Mg3(PO4)2"), 262.855)
})

test_that("hydrates work", {
  expect_equal(molar_mass("CuSO4·5H2O"), 249.677)
})

test_that("unknown elements give a clear error", {
  expect_error(molar_mass("Xy2"), "Unknown element")
})
