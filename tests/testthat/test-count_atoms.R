test_that("simple formulas are counted", {
  expect_equal(count_atoms("H2O"), c(H = 2, O = 1))
  expect_equal(count_atoms("NaCl"), c(Na = 1, Cl = 1))
  expect_equal(count_atoms("C6H12O6"), c(C = 6, H = 12, O = 6))
})

test_that("the same element appearing twice is added up", {
  expect_equal(count_atoms("CH3COOH"), c(C = 2, H = 4, O = 2))
})

test_that("brackets multiply their content", {
  expect_equal(count_atoms("Ca(OH)2"), c(Ca = 1, O = 2, H = 2))
  expect_equal(count_atoms("Mg3(PO4)2"), c(Mg = 3, P = 2, O = 8))
  expect_equal(count_atoms("(NH4)2SO4"), c(N = 2, H = 8, S = 1, O = 4))
})

test_that("nested and square brackets work", {
  expect_equal(count_atoms("K4[Fe(CN)6]"), c(K = 4, Fe = 1, C = 6, N = 6))
})

test_that("hydrates are added, with any separator", {
  expected <- c(Cu = 1, S = 1, O = 9, H = 10)
  expect_equal(count_atoms("CuSO4·5H2O"), expected)   # middle dot ·
  expect_equal(count_atoms("CuSO4*5H2O"), expected)
  expect_equal(count_atoms("CuSO4.5H2O"), expected)
})

test_that("spaces are ignored", {
  expect_equal(count_atoms(" Ca (OH)2 "), c(Ca = 1, O = 2, H = 2))
})

test_that("invalid formulas give a clear error", {
  expect_error(count_atoms("h2o"), "unexpected characters")
  expect_error(count_atoms("H2O!"), "unexpected characters")
  expect_error(count_atoms("Ca(OH2"), "unclosed")
  expect_error(count_atoms("CaOH)2"), "unmatched")
  expect_error(count_atoms("K4[Fe(CN)6)"), "unmatched")
  expect_error(count_atoms("Ca()2"), "empty brackets")
  expect_error(count_atoms("(2H)"), "misplaced number")
  expect_error(count_atoms("5"), "no elements")
  expect_error(count_atoms("CuSO4·"), "separator")
  expect_error(count_atoms(""), "empty")
})

test_that("input must be a single string", {
  expect_error(count_atoms(18), "single text string")
  expect_error(count_atoms(c("H2O", "NaCl")), "single text string")
  expect_error(count_atoms(NA_character_), "single text string")
})
