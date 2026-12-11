# Basic conversions between mass, amount of substance, volume and concentration.
#
# Units used everywhere:
#   mass  m  ... g
#   amount n ... mol
#   molar mass M ... g/mol  (a number, or a formula like "NaCl")
#   volume V ... L
#   concentration c ... mol/L
#
# All functions work with vectors too, e.g. moles(c(1, 2, 5), "NaCl").


# Amount of substance from mass: n = m / M
# moles(18.015, "H2O") -> 1
moles <- function(mass, M) {
  check_number(mass, "mass", allow_zero = TRUE)
  M <- resolve_molar_mass(M)
  mass / M
}


# Mass from amount of substance: m = n * M
# mass_from_moles(2, "H2O") -> 36.03
mass_from_moles <- function(n, M) {
  check_number(n, "n", allow_zero = TRUE)
  M <- resolve_molar_mass(M)
  n * M
}


# Molar concentration: c = n / V
# molarity(0.5, 0.25) -> 2 (mol/L)
molarity <- function(n, V) {
  check_number(n, "n", allow_zero = TRUE)
  check_number(V, "V")
  n / V
}


# Mass to weigh out to prepare a solution: m = c * V * M
# "How much NaCl for 250 mL of 0.1 M solution?"
# mass_for_solution(c = 0.1, V = 0.25, M = "NaCl") -> 1.461 (g)
mass_for_solution <- function(c, V, M) {
  check_number(c, "c", allow_zero = TRUE)
  check_number(V, "V")
  M <- resolve_molar_mass(M)
  c * V * M
}


# Dilution: c1 * V1 = c2 * V2
# Give any three values, the function calculates the missing one.
# Volumes can be in any unit (L, mL, ...), but both must be in the same one.
# dilution(c1 = 2, V1 = 10, c2 = 0.5) -> c(V2 = 40)
dilution <- function(c1 = NULL, V1 = NULL, c2 = NULL, V2 = NULL) {
  values <- list(c1 = c1, V1 = V1, c2 = c2, V2 = V2)
  missing_one <- names(values)[vapply(values, is.null, logical(1))]

  if (length(missing_one) != 1) {
    stop("Give exactly three of c1, V1, c2, V2; the missing one is calculated.",
         call. = FALSE)
  }
  for (name in setdiff(names(values), missing_one)) {
    check_number(values[[name]], name)
  }

  result <- switch(missing_one,
    c1 = c2 * V2 / V1,
    V1 = c2 * V2 / c1,
    c2 = c1 * V1 / V2,
    V2 = c1 * V1 / c2
  )

  # after filling in the result, check that it really is a dilution
  values[[missing_one]] <- result
  if (any(values$c2 > values$c1)) {
    warning("c2 is higher than c1: this is concentrating, not diluting.",
            call. = FALSE)
  }

  setNames(result, missing_one)
}


# ---- helpers ---------------------------------------------------------------

# M may be a number (g/mol) or a formula; formulas are converted with molar_mass()
resolve_molar_mass <- function(M) {
  if (is.character(M)) {
    M <- vapply(M, molar_mass, numeric(1), USE.NAMES = FALSE)
  }
  check_number(M, "M")
  M
}

# stop with a clear message if x is not a positive number
check_number <- function(x, name, allow_zero = FALSE) {
  if (!is.numeric(x) || length(x) == 0 || any(is.na(x))) {
    stop("`", name, "` must be a number.", call. = FALSE)
  }
  if (allow_zero && any(x < 0)) {
    stop("`", name, "` must not be negative.", call. = FALSE)
  }
  if (!allow_zero && any(x <= 0)) {
    stop("`", name, "` must be greater than zero.", call. = FALSE)
  }
  invisible(TRUE)
}
