# Calculate molar mass (g/mol) from a chemical formula,
# e.g. molar_mass("C6H12O6"), molar_mass("Ca(OH)2"), molar_mass("CuSO4·5H2O")
molar_mass <- function(formula) {

  # 1. count atoms of each element (see R/count_atoms.R)
  counts <- count_atoms(formula)

  # 2. every element must be in the table of atomic masses
  unknown <- setdiff(names(counts), names(atomic_masses))
  if (length(unknown) > 0) {
    stop("Unknown element(s) in \"", formula, "\": ",
         paste(unknown, collapse = ", "), ".", call. = FALSE)
  }

  # 3. sum atomic masses times counts
  sum(atomic_masses[names(counts)] * counts)
}
