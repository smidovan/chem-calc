# Calculate molar mass (g/mol) from a simple chemical formula,
# e.g. molar_mass("C6H12O6")
molar_mass <- function(formula) {
  
  # 1. split formula into parts like "C6", "H12", "O6"
  parts <- regmatches(formula, gregexpr("[A-Z][a-z]?[0-9]*", formula))[[1]]
  # 2. separate element symbols and counts
  elements <- sub("[0-9]+$", "", parts)
  counts <- as.numeric(sub("^[A-Z][a-z]?", "", parts))
  # 3. missing count means 1
  counts[is.na(counts)] <- 1
  # 4. sum atomic masses times counts
  sum(atomic_masses[elements] * counts)
}
