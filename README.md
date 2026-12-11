# chem-calc

Calculator for chemical and mass-balance calculations in R, with a web interface in Shiny.

**▶ Try the app: <https://smidovan.shinyapps.io/chem-calc/>**, no installation needed.

![Molar mass tab of the chem-calc app](images/app-molar-mass.jpg)

## Features

- **Molar mass** from a chemical formula, including
  - brackets: `Ca(OH)2`, `Mg3(PO4)2`, nested `K4[Fe(CN)6]`
  - hydrates: `CuSO4·5H2O` (separator `·`, `*` or `.`)
  - elemental composition and mass fractions
- **Conversions**: mass ↔ amount of substance (`n = m / M`), molar concentration (`c = n / V`)
- **Preparing a solution**: how much substance to weigh out for a given volume and concentration
- **Dilution** `c₁V₁ = c₂V₂`: give any three values, the fourth is calculated
- Clear error messages for invalid input (e.g. `"h2o"`, unknown elements, unmatched brackets)
- Tested with [testthat](https://testthat.r-lib.org/)

## Usage in R

Clone the repository, open `chem-calc.Rproj` in RStudio and load the functions:

```r
for (f in list.files("R", full.names = TRUE)) source(f)
```

### Molar mass

```r
molar_mass("C6H12O6")
#> [1] 180.156

molar_mass("Ca(OH)2")
#> [1] 74.092

molar_mass("CuSO4·5H2O")
#> [1] 249.677

count_atoms("K4[Fe(CN)6]")
#>  K Fe  C  N
#>  4  1  6  6
```

### Conversions

Units: mass in g, amount in mol, volume in L, concentration in mol/L.
The molar mass `M` can be a number or a formula.

```r
moles(10, "NaCl")                 # n = m / M
#> [1] 0.1711157

mass_from_moles(0.5, "H2O")       # m = n * M
#> [1] 9.0075

# How much NaCl for 250 mL of a 0.1 mol/L solution?
mass_for_solution(c = 0.1, V = 0.25, M = "NaCl")
#> [1] 1.461
```

### Dilution

Leave out the value you want to calculate. Both volumes must be in the same unit.

```r
dilution(c1 = 2, V1 = 10, c2 = 0.5)    # final volume
#> V2
#> 40

dilution(c1 = 1, c2 = 0.1, V2 = 100)   # how much stock solution to pipette
#> V1
#> 10
```

### Invalid input

```r
molar_mass("Xy2")
#> Error: Unknown element(s) in "Xy2": Xy.
```

## Running the web app locally

```r
install.packages(c("shiny", "bslib"))
shiny::runApp()
```

## Running the tests

```r
install.packages("testthat")
testthat::test_dir("tests/testthat")
```

## Project structure

```
R/
  atomic_masses.R   table of standard atomic weights
  count_atoms.R     formula parser (brackets, hydrates)
  molar_mass.R      molar mass from a formula
  conversions.R     moles, molarity, solution mass, dilution
tests/testthat/     automated tests
app.R               Shiny web app
```

## Limitations

- The table of atomic masses currently contains 13 common elements
  (H, C, N, O, Na, Mg, P, S, Cl, K, Ca, Fe, Cu). Other elements can be added
  in `R/atomic_masses.R`.
- Charges (e.g. `SO4^2-`) and isotopes are not supported.

## Author

Anna Šmídová. This project was created while learning R, Git and GitHub.

## License

[MIT](LICENSE)
