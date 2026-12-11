# testthat runs every file named helper-*.R before the tests.
# Here we load all functions of the project from the R/ folder.
for (file in list.files(test_path("..", "..", "R"), pattern = "\\.R$",
                        full.names = TRUE)) {
  source(file)
}
