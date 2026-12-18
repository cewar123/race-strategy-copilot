# Runner de la suite:
# - Desde la raíz del repo:  Rscript tests/testthat.R
# - Desde R CMD check:       test_check("racestrategy")
library(testthat)

if (file.exists(file.path("tests", "testthat"))) {
  testthat::test_dir(file.path("tests", "testthat"), stop_on_failure = TRUE)
} else if (dir.exists("testthat")) {
  library(racestrategy)
  testthat::test_check("racestrategy")
} else {
  stop("No se encontró el directorio de tests.")
}
