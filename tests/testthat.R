# Runner de la suite desde la raíz del repo:
#   Rscript tests/testthat.R
library(testthat)

testthat::test_dir(
  file.path("tests", "testthat"),
  stop_on_failure = TRUE
)
