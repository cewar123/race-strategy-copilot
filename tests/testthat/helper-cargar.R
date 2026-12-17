# Localiza la raíz del repo subiendo desde el directorio de trabajo
# (testthat trabaja dentro de tests/testthat/).
localizar_raiz <- function() {
  ruta <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(ruta, "R", "load.R"))) return(ruta)
    ruta <- dirname(ruta)
  }
  stop("No se encontró la raíz del repo (R/load.R).")
}
RAIZ <- localizar_raiz()
for (f in c("load.R", "fuel.R", "strategy.R", "tyres.R", "report.R")) {
  source(file.path(RAIZ, "R", f))
}
