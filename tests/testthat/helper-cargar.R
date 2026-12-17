# Localiza la raíz del repo subiendo desde el directorio de trabajo
# (testthat trabaja dentro de tests/testthat/) y carga el núcleo con el
# mismo loader que usan la app y el informe.
localizar_raiz <- function() {
  ruta <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(ruta, "R", "cargar_nucleo.R"))) return(ruta)
    ruta <- dirname(ruta)
  }
  stop("No se encontró la raíz del repo (R/cargar_nucleo.R).")
}
RAIZ <- localizar_raiz()
source(file.path(RAIZ, "R", "cargar_nucleo.R"), encoding = "UTF-8")
cargar_nucleo(RAIZ)
