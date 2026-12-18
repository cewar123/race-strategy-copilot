# Localiza la raíz del repo cuando se ejecuta desde el árbol fuente;
# si se ejecuta bajo R CMD check (paquete instalado), carga `racestrategy`.
localizar_raiz <- function() {
  ruta <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(ruta, "R", "cargar_nucleo.R"))) return(ruta)
    ruta <- dirname(ruta)
  }
  NULL
}
RAIZ <- localizar_raiz()
if (!is.null(RAIZ)) {
  source(file.path(RAIZ, "R", "cargar_nucleo.R"), encoding = "UTF-8")
  cargar_nucleo(RAIZ)
} else {
  library(racestrategy)
}
