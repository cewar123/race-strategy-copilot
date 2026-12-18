# Race Strategy & Tyre Copilot — Shiny (4 vistas).
# Ejecutar desde la raíz del repo:  .\correr-app.ps1
#                                o  Rscript -e "shiny::runApp('app')"
#
# La app se compone de módulos (app/mod_*.R); esto solo carga y arranca.
# OJO: no llamar a los archivos ui.R/server.R: Shiny interpretaría el
# directorio como el formato clásico de dos archivos e ignoraría app.R.

library(shiny)

# Localiza R/*.R tanto si se corre desde la raíz como desde app/
raiz <- if (file.exists(file.path("R", "cargar_nucleo.R"))) "." else ".."

# Shiny evalúa app.R dentro de una función (..stacktraceon..): `parent.frame()`
# o `local = TRUE` no apuntan al entorno de la app. Por eso creamos uno propio
# y cargamos ahí el núcleo y los módulos: así app_ui.R/app_server.R ven
# RUTA_DEMOS, ETIQUETAS_DEMO y CFG sin depender de cómo se haya lanzado la app.
entorno_app <- new.env(parent = globalenv())
source(file.path(raiz, "R", "cargar_nucleo.R"), encoding = "UTF-8", local = entorno_app)
entorno_app$cargar_nucleo(raiz, envir = entorno_app)
entorno_app$raiz <- raiz

# Demos sintéticas incluidas (documentadas como sintéticas en el README).
entorno_app$RUTA_DEMOS <- entorno_app$rutas_demo(raiz)
entorno_app$ETIQUETAS_DEMO <- entorno_app$etiquetas_demo
entorno_app$RUTA_DEMO <- entorno_app$RUTA_DEMOS[["sprint"]]

for (archivo in c("helpers.R", "mod_plan.R", "mod_estrategia.R",
                  "mod_carrera.R", "mod_neumaticos.R", "mod_comparador.R",
                  "mod_informe.R", "app_ui.R", "app_server.R")) {
  source(file.path(raiz, "app", archivo), encoding = "UTF-8", local = entorno_app)
}

shinyApp(ui = entorno_app$ui, server = entorno_app$server)
