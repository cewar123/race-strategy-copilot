# Race Strategy & Tyre Copilot — Shiny (3 vistas: Estrategia, Neumáticos, Informe).
# Ejecutar desde la raíz del repo:  .\correr-app.ps1
#                                o  Rscript -e "shiny::runApp('app')"
#
# La app se compone de módulos (app/mod_*.R); esto solo carga y arranca.

library(shiny)

# Localiza R/*.R tanto si se corre desde la raíz como desde app/
raiz <- if (file.exists(file.path("R", "cargar_nucleo.R"))) "." else ".."
source(file.path(raiz, "R", "cargar_nucleo.R"), encoding = "UTF-8")
cargar_nucleo(raiz)

# Demos sintéticas incluidas (documentadas como sintéticas en el README).
RUTA_DEMOS <- rutas_demo(raiz)
ETIQUETAS_DEMO <- etiquetas_demo
RUTA_DEMO <- RUTA_DEMOS[["sprint"]]

for (archivo in c("helpers.R", "mod_plan.R", "mod_estrategia.R",
                  "mod_neumaticos.R", "mod_comparador.R", "mod_informe.R",
                  "ui.R", "server.R")) {
  source(file.path(raiz, "app", archivo), encoding = "UTF-8")
}

shinyApp(ui = ui, server = server)
