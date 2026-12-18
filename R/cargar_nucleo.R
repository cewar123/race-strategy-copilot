# Punto único de carga del núcleo.
#
# La app, los tests y el informe llaman a `cargar_nucleo()` en lugar de
# repetir la lista de source() cada uno: si se añade un archivo, se añade
# aquí una sola vez. El orden importa: config.R define CFG, que usan el
# resto de archivos como valor por defecto de sus argumentos.
cargar_nucleo <- function(raiz = ".", envir = parent.frame()) {
  archivos <- c(
    "config.R",          # CFG: parámetros por defecto
    "domain.R",          # constructores S3 y presets por categoría
    "load.R",            # ingesta y normalización
    "fuel.R",            # consumo, trayectoria y modelo de tiempo
    "plan.R",            # plan personalizado (validación y resumen)
    "simulation.R",      # simulación de escenarios
    "race.R",            # duelo con el de delante y solver de ritmo
    "strategy_search.R", # compuestos y buscador de estrategia
    "tyres.R",           # regresión de degradación
    "report.R"           # resumen y render del informe
  )
  for (archivo in archivos) {
    # Se carga en `envir` (por defecto, el entorno de quien llama): la app
    # Shiny, el chunk del informe o el test comparten un mismo espacio.
    source(file.path(raiz, "R", archivo), encoding = "UTF-8", local = envir)
  }
  invisible(archivos)
}
