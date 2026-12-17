# Helpers de la app (se cargan antes que los módulos).

# Valor numérico seguro para inputs que pueden llegar NULL/NA mientras
# Shiny aún no ha enviado el valor al servidor.
num_input <- function(x, defecto) {
  if (is.null(x) || length(x) != 1 || is.na(x)) defecto else x
}

# Etiqueta legible de un compuesto ("blando" -> "Blando").
etiqueta_compuesto <- function(x) {
  paste(toupper(substring(x, 1, 1)), substring(x, 2), sep = "")
}
