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

# Campos que se guardan en una sesión, con el tipo de input (para saber qué
# función update_* usar al restaurar). El plan de paradas se guarda aparte.
CAMPOS_SESION <- c(
  capacidad_l = "numeric",
  consumo_manual = "numeric",
  usar_consumo_estimado = "checkbox",
  vueltas_totales = "numeric",
  perdida_parada_s = "numeric",
  peso_auto_piloto_kg = "numeric",
  densidad_gasolina_kg_l = "numeric",
  tiempo_optimo_s = "numeric",
  degradacion_s_vuelta = "numeric",
  exponente_peso = "numeric",
  compuestos_disponibles = "checkboxGroup",
  delta_blando_medio_s = "slider",
  delta_blando_duro_s = "slider",
  factor_degradacion_blando = "numeric",
  factor_degradacion_duro = "numeric",
  cliff_blando_vueltas = "numeric",
  cliff_medio_vueltas = "numeric",
  cliff_duro_vueltas = "numeric",
  sc_cada_n_vueltas = "numeric",
  sc_duracion_media_vueltas = "numeric",
  sc_penalizacion_s_por_vuelta = "numeric",
  sc_consumo_pct = "slider",
  perdida_parada_sc_s = "numeric",
  n_sim_mc = "select",
  reserva_l = "numeric",
  tiempo_extra_parada_s = "numeric",
  demo_sel = "select"
)

# Fotografía de la configuración actual (parámetros + plan) para guardarla.
sesion_actual <- function(input, plan = NULL) {
  campos <- lapply(names(CAMPOS_SESION), function(id) input[[id]])
  names(campos) <- names(CAMPOS_SESION)
  plan_guardado <- if (!is.null(plan) && isTRUE(plan$valido)) {
    list(n_paradas = length(plan$paradas),
         modo_repostaje = plan$modo_repostaje,
         paradas = plan$paradas,
         compuestos = plan$nombres_compuestos,
         repostajes_l = plan$repostajes_l)
  } else {
    NULL
  }
  list(version = 1L, fecha = as.character(Sys.time()),
       campos = campos, plan = plan_guardado)
}

# Lee y valida un archivo de sesión.
leer_sesion <- function(ruta) {
  s <- tryCatch(suppressWarnings(readRDS(ruta)),
                error = function(e) stop("No se pudo leer la sesión: ", conditionMessage(e)))
  if (!is.list(s) || is.null(s$version) || !identical(as.integer(s$version), 1L) ||
      is.null(s$campos)) {
    stop("Archivo de sesión inválido o de otra versión.")
  }
  s
}

# Aplica los campos guardados a los inputs de la sesión Shiny.
restaurar_campos <- function(session, sesion) {
  for (id in names(sesion$campos)) {
    tipo <- CAMPOS_SESION[[id]]
    valor <- sesion$campos[[id]]
    if (is.null(tipo) || is.null(valor)) next
    switch(tipo,
      numeric = shiny::updateNumericInput(session, id, value = valor),
      slider = shiny::updateSliderInput(session, id, value = valor),
      select = shiny::updateSelectInput(session, id, selected = valor),
      checkbox = shiny::updateCheckboxInput(session, id, value = valor),
      checkboxGroup = shiny::updateCheckboxGroupInput(session, id, selected = valor)
    )
  }
  invisible(sesion)
}
