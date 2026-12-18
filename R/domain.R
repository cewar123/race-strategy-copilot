# Objetos de dominio S3 y presets por categoría de automovilismo.
#
# Agrupar los parámetros en constructores validados (`coche_spec`, `sc_spec`,
# `circuito_spec`) evita firmar funciones con 25 escalares inconexos y prepara
# el núcleo para escalar a parrilla completa y configuraciones reutilizables.

especificacion_coche <- function(capacidad_l = CFG$capacidad_l,
                                 combustible_inicial_l = capacidad_l,
                                 consumo_l_vuelta = CFG$consumo_l_vuelta,
                                 consumo_sd_l_vuelta = 0.05 * consumo_l_vuelta,
                                 peso_auto_piloto_kg = CFG$peso_auto_piloto_kg,
                                 densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                 exponente_peso = CFG$exponente_peso,
                                 combustible_referencia_l = CFG$combustible_referencia_l) {
  if (is.na(capacidad_l) || capacidad_l <= 0) {
    stop("`capacidad_l` debe ser > 0.")
  }
  if (is.na(combustible_inicial_l) || combustible_inicial_l <= 0 ||
      combustible_inicial_l > capacidad_l) {
    stop("`combustible_inicial_l` debe estar en (0, capacidad_l].")
  }
  if (is.na(consumo_l_vuelta) || consumo_l_vuelta <= 0 ||
      is.na(consumo_sd_l_vuelta) || consumo_sd_l_vuelta < 0) {
    stop("`consumo_l_vuelta` debe ser > 0 y `consumo_sd_l_vuelta` >= 0.")
  }
  if (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0 ||
      is.na(densidad_gasolina_kg_l) || densidad_gasolina_kg_l <= 0) {
    stop("`peso_auto_piloto_kg` y `densidad_gasolina_kg_l` deben ser > 0.")
  }
  if (is.na(exponente_peso) || exponente_peso < 0) {
    stop("`exponente_peso` debe ser >= 0.")
  }
  structure(
    list(
      capacidad_l = as.numeric(capacidad_l),
      combustible_inicial_l = as.numeric(combustible_inicial_l),
      consumo_l_vuelta = as.numeric(consumo_l_vuelta),
      consumo_sd_l_vuelta = as.numeric(consumo_sd_l_vuelta),
      peso_auto_piloto_kg = as.numeric(peso_auto_piloto_kg),
      densidad_gasolina_kg_l = as.numeric(densidad_gasolina_kg_l),
      exponente_peso = as.numeric(exponente_peso),
      combustible_referencia_l = as.numeric(combustible_referencia_l)
    ),
    class = "coche_spec"
  )
}

print.coche_spec <- function(x, ...) {
  cat(sprintf(
    "<coche_spec> tanque=%.1f l (inicio=%.1f l) \u00b7 consumo=%.2f\u00b1%.2f l/v \u00b7 peso=%.0f kg (exp=%.2f)\n",
    x$capacidad_l, x$combustible_inicial_l, x$consumo_l_vuelta,
    x$consumo_sd_l_vuelta, x$peso_auto_piloto_kg, x$exponente_peso
  ))
  invisible(x)
}

especificacion_sc <- function(tasa_por_vuelta = 1 / CFG$sc_cada_n_vueltas,
                              duracion_media_vueltas = CFG$sc_duracion_media_vueltas,
                              penalizacion_s_por_vuelta = CFG$sc_penalizacion_s_por_vuelta,
                              factor_consumo = CFG$sc_factor_consumo,
                              factor_degradacion = CFG$sc_factor_degradacion,
                              perdida_parada_sc_s = CFG$perdida_parada_sc_s) {
  if (is.na(tasa_por_vuelta) || tasa_por_vuelta < 0 || tasa_por_vuelta > 1) {
    stop("`tasa_por_vuelta` debe estar en [0, 1].")
  }
  if (is.na(duracion_media_vueltas) || duracion_media_vueltas <= 0 ||
      is.na(penalizacion_s_por_vuelta) || penalizacion_s_por_vuelta < 0) {
    stop("`duracion_media_vueltas` debe ser > 0 y `penalizacion_s_por_vuelta` >= 0.")
  }
  if (is.na(factor_consumo) || factor_consumo <= 0 || factor_consumo > 1 ||
      is.na(factor_degradacion) || factor_degradacion < 0 || factor_degradacion > 1) {
    stop("`factor_consumo` debe estar en (0, 1] y `factor_degradacion` en [0, 1].")
  }
  if (is.na(perdida_parada_sc_s) || perdida_parada_sc_s < 0) {
    stop("`perdida_parada_sc_s` debe ser >= 0.")
  }
  structure(
    list(
      tasa_por_vuelta = as.numeric(tasa_por_vuelta),
      duracion_media_vueltas = as.numeric(duracion_media_vueltas),
      penalizacion_s_por_vuelta = as.numeric(penalizacion_s_por_vuelta),
      factor_consumo = as.numeric(factor_consumo),
      factor_degradacion = as.numeric(factor_degradacion),
      perdida_parada_sc_s = as.numeric(perdida_parada_sc_s)
    ),
    class = "sc_spec"
  )
}

print.sc_spec <- function(x, ...) {
  cat(sprintf(
    "<sc_spec> tasa=%.4f/v \u00b7 duracion=%.1f v \u00b7 pen=%.1f s/v \u00b7 consumo=%.0f%% \u00b7 deg=%.0f%% \u00b7 pit_sc=%.1f s\n",
    x$tasa_por_vuelta, x$duracion_media_vueltas, x$penalizacion_s_por_vuelta,
    100 * x$factor_consumo, 100 * x$factor_degradacion, x$perdida_parada_sc_s
  ))
  invisible(x)
}

especificacion_circuito <- function(perdida_parada_s = CFG$perdida_parada_s,
                                    dificultad_pista = CFG$dificultad_pista,
                                    delta_umbral_s = CFG$delta_umbral_adelantamiento_s,
                                    escala_s = CFG$escala_adelantamiento_s,
                                    coste_aire_sucio_s = CFG$coste_aire_sucio_s,
                                    umbral_aire_sucio_s = CFG$umbral_aire_sucio_s,
                                    umbral_pegado_s = CFG$umbral_pegado_s) {
  if (is.na(perdida_parada_s) || perdida_parada_s < 0) {
    stop("`perdida_parada_s` debe ser >= 0.")
  }
  if (is.na(dificultad_pista) || dificultad_pista <= 0 || dificultad_pista > 1) {
    stop("`dificultad_pista` debe estar en (0, 1].")
  }
  if (is.na(escala_s) || escala_s <= 0 ||
      is.na(coste_aire_sucio_s) || coste_aire_sucio_s < 0 ||
      is.na(umbral_aire_sucio_s) || umbral_aire_sucio_s <= 0 ||
      is.na(umbral_pegado_s) || umbral_pegado_s <= 0) {
    stop("Par\u00e1metros de adelantamiento/aire sucio inv\u00e1lidos.")
  }
  structure(
    list(
      perdida_parada_s = as.numeric(perdida_parada_s),
      dificultad_pista = as.numeric(dificultad_pista),
      delta_umbral_s = as.numeric(delta_umbral_s),
      escala_s = as.numeric(escala_s),
      coste_aire_sucio_s = as.numeric(coste_aire_sucio_s),
      umbral_aire_sucio_s = as.numeric(umbral_aire_sucio_s),
      umbral_pegado_s = as.numeric(umbral_pegado_s)
    ),
    class = "circuito_spec"
  )
}

print.circuito_spec <- function(x, ...) {
  cat(sprintf(
    "<circuito_spec> pit=%.1f s \u00b7 dificultad=%.2f \u00b7 umbral_pase=%.2f s \u00b7 aire_sucio=%.2f s (<%.1f s)\n",
    x$perdida_parada_s, x$dificultad_pista, x$delta_umbral_s,
    x$coste_aire_sucio_s, x$umbral_aire_sucio_s
  ))
  invisible(x)
}

# Biblioteca de presets orientativos por categoría para onboarding rápido.
# Todos son valores de partida editables, no homologaciones oficiales.
presets_categoria <- function() {
  list(
    gt3 = list(
      nombre = "GT3 Resistencia (SRO / IMSA)",
      capacidad_l = 120,
      consumo_manual = 2.8,
      peso_auto_piloto_kg = 1350,
      perdida_parada_s = 32,
      perdida_parada_sc_s = 15,
      tiempo_extra_parada_s = 25,
      sc_cada_n_vueltas = 65,
      sc_duracion_media_vueltas = 3,
      delta_blando_medio_s = 0.35,
      delta_blando_duro_s = 0.95,
      cliff_blando_vueltas = 22,
      cliff_medio_vueltas = 35,
      cliff_duro_vueltas = 50
    ),
    tcr = list(
      nombre = "TCR / Turismos Nacionales",
      capacidad_l = 100,
      consumo_manual = 1.8,
      peso_auto_piloto_kg = 1265,
      perdida_parada_s = 25,
      perdida_parada_sc_s = 12,
      tiempo_extra_parada_s = 5,
      sc_cada_n_vueltas = 80,
      sc_duracion_media_vueltas = 3,
      delta_blando_medio_s = 0.4,
      delta_blando_duro_s = 1.1,
      cliff_blando_vueltas = 18,
      cliff_medio_vueltas = 28,
      cliff_duro_vueltas = 42
    ),
    monoplaza = list(
      nombre = "Monoplaza / F\u00f3rmula (F4 / F3)",
      capacidad_l = 65,
      consumo_manual = 1.4,
      peso_auto_piloto_kg = 650,
      perdida_parada_s = 21,
      perdida_parada_sc_s = 10,
      tiempo_extra_parada_s = 0,
      sc_cada_n_vueltas = 50,
      sc_duracion_media_vueltas = 3,
      delta_blando_medio_s = 0.55,
      delta_blando_duro_s = 1.35,
      cliff_blando_vueltas = 14,
      cliff_medio_vueltas = 24,
      cliff_duro_vueltas = 36
    ),
    simracing = list(
      nombre = "Simracing (ACC / iRacing GT)",
      capacidad_l = 110,
      consumo_manual = 2.5,
      peso_auto_piloto_kg = 1320,
      perdida_parada_s = 28,
      perdida_parada_sc_s = 14,
      tiempo_extra_parada_s = 15,
      sc_cada_n_vueltas = 120,
      sc_duracion_media_vueltas = 2.5,
      delta_blando_medio_s = 0.3,
      delta_blando_duro_s = 0.85,
      cliff_blando_vueltas = 20,
      cliff_medio_vueltas = 32,
      cliff_duro_vueltas = 48
    )
  )
}
