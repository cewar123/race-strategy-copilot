\name{simular_duelo}
\alias{simular_duelo}
\title{simular_duelo}
\description{Objeto exportado del nucleo de racestrategy: \code{simular_duelo}.}
\usage{
simular_duelo(vueltas_totales, capacidad_l, consumo_medio_l_vuelta, consumo_sd_l_vuelta, paradas, repostajes_l = NULL, modo_repostaje = "lleno", reserva_l = CFG$reserva_l, perdida_parada_s = CFG$perdida_parada_s, tiempo_extra_parada_s = CFG$tiempo_extra_parada_s, peso_auto_piloto_kg = NA_real_, densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l, exponente_peso = CFG$exponente_peso, tiempo_optimo_s = NA_real_, degradacion_s_vuelta = 0, compuestos = NULL, tiempo_vuelta_base_s = NA_real_, combustible_inicial_l = capacidad_l, rival = list(), n_rivales = 1L, delta_umbral_s = CFG$delta_umbral_adelantamiento_s, escala_s = CFG$escala_adelantamiento_s, coste_aire_sucio_s = CFG$coste_aire_sucio_s, umbral_aire_sucio_s = CFG$umbral_aire_sucio_s, dificultad_pista = CFG$dificultad_pista, umbral_pegado_s = CFG$umbral_pegado_s, sc_tasa_por_vuelta = 0, sc_duracion_media_vueltas = CFG$sc_duracion_media_vueltas, sc_factor_consumo = CFG$sc_factor_consumo, sc_factor_degradacion = CFG$sc_factor_degradacion, perdida_parada_sc_s = CFG$perdida_parada_sc_s, sc_agrupa_s_por_vuelta = CFG$sc_agrupa_s_por_vuelta, sc_gap_objetivo_s = CFG$sc_gap_objetivo_s, ritmo_extra_s_vuelta = 0, n_sim = CFG$n_sim_duelo, semilla = CFG$semilla, devolver_muestras = FALSE)
}
\arguments{
  \item{vueltas_totales}{Parametro de entrada.}
  \item{capacidad_l}{Parametro de entrada.}
  \item{consumo_medio_l_vuelta}{Parametro de entrada.}
  \item{consumo_sd_l_vuelta}{Parametro de entrada.}
  \item{paradas}{Parametro de entrada.}
  \item{repostajes_l}{Parametro de entrada.}
  \item{modo_repostaje}{Parametro de entrada.}
  \item{reserva_l}{Parametro de entrada.}
  \item{perdida_parada_s}{Parametro de entrada.}
  \item{tiempo_extra_parada_s}{Parametro de entrada.}
  \item{peso_auto_piloto_kg}{Parametro de entrada.}
  \item{densidad_gasolina_kg_l}{Parametro de entrada.}
  \item{exponente_peso}{Parametro de entrada.}
  \item{tiempo_optimo_s}{Parametro de entrada.}
  \item{degradacion_s_vuelta}{Parametro de entrada.}
  \item{compuestos}{Parametro de entrada.}
  \item{tiempo_vuelta_base_s}{Parametro de entrada.}
  \item{combustible_inicial_l}{Parametro de entrada.}
  \item{rival}{Parametro de entrada.}
  \item{n_rivales}{Parametro de entrada.}
  \item{delta_umbral_s}{Parametro de entrada.}
  \item{escala_s}{Parametro de entrada.}
  \item{coste_aire_sucio_s}{Parametro de entrada.}
  \item{umbral_aire_sucio_s}{Parametro de entrada.}
  \item{dificultad_pista}{Parametro de entrada.}
  \item{umbral_pegado_s}{Parametro de entrada.}
  \item{sc_tasa_por_vuelta}{Parametro de entrada.}
  \item{sc_duracion_media_vueltas}{Parametro de entrada.}
  \item{sc_factor_consumo}{Parametro de entrada.}
  \item{sc_factor_degradacion}{Parametro de entrada.}
  \item{perdida_parada_sc_s}{Parametro de entrada.}
  \item{sc_agrupa_s_por_vuelta}{Parametro de entrada.}
  \item{sc_gap_objetivo_s}{Parametro de entrada.}
  \item{ritmo_extra_s_vuelta}{Parametro de entrada.}
  \item{n_sim}{Parametro de entrada.}
  \item{semilla}{Parametro de entrada.}
  \item{devolver_muestras}{Parametro de entrada.}
}
\value{Resultado del calculo o resumen correspondiente.}
