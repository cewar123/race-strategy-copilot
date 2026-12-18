\name{simular_escenario_mc}
\alias{simular_escenario_mc}
\title{simular_escenario_mc}
\description{Objeto exportado del nucleo de racestrategy: \code{simular_escenario_mc}.}
\usage{
simular_escenario_mc(n_paradas = 1, vueltas_totales, capacidad_l, consumo_medio_l_vuelta, consumo_sd_l_vuelta, perdida_parada_s = CFG$perdida_parada_s, sc_tasa_por_vuelta = 1/CFG$sc_cada_n_vueltas, sc_duracion_media_vueltas = CFG$sc_duracion_media_vueltas, sc_penalizacion_s_por_vuelta = CFG$sc_penalizacion_s_por_vuelta, sc_factor_consumo = CFG$sc_factor_consumo, sc_factor_degradacion = CFG$sc_factor_degradacion, perdida_parada_sc_s = CFG$perdida_parada_sc_s, paradas = NULL, repostajes_l = NULL, modo_repostaje = NULL, reserva_l = CFG$reserva_l, tiempo_extra_parada_s = 0, peso_auto_piloto_kg = NA_real_, densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l, exponente_peso = CFG$exponente_peso, tiempo_optimo_s = NA_real_, degradacion_s_vuelta = 0, compuestos = NULL, tiempo_vuelta_base_s = NA_real_, combustible_inicial_l = capacidad_l, coche_spec = NULL, sc_spec = NULL, n_sim = CFG$n_sim, semilla = CFG$semilla, devolver_muestras = FALSE)
}
\arguments{
  \item{n_paradas}{Parametro de entrada.}
  \item{vueltas_totales}{Parametro de entrada.}
  \item{capacidad_l}{Parametro de entrada.}
  \item{consumo_medio_l_vuelta}{Parametro de entrada.}
  \item{consumo_sd_l_vuelta}{Parametro de entrada.}
  \item{perdida_parada_s}{Parametro de entrada.}
  \item{sc_tasa_por_vuelta}{Parametro de entrada.}
  \item{sc_duracion_media_vueltas}{Parametro de entrada.}
  \item{sc_penalizacion_s_por_vuelta}{Parametro de entrada.}
  \item{sc_factor_consumo}{Parametro de entrada.}
  \item{sc_factor_degradacion}{Parametro de entrada.}
  \item{perdida_parada_sc_s}{Parametro de entrada.}
  \item{paradas}{Parametro de entrada.}
  \item{repostajes_l}{Parametro de entrada.}
  \item{modo_repostaje}{Parametro de entrada.}
  \item{reserva_l}{Parametro de entrada.}
  \item{tiempo_extra_parada_s}{Parametro de entrada.}
  \item{peso_auto_piloto_kg}{Parametro de entrada.}
  \item{densidad_gasolina_kg_l}{Parametro de entrada.}
  \item{exponente_peso}{Parametro de entrada.}
  \item{tiempo_optimo_s}{Parametro de entrada.}
  \item{degradacion_s_vuelta}{Parametro de entrada.}
  \item{compuestos}{Parametro de entrada.}
  \item{tiempo_vuelta_base_s}{Parametro de entrada.}
  \item{combustible_inicial_l}{Parametro de entrada.}
  \item{coche_spec}{Parametro de entrada.}
  \item{sc_spec}{Parametro de entrada.}
  \item{n_sim}{Parametro de entrada.}
  \item{semilla}{Parametro de entrada.}
  \item{devolver_muestras}{Parametro de entrada.}
}
\value{Resultado del calculo o resumen correspondiente.}
