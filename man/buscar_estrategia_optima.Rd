\name{buscar_estrategia_optima}
\alias{buscar_estrategia_optima}
\title{buscar_estrategia_optima}
\description{Objeto exportado del nucleo de racestrategy: \code{buscar_estrategia_optima}.}
\usage{
buscar_estrategia_optima(vueltas_totales, capacidad_l, consumo_l_vuelta, reserva_l = CFG$reserva_l, perdida_parada_s = CFG$perdida_parada_s, tiempo_extra_parada_s = CFG$tiempo_extra_parada_s, tiempo_optimo_s = NA_real_, tiempo_base_s = NA_real_, peso_auto_piloto_kg = NA_real_, densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l, exponente_peso = CFG$exponente_peso, degradacion_base_s_vuelta = 0, compuestos_disponibles = "medio", delta_blando_medio_s = CFG$delta_blando_medio_s, delta_blando_duro_s = CFG$delta_blando_duro_s, factor_degradacion_blando = CFG$factor_degradacion_blando, factor_degradacion_duro = CFG$factor_degradacion_duro, cliff_blando_vueltas = CFG$cliff_blando_vueltas, cliff_medio_vueltas = CFG$cliff_medio_vueltas, cliff_duro_vueltas = CFG$cliff_duro_vueltas, combustible_inicial_l = capacidad_l, max_paradas = CFG$max_paradas_busqueda, top_n = 5)
}
\arguments{
  \item{vueltas_totales}{Parametro de entrada.}
  \item{capacidad_l}{Parametro de entrada.}
  \item{consumo_l_vuelta}{Parametro de entrada.}
  \item{reserva_l}{Parametro de entrada.}
  \item{perdida_parada_s}{Parametro de entrada.}
  \item{tiempo_extra_parada_s}{Parametro de entrada.}
  \item{tiempo_optimo_s}{Parametro de entrada.}
  \item{tiempo_base_s}{Parametro de entrada.}
  \item{peso_auto_piloto_kg}{Parametro de entrada.}
  \item{densidad_gasolina_kg_l}{Parametro de entrada.}
  \item{exponente_peso}{Parametro de entrada.}
  \item{degradacion_base_s_vuelta}{Parametro de entrada.}
  \item{compuestos_disponibles}{Parametro de entrada.}
  \item{delta_blando_medio_s}{Parametro de entrada.}
  \item{delta_blando_duro_s}{Parametro de entrada.}
  \item{factor_degradacion_blando}{Parametro de entrada.}
  \item{factor_degradacion_duro}{Parametro de entrada.}
  \item{cliff_blando_vueltas}{Parametro de entrada.}
  \item{cliff_medio_vueltas}{Parametro de entrada.}
  \item{cliff_duro_vueltas}{Parametro de entrada.}
  \item{combustible_inicial_l}{Parametro de entrada.}
  \item{max_paradas}{Parametro de entrada.}
  \item{top_n}{Parametro de entrada.}
}
\value{Resultado del calculo o resumen correspondiente.}
