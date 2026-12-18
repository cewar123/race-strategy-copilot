test_that("Monte Carlo: un tanque suficiente acaba casi siempre", {
  res <- monte_carlo_escenarios(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0.09,
    n_paradas = 1:3, n_sim = 200, semilla = 42
  )
  expect_true(all(res$prob_acabar > 0.99))
  expect_true(all(res$tiempo_total_mediana_s >= 25))  # >= 1 parada * 25 s
})

test_that("Monte Carlo: tanque chico con 1 parada tiene riesgo alto", {
  res <- simular_escenario_mc(
    n_paradas = 1, vueltas_totales = 60, capacidad_l = 40,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0.09,
    n_sim = 200, semilla = 42
  )
  expect_lt(res$prob_acabar, 0.05)
})

test_that("Monte Carlo es reproducible con la misma semilla", {
  args <- list(vueltas_totales = 60, capacidad_l = 100,
               consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0.09,
               n_paradas = 2, n_sim = 100, semilla = 123)
  a <- do.call(simular_escenario_mc, args)
  b <- do.call(simular_escenario_mc, args)
  expect_equal(a$prob_acabar, b$prob_acabar)
  expect_equal(a$tiempo_total_p90_s, b$tiempo_total_p90_s)
})

test_that("SC por frecuencia: tasa 0 no genera neutralizaciones ni penalización", {
  res <- simular_escenario_mc(
    n_paradas = 1, vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    sc_tasa_por_vuelta = 0, tiempo_vuelta_base_s = 90,
    n_sim = 50, semilla = 1
  )
  expect_equal(res$sc_eventos_esperados, 0)
  expect_equal(res$sc_vueltas_esperadas, 0)
  expect_equal(res$tiempo_total_mediana_s, 60 * 90 + 25)
})

test_that("SC por frecuencia: más tasa = más eventos y más vueltas de SC", {
  baja <- simular_escenario_mc(
    n_paradas = 1, vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0.05,
    sc_tasa_por_vuelta = 0.002, n_sim = 300, semilla = 7
  )
  alta <- simular_escenario_mc(
    n_paradas = 1, vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0.05,
    sc_tasa_por_vuelta = 0.05, n_sim = 300, semilla = 7
  )
  expect_gt(alta$sc_eventos_esperados, baja$sc_eventos_esperados)
  expect_gt(alta$sc_vueltas_esperadas, baja$sc_vueltas_esperadas)
  # 60 vueltas * 0.05 = 3 eventos esperados
  expect_true(abs(alta$sc_eventos_esperados - 3) < 0.6)
})

test_that("parar bajo SC pierde menos tiempo (ventana de parada)", {
  # Tasa 1 = SC activo todas las vueltas (un inicio por vuelta): todas
  # las paradas deberían cobrarse a la pérdida bajo SC, no a la normal.
  res <- simular_escenario_mc(
    n_paradas = 2, vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    perdida_parada_s = 40, perdida_parada_sc_s = 10,
    sc_tasa_por_vuelta = 1, sc_duracion_media_vueltas = 3,
    sc_penalizacion_s_por_vuelta = 0, tiempo_vuelta_base_s = 90,
    n_sim = 20, semilla = 3
  )
  expect_equal(res$tiempo_total_mediana_s, 60 * 90 + 2 * 10)
})

test_that("conversión tasa <-> probabilidad de carrera es consistente", {
  tasa <- tasa_desde_prob_carrera(0.45, 60)
  expect_true(abs(prob_al_menos_un_sc(tasa, 60) - 0.45) < 1e-9)
  expect_gt(prob_al_menos_un_sc(0.01, 60), 0.4)   # ~45% en 60 vueltas
  expect_lt(prob_al_menos_un_sc(0.01, 60), 0.5)
})

test_that("plan personalizado en la simulación: paradas y cargas propias", {
  # Parada tardía única con tanque chico: el segundo stint no llega.
  res <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    paradas = 50, repostajes_l = 100, sc_tasa_por_vuelta = 0,
    tiempo_vuelta_base_s = 90, n_sim = 20, semilla = 5
  )
  expect_equal(res$n_paradas, 1)
  expect_equal(res$prob_acabar, 1)  # 50 vueltas * 1.75 = 87.5 < 100: llega a la parada
})

test_that("plan personalizado: carga manual insuficiente no acaba", {
  res <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    paradas = 30, repostajes_l = 2, sc_tasa_por_vuelta = 0,
    n_sim = 20, semilla = 5
  )
  expect_equal(res$prob_acabar, 0)
})

test_that("reserva de seguridad: acabar por debajo del margen cuenta como fallo", {
  sin_reserva <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 60,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    paradas = 30, reserva_l = 0, sc_tasa_por_vuelta = 0,
    n_sim = 10, semilla = 5
  )
  con_reserva <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 60,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    paradas = 30, reserva_l = 10, sc_tasa_por_vuelta = 0,
    n_sim = 10, semilla = 5
  )
  expect_equal(sin_reserva$prob_acabar, 1)   # quedan 7.5 l
  expect_equal(con_reserva$prob_acabar, 0)   # 7.5 < 10 de reserva
})

test_that("modo justo en la simulación: acaba en la reserva con consumo fijo", {
  res <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 2, consumo_sd_l_vuelta = 0,
    paradas = 30, modo_repostaje = "justo", reserva_l = 5,
    sc_tasa_por_vuelta = 0, n_sim = 20, semilla = 5
  )
  expect_equal(res$prob_acabar, 1)  # termina exactamente con 5 l
})

test_that("modo justo con desvío: la reserva no cubre toda la variabilidad", {
  res <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 2, consumo_sd_l_vuelta = 0.3,
    paradas = 30, modo_repostaje = "justo", reserva_l = 0,
    sc_tasa_por_vuelta = 0, n_sim = 400, semilla = 5
  )
  # Carga calculada con la media: ~la mitad de las simulaciones se queda
  # sin combustible antes de meta (justo a la reserva, sin colchón).
  expect_gt(res$prob_acabar, 0.2)
  expect_lt(res$prob_acabar, 0.8)
})

test_that("modelo de peso: exponente 0 aísla la degradación, >0 añade peso", {
  base_args <- list(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 2, consumo_sd_l_vuelta = 0,
    paradas = 30, sc_tasa_por_vuelta = 0, perdida_parada_s = 0,
    peso_auto_piloto_kg = 1200, tiempo_optimo_s = 90,
    degradacion_s_vuelta = 0.10, n_sim = 10, semilla = 5
  )
  sin_peso <- do.call(simular_escenario_mc, c(base_args, list(exponente_peso = 0)))
  # 60*90 + 0.1 * (suma de vueltas de stint - 1) = 5400 + 0.1*(435+435)
  expect_equal(sin_peso$tiempo_total_mediana_s, 5400 + 87)
  con_peso <- do.call(simular_escenario_mc, c(base_args, list(exponente_peso = 0.30)))
  expect_gt(con_peso$tiempo_total_mediana_s, sin_peso$tiempo_total_mediana_s)
})

test_that("modelo de peso sin peso del auto falla con mensaje claro", {
  expect_error(
    simular_escenario_mc(
      vueltas_totales = 60, capacidad_l = 100, consumo_medio_l_vuelta = 2,
      consumo_sd_l_vuelta = 0, tiempo_optimo_s = 90, n_sim = 5
    ),
    "peso del auto"
  )
})

test_that("buscador: recomienda parar cuando compensa frente a no parar", {
  rec <- buscar_estrategia_optima(
    vueltas_totales = 60, capacidad_l = 200, consumo_l_vuelta = 1,
    tiempo_optimo_s = 90, peso_auto_piloto_kg = 1200, exponente_peso = 0,
    degradacion_base_s_vuelta = 0.10, compuestos_disponibles = "medio",
    perdida_parada_s = 25, max_paradas = 3
  )
  expect_gt(nrow(rec), 0)
  expect_true(rec$n_paradas[1] >= 1)
  expect_true(all(diff(rec$total_s) >= 0))  # ordenado por tiempo total
})

test_that("buscador: el modo justo gana a tanque lleno con efecto del peso", {
  rec <- buscar_estrategia_optima(
    vueltas_totales = 60, capacidad_l = 100, consumo_l_vuelta = 2,
    tiempo_optimo_s = 90, peso_auto_piloto_kg = 1200, exponente_peso = 0.30,
    degradacion_base_s_vuelta = 0, compuestos_disponibles = "medio",
    perdida_parada_s = 25, max_paradas = 3
  )
  expect_equal(rec$modo_repostaje[1], "justo")
})

test_that("buscador: sin combustible suficiente descarta planes inviables", {
  rec <- buscar_estrategia_optima(
    vueltas_totales = 60, capacidad_l = 60, consumo_l_vuelta = 2,
    tiempo_optimo_s = 90, peso_auto_piloto_kg = 1200, exponente_peso = 0,
    degradacion_base_s_vuelta = 0, compuestos_disponibles = "medio",
    max_paradas = 1
  )
  # Con 0 paradas harían falta 120 l > 60 l: la mejor opción necesita parada.
  expect_true(rec$n_paradas[1] >= 1)
  expect_true(all(rec$combustible_minimo_l >= 0))
})

test_that("deltas entre compuestos: el medio es la referencia (offset 0)", {
  predef <- compuestos_predefinidos(delta_blando_medio_s = 0.2,
                                    delta_blando_duro_s = 1.3)
  expect_equal(predef$offset_s, c(-0.2, 0, 1.1))
  plan <- compuestos_para_plan("blando", 0.1, delta_blando_medio_s = 0.2,
                               delta_blando_duro_s = 1.3)
  expect_equal(plan$offset_s, -0.2)
  expect_equal(plan$degradacion_s_vuelta, 0.14)  # factor blando 1.4 * 0.1
})

test_that("buscador: un delta blando-duro grande penaliza al duro", {
  comun <- list(
    vueltas_totales = 60, capacidad_l = 200, consumo_l_vuelta = 1,
    tiempo_optimo_s = 90, peso_auto_piloto_kg = 1200, exponente_peso = 0,
    degradacion_base_s_vuelta = 0, compuestos_disponibles = "duro",
    perdida_parada_s = 25, max_paradas = 2, top_n = 1
  )
  cerca <- do.call(buscar_estrategia_optima,
                   c(comun, list(delta_blando_medio_s = 0.4,
                                 delta_blando_duro_s = 0.9)))
  lejos <- do.call(buscar_estrategia_optima,
                   c(comun, list(delta_blando_medio_s = 0.4,
                                 delta_blando_duro_s = 2.5)))
  expect_lt(cerca$total_s[1], lejos$total_s[1])
})

test_that("la simulación no altera el RNG global", {
  set.seed(99)
  esperado <- stats::runif(1)
  set.seed(99)
  simular_escenario_mc(vueltas_totales = 20, capacidad_l = 100,
                       consumo_medio_l_vuelta = 1, consumo_sd_l_vuelta = 0.1,
                       n_sim = 5, semilla = 7)
  expect_equal(stats::runif(1), esperado)
})

test_that("los tiempos se resumen solo sobre las simulaciones que acaban", {
  res <- simular_escenario_mc(vueltas_totales = 60, capacidad_l = 40,
                              consumo_medio_l_vuelta = 1.75,
                              consumo_sd_l_vuelta = 0, n_paradas = 1,
                              n_sim = 20, semilla = 1)
  expect_lt(res$prob_acabar, 0.05)
  expect_true(is.na(res$tiempo_total_mediana_s))
})

test_that("devuelve muestras y un IC coherente cuando se pide", {
  det <- simular_escenario_mc(vueltas_totales = 60, capacidad_l = 100,
                              consumo_medio_l_vuelta = 1.75,
                              consumo_sd_l_vuelta = 0.09, n_paradas = 1,
                              n_sim = 50, semilla = 3, devolver_muestras = TRUE)
  expect_type(det, "list")
  expect_equal(nrow(det$muestras), 50)
  expect_true(det$resumen$prob_acabar_ic_inf <= det$resumen$prob_acabar)
  expect_true(det$resumen$prob_acabar <= det$resumen$prob_acabar_ic_sup)
})

test_that("el buscador devuelve una tabla vacía con las columnas correctas", {
  # Con 1 vuelta no hay ninguna parada válida y el tanque no llega.
  rec <- buscar_estrategia_optima(vueltas_totales = 1, capacidad_l = 1,
                                  consumo_l_vuelta = 10, compuestos_disponibles = "medio",
                                  max_paradas = 2)
  expect_equal(nrow(rec), 0)
  expect_true(all(c("n_paradas", "total_s") %in% names(rec)))
})

test_that("tiempo extra por parada se suma en la simulación", {
  res <- simular_escenario_mc(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.75, consumo_sd_l_vuelta = 0,
    paradas = c(20, 40), perdida_parada_s = 25, tiempo_extra_parada_s = 7,
    sc_tasa_por_vuelta = 0, tiempo_vuelta_base_s = 90,
    n_sim = 10, semilla = 5
  )
  expect_equal(res$tiempo_total_mediana_s, 60 * 90 + 2 * (25 + 7))
})

test_that("buscador evalúa combinaciones asimétricas y mixtas de compuestos", {
  rec <- buscar_estrategia_optima(
    vueltas_totales = 40, capacidad_l = 200, consumo_l_vuelta = 1,
    tiempo_optimo_s = 90, peso_auto_piloto_kg = 1200, exponente_peso = 0,
    degradacion_base_s_vuelta = 0.08,
    compuestos_disponibles = c("blando", "medio", "duro"),
    cliff_blando_vueltas = 18, cliff_medio_vueltas = 25, cliff_duro_vueltas = 40,
    perdida_parada_s = 20, max_paradas = 1, top_n = 10
  )
  expect_true(any(grepl("blando → medio|medio → blando|blando → duro", rec$compuestos)))
})

test_that("constructores S3 de dominio y presets validan y funcionan en MC", {
  coche <- especificacion_coche(capacidad_l = 100, consumo_l_vuelta = 1.75,
                                consumo_sd_l_vuelta = 0.05)
  sc <- especificacion_sc(tasa_por_vuelta = 0.01, factor_degradacion = 0.2)
  circ <- especificacion_circuito(perdida_parada_s = 25)
  expect_s3_class(coche, "coche_spec")
  expect_s3_class(sc, "sc_spec")
  expect_s3_class(circ, "circuito_spec")
  res <- simular_escenario_mc(
    n_paradas = 1, vueltas_totales = 60,
    capacidad_l = 1, consumo_medio_l_vuelta = 1, consumo_sd_l_vuelta = 0,
    coche_spec = coche, sc_spec = sc, n_sim = 50, semilla = 7
  )
  expect_gt(res$prob_acabar, 0.9)
  expect_true(all(c("gt3", "tcr", "monoplaza", "simracing") %in% names(presets_categoria())))
})
