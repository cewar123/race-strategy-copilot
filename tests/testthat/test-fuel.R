test_that("escenarios_paradas: el plan equilibrado nunca deja el tanque negativo", {
  esc <- escenarios_paradas(vueltas_totales = 60, capacidad_l = 100,
                            consumo_l_vuelta = 1.75, perdida_parada_s = 25)
  expect_equal(esc$n_paradas, 1:3)
  for (i in seq_len(nrow(esc))) {
    if (esc$factible[i]) {
      expect_lte(esc$combustible_por_stint_max_l[i], 100)
    }
  }
  expect_true(all(esc$factible))  # 60 * 1.75 / 2 = 52.5 < 100 hasta con 1 parada
})

test_that("escenarios_paradas marca inviable un tanque chico", {
  esc <- escenarios_paradas(60, capacidad_l = 40, consumo_l_vuelta = 1.75)
  expect_false(esc$factible[esc$n_paradas == 1])
  expect_true(esc$factible[esc$n_paradas == 3])
})

test_that("combustible_restante_por_vuelta reposta en las paradas", {
  tray <- combustible_restante_por_vuelta(60, 100, 1.75, paradas = c(20, 40))
  expect_equal(nrow(tray), 61)
  expect_equal(tray$combustible_l[tray$vuelta == 21], 100)
  expect_gt(min(tray$combustible_l), 0)
})

test_that("estimar_consumo_l_vuelta ignora los repostajes", {
  skip_if(is.null(RAIZ), "fuera del árbol fuente")
  ruta <- file.path(RAIZ, "data", "demo", "datos_sinteticos.csv")
  skip_if_not(file.exists(ruta), "falta el CSV demo")
  laps <- cargar_vueltas_csv(ruta)
  estimado <- estimar_consumo_l_vuelta(laps)
  expect_true(abs(estimado - 1.75) < 0.05)
})

test_that("estimar_consumo_l_vuelta devuelve NA sin columna de combustible", {
  df <- data.frame(carrera_id = "c1", coche = "07", vuelta = 1:3,
                   tiempo_vuelta_s = c(90, 91, 92), stringsAsFactors = FALSE)
  expect_true(is.na(estimar_consumo_l_vuelta(normalizar_vueltas(df))))
})

test_that("plan personalizado: repostaje manual insuficiente se marca inviable", {
  plan <- resumir_plan(60, 100, 1.75, paradas = 50, repostajes_l = 4)
  expect_false(plan$resumen$factible)
  expect_lt(plan$resumen$combustible_minimo_l, 0)
  expect_equal(plan$segmentos$vueltas, c(50, 10))
})

test_that("plan personalizado: tanque lleno y extra por parada", {
  plan <- resumir_plan(60, 100, 1.75, paradas = c(20, 40),
                       perdida_parada_s = 25, tiempo_extra_parada_s = 5)
  expect_true(plan$resumen$factible)
  expect_equal(plan$resumen$tiempo_perdido_paradas_s, 2 * 30)
  expect_equal(plan$resumen$escenario, "Personalizado")
})

test_that("plan personalizado: la reserva vuelve inviable un plan justo", {
  plan <- resumir_plan(60, 60, 1.75, paradas = 30, reserva_l = 10)
  # Stint de 30 vueltas consume 52.5 l: queda 7.5 l < reserva de 10 l.
  expect_false(plan$resumen$factible)
  expect_equal(plan$resumen$combustible_minimo_l, 7.5)
})

test_that("modo justo: se carga solo lo del siguiente stint y se acaba en la reserva", {
  plan <- resumir_plan(60, 100, 2, paradas = 30, reserva_l = 5,
                       modo_repostaje = "justo")
  # Llega a boxes con 100-60=40 l; objetivo 60+5=65 -> carga 25 l.
  expect_equal(plan$repostajes_l, 25)
  expect_equal(plan$resumen$combustible_minimo_l, 5)
  expect_true(plan$resumen$factible)
  expect_false(plan$resumen$excede_capacidad)
})

test_that("modo lleno: la carga efectiva devuelve el tanque a capacidad", {
  plan <- resumir_plan(60, 100, 2, paradas = 30, modo_repostaje = "lleno")
  expect_equal(plan$repostajes_l, 60)
  expect_equal(plan$resumen$combustible_minimo_l, 40)
})

test_that("tiempo total del plan: justo baja el tiempo frente a tanque lleno", {
  comun <- list(vueltas_totales = 60, capacidad_l = 100, consumo_l_vuelta = 2,
                paradas = 30, reserva_l = 5, tiempo_optimo_s = 90,
                peso_auto_piloto_kg = 1200, densidad_gasolina_kg_l = 0.74,
                exponente_peso = 0.30, degradacion_s_vuelta = 0.07)
  lleno <- do.call(tiempo_total_plan, c(comun, list(modo_repostaje = "lleno")))
  justo <- do.call(tiempo_total_plan, c(comun, list(modo_repostaje = "justo")))
  expect_lt(justo$total_s, lleno$total_s)
  # Tras la parada, el stint justo va con menos gasolina: vuelta 31 más rápida.
  expect_lt(justo$por_vuelta$tiempo_vuelta_s[justo$por_vuelta$vuelta == 31],
            lleno$por_vuelta$tiempo_vuelta_s[lleno$por_vuelta$vuelta == 31])
})

test_that("tiempo total del plan: más paradas bajan la degradación acumulada", {
  args <- list(vueltas_totales = 60, capacidad_l = 100, consumo_l_vuelta = 1,
               tiempo_optimo_s = 90, peso_auto_piloto_kg = 1200,
               exponente_peso = 0, degradacion_s_vuelta = 0.10,
               perdida_parada_s = 0)
  una <- do.call(tiempo_total_plan, c(args, list(paradas = 30)))
  dos <- do.call(tiempo_total_plan, c(args, list(paradas = c(20, 40))))
  expect_lt(dos$tiempo_vueltas_s, una$tiempo_vueltas_s)
})

test_that("la masa de referencia es fija: el margen no altera el tiempo modelado", {
  # Tanque vacío = referencia: el tiempo es el de referencia, sin depender
  # de la reserva configurada.
  expect_equal(tiempo_vuelta_modelo(0, 5, 1200, tiempo_optimo_s = 90,
                                    exponente_peso = 0.3), 90)
  expect_gt(tiempo_vuelta_modelo(50, 1, 1200, tiempo_optimo_s = 90,
                                exponente_peso = 0.3), 90)
})

test_that("combustible negativo no hace el coche más ligero que en vacío", {
  en_vacio <- tiempo_vuelta_modelo(-50, 10, 1200, tiempo_optimo_s = 90,
                                   degradacion_s_vuelta = 0.1)
  cero <- tiempo_vuelta_modelo(0, 10, 1200, tiempo_optimo_s = 90,
                               degradacion_s_vuelta = 0.1)
  expect_equal(en_vacio, cero)
})

test_that("cliff de neumático: salto y pendiente extra tras la vuelta de caída", {
  t <- tiempo_vuelta_modelo(
    combustible_l = 0, vueltas_stint = c(17, 18, 19, 20),
    peso_auto_piloto_kg = 1200, exponente_peso = 0, tiempo_optimo_s = 90,
    vuelta_cliff = 18, salto_cliff_s = 1, degradacion_cliff_s_vuelta = 0.3
  )
  expect_equal(t, c(90, 90, 91.3, 91.6))
})

test_that("plan personalizado: paradas inválidas fallan con mensaje claro", {
  expect_error(resumir_plan(60, 100, 1.75, paradas = c(40, 20)), "crecientes")
  expect_error(resumir_plan(60, 100, 1.75, paradas = 60), "crecientes")
  expect_error(resumir_plan(60, 100, 1.75, paradas = 20, repostajes_l = c(1, 2)),
               "por parada")
})

test_that("paradas_equilibradas nunca sale fuera de la carrera", {
  # Regresión: con carreras cortas devolvía 0 y `vueltas_totales`.
  expect_equal(paradas_equilibradas(2, 6), 1L)
  expect_equal(paradas_equilibradas(5, 4), 1:4)
  expect_equal(paradas_equilibradas(60, 0), integer(0))
  expect_equal(paradas_equilibradas(1, 3), integer(0))
  p <- paradas_equilibradas(60, 6)
  expect_length(p, 6)
  expect_true(all(p >= 1 & p <= 59))
  esc <- escenarios_paradas(2, capacidad_l = 100, consumo_l_vuelta = 1)
  expect_false(any(grepl("(^|, )0(,|$)", esc$paradas_en_vuelta)))
})

test_handle <- function(...) {
  df <- data.frame(carrera_id = "c1", coche = "07", vuelta = 1:6,
                   tiempo_vuelta_s = 90, stringsAsFactors = FALSE, ...)
  normalizar_vueltas(df)
}

test_that("vueltas_por_stint reinicia el contador tras cada parada", {
  expect_equal(vueltas_por_stint(6, c(2, 4)), c(1, 2, 1, 2, 1, 2))
  expect_equal(vueltas_por_stint(5), 1:5)
  expect_equal(vueltas_por_stint(6, 3), c(1, 2, 3, 1, 2, 3))
})

test_that("combustible_inicial_l parcial funciona en trayectoria, resumen y escenarios", {
  tray <- niveles_combustible(20, capacidad_l = 100, consumo = 2,
                              paradas = 10, repostajes_l = 25,
                              combustible_inicial_l = 30)
  expect_equal(tray[1], 30)
  expect_equal(tray[11], 30 - 10 * 2 + 25)
  esc <- escenarios_paradas(20, capacidad_l = 100, consumo_l_vuelta = 2,
                            n_paradas = 1, combustible_inicial_l = 15)
  expect_false(esc$factible)
})

test_that("estimar_consumo_por_coche separa coches distintos", {
  df <- data.frame(
    carrera_id = "c1",
    coche = rep(c("03", "21"), each = 6),
    vuelta = rep(1:6, 2),
    tiempo_vuelta_s = 90,
    combustible_l = c(100 - 0:5 * 1.5, 100 - 0:5 * 2.5),
    stringsAsFactors = FALSE
  )
  res <- estimar_consumo_por_coche(normalizar_vueltas(df))
  expect_equal(res$consumo_mediana_l_vuelta[res$coche == "03"], 1.5)
  expect_equal(res$consumo_mediana_l_vuelta[res$coche == "21"], 2.5)
})
