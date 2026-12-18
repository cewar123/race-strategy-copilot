test_that("regresión con datos faltantes: solo tiempos de vuelta (sin sensores)", {
  set.seed(1)
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:30,
    tiempo_vuelta_s = 90 + 0.10 * (1:30) + stats::rnorm(30, 0, 0.2),
    stringsAsFactors = FALSE
  )
  ajuste <- ajustar_degradacion(normalizar_vueltas(df))
  expect_false(is.null(ajuste$modelo))
  expect_equal(ajuste$predictoras, "vueltas_stint")
  expect_true(abs(ajuste$coef_degradacion_s_vuelta - 0.10) < 0.02)
})

test_that("regresión con muy pocos datos devuelve mensaje, no error", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:3,
    tiempo_vuelta_s = c(90, 91, 92), stringsAsFactors = FALSE
  )
  ajuste <- ajustar_degradacion(normalizar_vueltas(df))
  expect_null(ajuste$modelo)
  expect_match(ajuste$mensaje, "insuficientes")
  expect_true(is.na(vuelta_caida_rendimiento(ajuste)))
})

test_that("las vueltas bajo SC/VSC se excluyen de la regresión", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:6,
    tiempo_vuelta_s = 90, flag = c("green", "SC", "VSC", "green", NA, "red"),
    stringsAsFactors = FALSE
  )
  out <- preparar_datos_neumaticos(normalizar_vueltas(df))
  expect_equal(out$vuelta, c(1, 4, 5))
})

test_that("un vocabulario de flag desconocido no borra todas las vueltas", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:4,
    tiempo_vuelta_s = 90, flag = c("1", "2", "1", "2"),
    stringsAsFactors = FALSE
  )
  out <- preparar_datos_neumaticos(normalizar_vueltas(df))
  expect_equal(nrow(out), 4)
})

test_that("resumen_por_coche compara coches y ordena por mejor vuelta", {
  df <- data.frame(
    carrera_id = rep("c1", 8), coche = rep(c("03", "21"), each = 4),
    piloto = rep(c("ana", "luis"), each = 4),
    vuelta = rep(1:4, 2), tiempo_vuelta_s = c(90, 91, 92, 93, 92, 94, 93, 95),
    stringsAsFactors = FALSE
  )
  r <- resumen_por_coche(normalizar_vueltas(df))
  expect_equal(nrow(r), 2)
  expect_equal(r$coche, c("03", "21"))
  expect_equal(r$pilotos, c("ana", "luis"))
  expect_equal(r$delta_mejor_s, c(0, 2))
  expect_true(all(r$dentro_1s >= 0 & r$dentro_1s <= 1))
})

test_that("resumen_consistencia calcula mejor, mediana y % dentro de +1 s", {
  df <- data.frame(carrera_id = "c1", coche = "07", vuelta = 1:5,
                   tiempo_vuelta_s = c(90, 90.5, 91, 93, 95), stringsAsFactors = FALSE)
  r <- resumen_consistencia(normalizar_vueltas(df))
  expect_equal(r$mejor_s, 90)
  expect_equal(r$mediana_s, 91)
  expect_equal(r$dentro_1s, 3 / 5)
})

test_that("resumen_stints numera stints y compara contra la mejor global", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:6,
    tiempo_vuelta_s = c(90, 91, 92, 95, 96, 97),
    tipo_neumatico = c("blando", "blando", "blando", "medio", "medio", "medio"),
    stringsAsFactors = FALSE
  )
  r <- resumen_stints(normalizar_vueltas(df))
  expect_equal(r$stint, 1:2)
  expect_equal(r$vueltas, c(3L, 3L))
  expect_equal(r$compuesto, c("blando", "medio"))
  expect_equal(r$delta_mejor_s, c(0, 5))
})

test_that("resumen_stints no parte el stint por una vuelta de SC en medio", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:5,
    tiempo_vuelta_s = c(90, 80, 91, 92, 93),
    flag = c("green", "SC", "green", "green", "green"),
    stringsAsFactors = FALSE
  )
  r <- resumen_stints(normalizar_vueltas(df))
  expect_equal(nrow(r), 1)
  expect_equal(r$vueltas, 4L)  # la vuelta de SC no entra en la media
})

test_that("vuelta_caida_rendimiento encuentra la caída de +1 s", {
  set.seed(2)
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:40,
    tiempo_vuelta_s = 90 + 0.10 * (1:40) + stats::rnorm(40, 0, 0.05),
    stringsAsFactors = FALSE
  )
  ajuste <- ajustar_degradacion(normalizar_vueltas(df))
  vuelta <- vuelta_caida_rendimiento(ajuste, umbral_s = 1)
  expect_true(vuelta >= 11 && vuelta <= 13)  # 0.10 s/vuelta -> ~vuelta 11
  curva <- predecir_curva_degradacion(ajuste, 1:5)
  expect_equal(curva$vueltas_stint, 1:5)
  expect_false(any(is.na(curva$tiempo_predicho_s)))
})

test_that("descuento de peso evita colinealidad exacta con combustible_l", {
  set.seed(3)
  vs <- 1:25
  comb <- 100 - (vs - 1) * 2
  t_vuelta <- tiempo_vuelta_modelo(
    combustible_l = comb, vueltas_stint = vs, peso_auto_piloto_kg = 1200,
    tiempo_optimo_s = 90, degradacion_s_vuelta = 0.08
  ) + stats::rnorm(25, 0, 0.02)
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = vs,
    tiempo_vuelta_s = t_vuelta, combustible_l = comb, stringsAsFactors = FALSE
  )
  aj <- ajustar_degradacion(normalizar_vueltas(df))
  expect_true(aj$combustible_corregido)
  expect_equal(aj$coef_degradacion_s_vuelta, 0.08, tolerance = 0.015)
})

test_that("ajustar_degradacion_por_compuesto separa pendientes por compuesto", {
  set.seed(4)
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:30,
    tipo_neumatico = rep(c("blando", "duro"), each = 15),
    tiempo_vuelta_s = c(90 + 0.12 * (0:14), 91 + 0.03 * (0:14)) + stats::rnorm(30, 0, 0.03),
    stringsAsFactors = FALSE
  )
  norm <- normalizar_vueltas(df)
  aj <- ajustar_degradacion(norm)
  expect_true("tipo_neumatico" %in% aj$predictoras)
  pc <- aj$por_compuesto
  expect_equal(nrow(pc), 2)
  expect_lt(pc$degradacion_s_vuelta[pc$compuesto == "duro"],
            pc$degradacion_s_vuelta[pc$compuesto == "blando"])
})
