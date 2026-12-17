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
