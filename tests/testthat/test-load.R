test_that("normalizar_vueltas calcula tiempo_acumulado_s si falta la columna", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:3,
    tiempo_vuelta_s = c(90, 91, 92), stringsAsFactors = FALSE
  )
  out <- normalizar_vueltas(df)
  expect_equal(out$tiempo_acumulado_s, c(90, 181, 273))
  expect_equal(out$vueltas_stint, 1:3)
})

test_that("normalizar_vueltas falla sin columnas obligatorias", {
  df <- data.frame(coche = "07", vuelta = 1, stringsAsFactors = FALSE)
  expect_error(normalizar_vueltas(df), "columnas obligatorias")
})

test_that("agregar_vueltas_stint reinicia al cambiar de neumático", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:4,
    tiempo_vuelta_s = c(90, 91, 95, 96),
    tipo_neumatico = c("blando", "blando", "medio", "medio"),
    tiempo_acumulado_s = c(90, 181, 276, 372), stringsAsFactors = FALSE
  )
  out <- normalizar_vueltas(df)
  expect_equal(out$vueltas_stint, c(1L, 2L, 1L, 2L))
})

test_that("el CSV demo sintético carga y normaliza", {
  ruta <- file.path(RAIZ, "data", "demo", "datos_sinteticos.csv")
  skip_if_not(file.exists(ruta), "falta el CSV demo (generarlo con el script)")
  laps <- cargar_vueltas_csv(ruta)
  expect_equal(nrow(laps), 60)
  expect_false(any(is.na(laps$tiempo_acumulado_s)))
})
