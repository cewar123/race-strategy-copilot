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

test_that("el CSV demo de resistencia carga con 4 stints y 2 pilotos", {
  ruta <- file.path(RAIZ, "data", "demo", "datos_demo_resistencia.csv")
  skip_if_not(file.exists(ruta), "falta el CSV demo (generarlo con el script)")
  laps <- cargar_vueltas_csv(ruta)
  expect_equal(nrow(laps), 120)
  expect_equal(max(laps$vueltas_stint), 30)
  expect_equal(length(unique(laps$piloto)), 2)
  expect_equal(length(unique(laps$tipo_neumatico)), 3)
})

test_that("el CSV demo de duelo carga con 2 coches", {
  ruta <- file.path(RAIZ, "data", "demo", "datos_demo_duelo.csv")
  skip_if_not(file.exists(ruta), "falta el CSV demo (generarlo con el script)")
  laps <- cargar_vueltas_csv(ruta)
  expect_equal(nrow(laps), 120)
  expect_equal(sort(unique(laps$coche)), c("03", "21"))
  expect_equal(length(unique(laps$piloto)), 2)
})

test_that("CSV con encabezados en inglés, ';' y milisegundos se normaliza", {
  ruta <- tempfile(fileext = ".csv")
  on.exit(unlink(ruta), add = TRUE)
  writeLines(c(
    "race;car;driver;lap;lap_time;fuel;track_flag",
    "c1;07;Ana;1;90500;60;green",
    "c1;07;Ana;2;91000;58,25;green"
  ), ruta, useBytes = TRUE)
  laps <- cargar_vueltas_csv(ruta)
  expect_equal(laps$vuelta, 1:2)
  expect_equal(laps$tiempo_vuelta_s, c(90.5, 91))
  expect_equal(laps$combustible_l, c(60, 58.25))
  expect_equal(laps$piloto, c("Ana", "Ana"))
})

test_handle <- function(...) {
  df <- data.frame(carrera_id = "c1", coche = "07", vuelta = 1:3,
                   tiempo_vuelta_s = c(90, 91, 92), stringsAsFactors = FALSE, ...)
  df
}

test_that("normalizar_vueltas rechaza datos imposibles con mensaje claro", {
  mala_vuelta <- test_handle(); mala_vuelta$vuelta <- c(-1, 2, 3)
  expect_error(normalizar_vueltas(mala_vuelta), "número < 1")
  mal_tiempo <- test_handle(); mal_tiempo$tiempo_vuelta_s <- c(90, 0, 92)
  expect_error(normalizar_vueltas(mal_tiempo), "tiempos de vuelta <= 0")
  duplicada <- test_handle(); duplicada$vuelta <- c(1, 1, 2)
  expect_error(normalizar_vueltas(duplicada), "duplicadas")
})

test_that("un repostaje también abre un stint nuevo", {
  df <- test_handle(combustible_l = c(60, 58, 60), tiempo_acumulado_s = c(90, 181, 273))
  out <- normalizar_vueltas(df)
  expect_equal(out$vueltas_stint, c(1L, 2L, 1L))
})

test_that("es_vuelta_verde excluye SC/VSC y respeta NA o vocabulario desconocido", {
  expect_equal(es_vuelta_verde(c("green", "SC", "VSC", NA, "1")),
               c(TRUE, FALSE, FALSE, TRUE, TRUE))
})
