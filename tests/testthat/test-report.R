test_that("formatear_tiempo redondea antes de descomponer (no existe '1:60')", {
  expect_equal(formatear_tiempo(119.6), "2:00")
  expect_equal(formatear_tiempo(59.7), "1:00")
  expect_equal(formatear_tiempo(90.4), "1:30")
  expect_equal(formatear_tiempo(c(90, NA, Inf)), c("1:30", "s/d", "s/d"))
})

test_that("resumen_carrera tolera acumulados NA y varias carreras", {
  df <- data.frame(
    carrera_id = c("c1", "c1", "c2"), coche = c("07", "07", "09"),
    vuelta = c(1L, 2L, 1L), tiempo_vuelta_s = c(90, 91, 95),
    tiempo_acumulado_s = c(90, NA, NA), flag = c("green", "SC", "green"),
    stringsAsFactors = FALSE
  )
  r <- resumen_carrera(normalizar_vueltas(df))
  expect_equal(r$n_carreras, 2)
  expect_equal(r$n_coches, 2)
  expect_equal(r$vueltas_sc, 1)
  expect_equal(unname(r$tiempo_total_s), c(181, 95))
})
