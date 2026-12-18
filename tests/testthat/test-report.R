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

test_that("preparar_datos_informe y generar_informe_html funcionan sin combustible_l y con plan", {
  df <- data.frame(
    carrera_id = "c1", coche = "07", vuelta = 1:30,
    tiempo_vuelta_s = 90 + 0.05 * (1:30), stringsAsFactors = FALSE
  )
  laps <- normalizar_vueltas(df)
  out_html <- tempfile(fileext = ".html")
  on.exit(unlink(out_html), add = TRUE)
  res_path <- generar_informe_html(
    laps,
    parametros = list(
      capacidad_l = 100,
      plan_modo_repostaje = "justo",
      plan_paradas = "15",
      plan_compuestos = "medio,duro"
    ),
    salida = out_html,
    duelo = list(
      rival_ritmo = 91.2, prob_objetivo = 0.65,
      prob_objetivo_ic_inf = 0.55, prob_objetivo_ic_sup = 0.74,
      vueltas_detras_mediana = 4, tiempo_perdido_medio_s = 1.8,
      gap_final_mediano_s = 0
    )
  )
  expect_true(file.exists(res_path))
  html_txt <- paste(readLines(res_path, warn = FALSE), collapse = "\n")
  expect_match(html_txt, "Personalizado")
  expect_match(html_txt, "Duelo y adelantamiento")
})
