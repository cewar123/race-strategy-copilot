test_that("la sesión se guarda y se relee validando la versión", {
  skip_if(is.null(RAIZ) || !file.exists(file.path(RAIZ, "app", "helpers.R")),
          "app/helpers.R no disponible fuera del árbol fuente")
  source(file.path(RAIZ, "app", "helpers.R"), local = TRUE)
  fake_input <- list(capacidad_l = 80, consumo_manual = 2,
                     compuestos_disponibles = "medio", n_sim_mc = "500")
  plan <- construir_plan(60, 100, 1.75, paradas = 30)

  s <- sesion_actual(fake_input, plan)
  expect_equal(s$version, 1L)
  expect_equal(s$campos$capacidad_l, 80)
  expect_equal(s$plan$n_paradas, 1L)
  expect_equal(s$plan$paradas, 30L)
  expect_equal(s$plan$compuestos, c("medio", "medio"))

  ruta <- tempfile(fileext = ".rds")
  on.exit(unlink(ruta), add = TRUE)
  saveRDS(s, ruta)
  s2 <- leer_sesion(ruta)
  expect_equal(s2$campos$consumo_manual, 2)

  saveRDS(list(version = 99, campos = list()), ruta)
  expect_error(leer_sesion(ruta), "inválido")

  expect_error(leer_sesion(tempfile()), "No se pudo leer")
})
