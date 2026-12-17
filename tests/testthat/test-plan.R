test_that("construir_plan arma un plan válido y resume sus stints", {
  plan <- construir_plan(60, capacidad_l = 100, consumo_l_vuelta = 1.75,
                         paradas = 30, modo_repostaje = "lleno")
  expect_true(plan$valido)
  expect_true(plan$detalle$resumen$factible)
  expect_equal(plan$paradas, 30L)
  expect_equal(length(plan$compuestos$nombre), 2)
  expect_equal(plan$nombres_compuestos, c("medio", "medio"))
  expect_type(clave_plan(plan), "character")
})

test_that("construir_plan devuelve inválido (sin error) ante paradas imposibles", {
  plan <- construir_plan(60, capacidad_l = 100, consumo_l_vuelta = 1.75,
                         paradas = c(40, 20))
  expect_false(plan$valido)
  expect_match(plan$mensaje, "crecientes")
})

test_that("construir_plan acepta compuestos por stint y los valida", {
  plan <- construir_plan(60, capacidad_l = 100, consumo_l_vuelta = 2,
                         paradas = c(20, 40), compuestos_nombres = c("blando", "medio", "duro"),
                         degradacion_s_vuelta = 0.1)
  expect_true(plan$valido)
  expect_equal(plan$compuestos$nombre, c("blando", "medio", "duro"))
  expect_equal(plan$compuestos$degradacion_s_vuelta, c(0.14, 0.1, 0.065))
})

test_that("clave_plan cambia si cambia cualquier parte del plan", {
  a <- construir_plan(60, 100, 1.75, paradas = 30)
  b <- construir_plan(60, 100, 1.75, paradas = 30, modo_repostaje = "justo")
  expect_false(identical(clave_plan(a), clave_plan(b)))
})
