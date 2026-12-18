# Duelo con el coche de delante y solver de ritmo necesario.

args_duelo <- function(...) {
  args <- list(
    vueltas_totales = 60, capacidad_l = 100,
    consumo_medio_l_vuelta = 1.8, consumo_sd_l_vuelta = 0,
    paradas = 30, modo_repostaje = "lleno",
    peso_auto_piloto_kg = 1200, tiempo_optimo_s = 95,
    degradacion_s_vuelta = 0.06,
    rival = list(gap_inicial_s = 1, ritmo_s = 100, desvio_s = 0, n_paradas = 1)
  )
  extra <- list(...)
  for (nm in names(extra)) args[[nm]] <- extra[[nm]]
  args
}

test_that("prob_pase crece con el delta y escala con la dificultad de pista", {
  expect_lt(prob_pase(-0.2), prob_pase(0.4))
  expect_lt(prob_pase(0.4), prob_pase(1.0))
  expect_equal(prob_pase(0.4, delta_umbral_s = 0.4, escala_s = 0.15,
                         dificultad_pista = 0.7), 0.5 * 0.7)
  p <- prob_pase(c(-10, 0, 10))
  expect_true(all(p >= 0 & p <= 1))
  expect_lt(prob_pase(0.5, dificultad_pista = 0.3),
            prob_pase(0.5, dificultad_pista = 1))
})

test_that("con ventaja clara se adelanta casi siempre", {
  res <- do.call(simular_duelo, args_duelo(n_sim = 100, semilla = 1))
  expect_gt(res$prob_objetivo, 0.8)
  expect_gt(res$posiciones_ganadas_media, 0.8)
  expect_true(res$prob_objetivo_ic_inf <= res$prob_objetivo)
  expect_true(res$prob_objetivo <= res$prob_objetivo_ic_sup)
})

test_that("sin ventaja de ritmo no se adelanta", {
  res <- do.call(simular_duelo, args_duelo(
    rival = list(gap_inicial_s = 1, ritmo_s = 90, desvio_s = 0, n_paradas = 1),
    n_sim = 100, semilla = 1
  ))
  expect_lt(res$prob_objetivo, 0.1)
  expect_gt(res$gap_final_mediano_s, 0)
})

test_that("el duelo es reproducible y no altera el RNG global", {
  set.seed(99)
  esperado <- stats::runif(1)
  set.seed(99)
  do.call(simular_duelo, args_duelo(n_sim = 10, semilla = 7))
  expect_equal(stats::runif(1), esperado)

  a <- do.call(simular_duelo, args_duelo(n_sim = 50, semilla = 123))
  b <- do.call(simular_duelo, args_duelo(n_sim = 50, semilla = 123))
  expect_equal(a$prob_objetivo, b$prob_objetivo)
})

test_that("más rivales delante nunca es más fácil", {
  uno <- do.call(simular_duelo, args_duelo(
    rival = list(gap_inicial_s = 1, ritmo_s = 97, desvio_s = 0.2, n_paradas = 1),
    n_rivales = 1, n_sim = 200, semilla = 5
  ))
  tres <- do.call(simular_duelo, args_duelo(
    rival = list(gap_inicial_s = 1, ritmo_s = 97, desvio_s = 0.2, n_paradas = 1),
    n_rivales = 3, n_sim = 200, semilla = 5
  ))
  expect_lte(tres$prob_objetivo, uno$prob_objetivo + 0.05)
})

test_that("devuelve muestras y trayectoria del gap cuando se pide", {
  det <- do.call(simular_duelo, args_duelo(n_sim = 40, semilla = 2,
                                           devolver_muestras = TRUE))
  expect_type(det, "list")
  expect_equal(nrow(det$muestras), 40)
  expect_equal(nrow(det$trayectoria), 60)
  expect_true(all(c("mediana", "p10", "p90") %in% names(det$trayectoria)))
})

test_that("bajo SC no se adelanta en pista y el pelotón se agrupa", {
  rival_rapido <- list(gap_inicial_s = 1, ritmo_s = 90, desvio_s = 0, n_paradas = 1)
  con_sc <- do.call(simular_duelo, args_duelo(
    rival = rival_rapido, sc_tasa_por_vuelta = 1,
    sc_duracion_media_vueltas = 5, n_sim = 50, semilla = 1
  ))
  sin_sc <- do.call(simular_duelo, args_duelo(
    rival = rival_rapido, n_sim = 50, semilla = 1
  ))
  expect_equal(con_sc$prob_pasar_en_pista, 0)
  expect_gt(con_sc$sc_vueltas_esperadas, 0)
  # Bajo SC el gap se comprime: el rival rápido no se escapa.
  expect_lt(con_sc$gap_final_mediano_s, sin_sc$gap_final_mediano_s)
})

args_duelo_medio <- function(...) {
  args_duelo(rival = list(gap_inicial_s = 1, ritmo_s = 97, desvio_s = 0,
                          n_paradas = 1), ...)
}

test_that("delta_necesario: k = 0 no pide ritmo y k > 0 devuelve un delta coherente", {
  cero <- delta_necesario(objetivo_prob = 0.8, posicion_inicial = 5,
                          posicion_objetivo = 5)
  expect_equal(cero$extra_s, 0)
  expect_equal(cero$prob_alcanzada, 1)
  expect_equal(cero$k_posiciones, 0L)

  res <- do.call(delta_necesario, c(
    args_duelo_medio(),
    list(objetivo_prob = 0.6, posicion_inicial = 3, posicion_objetivo = 1,
         n_sim = 60, n_sim_verificacion = 100, max_extra_s = 2,
         tolerancia_s = 0.05, semilla = 1)
  ))
  expect_equal(res$k_posiciones, 2L)
  expect_true(is.na(res$extra_s) || res$extra_s >= 0)
  if (!is.na(res$extra_s)) {
    expect_gte(res$prob_alcanzada, 0.45)  # margen por error de simulación
    expect_gte(res$extra_s, 0)
  }
})

test_that("sin coche fantasma: con pista imposible de pasar, no se atraviesa al rival", {
  res <- do.call(simular_duelo, args_duelo(
    paradas = integer(0),
    rival = list(gap_inicial_s = 1, ritmo_s = 98, desvio_s = 0,
                 desvio_vuelta_s = 0, n_paradas = 0),
    dificultad_pista = 1e-6, coste_aire_sucio_s = 0.2,
    n_sim = 30, semilla = 1
  ))
  expect_lt(res$prob_objetivo, 0.05)
  expect_gt(res$vueltas_detras_mediana, 10)
})

test_that("posiciones bidireccionales: parar después de pasar devuelve la posición al rival", {
  # Pasamos en pista pronto (vuelta ~4-8), paramos en v.40 mientras el rival no para (0 paradas)
  res <- do.call(simular_duelo, args_duelo(
    vueltas_totales = 50,
    paradas = 40,
    perdida_parada_s = 30,
    tiempo_optimo_s = 94,
    degradacion_s_vuelta = 0,
    rival = list(gap_inicial_s = 0.5, ritmo_s = 95.2, desvio_s = 0,
                 desvio_vuelta_s = 0, n_paradas = 0),
    dificultad_pista = 1, delta_umbral_s = 0.2, coste_aire_sucio_s = 0,
    n_sim = 40, semilla = 1
  ))
  # En 50 vueltas con +30s de parada vs rival sin parar, no recuperamos los 30s en 10 vueltas
  expect_lt(res$prob_objetivo, 0.2)
})
