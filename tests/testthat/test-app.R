# Integración de la app completa sin navegador: arranca el servidor con la
# demo y fuerza los outputs principales de las tres vistas.
# Se salta si no están los paquetes de UI (en CI solo se instala testthat).
test_that("la app completa arranca y calcula con la demo", {
  skip_if(is.null(RAIZ) || !file.exists(file.path(RAIZ, "app", "app_server.R")),
          "app/ no disponible fuera del árbol fuente")
  for (paquete in c("shiny", "bslib", "plotly", "fontawesome")) {
    skip_if_not_installed(paquete)
  }
  raiz <- RAIZ
  RUTA_DEMOS <- rutas_demo(raiz)
  ETIQUETAS_DEMO <- etiquetas_demo
  RUTA_DEMO <- RUTA_DEMOS[["sprint"]]
  PRESETS_CATEGORIA <- presets_categoria()
  for (archivo in c("helpers.R", "mod_plan.R", "mod_estrategia.R",
                    "mod_carrera.R", "mod_neumaticos.R", "mod_comparador.R",
                    "mod_informe.R", "app_server.R")) {
    source(file.path(raiz, "app", archivo), local = TRUE, encoding = "UTF-8")
  }

  shiny::testServer(server, {
    session$setInputs(
      reserva_l = 0, tiempo_extra_parada_s = 0,
      capacidad_l = 100, combustible_inicial_l = 100,
      consumo_manual = 1.8, usar_consumo_estimado = TRUE,
      vueltas_totales = 60, perdida_parada_s = 25,
      peso_auto_piloto_kg = 1200, densidad_gasolina_kg_l = 0.74,
      tiempo_optimo_s = NA_real_, degradacion_s_vuelta = NA_real_,
      exponente_peso = 0.3,
      compuestos_disponibles = c("blando", "medio", "duro"),
      delta_blando_medio_s = 0.4, delta_blando_duro_s = 1.2,
      factor_degradacion_blando = 1.4, factor_degradacion_duro = 0.65,
      cliff_blando_vueltas = 18, cliff_medio_vueltas = 28, cliff_duro_vueltas = 40,
      sc_cada_n_vueltas = 100, sc_duracion_media_vueltas = 3,
      sc_penalizacion_s_por_vuelta = 15, sc_consumo_pct = 60,
      perdida_parada_sc_s = 12, n_sim_mc = 500,
      preset_categoria = "",
      "plan-n_paradas_plan" = 2, "plan-modo_repostaje" = "lleno",
      "plan-parada_lap_1" = 20, "plan-parada_lap_2" = 40,
      "plan-compuesto_stint_1" = "medio", "plan-compuesto_stint_2" = "medio",
      "plan-compuesto_stint_3" = "medio",
      "estrategia-recalcular_mc" = 1,
      "carrera-gap_inicial_s" = 1, "carrera-ritmo_rival_s" = 97,
      "carrera-desvio_rival_s" = 0.2, "carrera-n_paradas_rival" = 1,
      "carrera-delta_umbral_s" = 0.4, "carrera-coste_aire_sucio_s" = 0.25,
      "carrera-dificultad_pista" = 0.7
    )

    expect_equal(nrow(parametros()$datos), 60)
    expect_true(plan()$valido)
    expect_equal(plan()$paradas, c(20L, 40L))
    expect_true(nzchar(plan()$clave))

    # Forzar los outputs de las tres vistas: si un reactive falla, el test falla.
    expect_error(invisible(output[["plan-plan_inputs_ui"]]), NA)
    expect_error(invisible(output$resumen_plan), NA)
    expect_error(invisible(output[["estrategia-kpi_mejor_plan"]]), NA)
    expect_error(invisible(output[["estrategia-tabla_estrategia"]]), NA)
    expect_error(invisible(output[["estrategia-grafico_combustible"]]), NA)
    expect_error(invisible(output[["estrategia-grafico_tiempo_total"]]), NA)
    expect_error(invisible(output[["estrategia-tabla_recomendaciones"]]), NA)
    expect_error(invisible(output[["neumaticos-kpi_degradacion"]]), NA)
    expect_error(invisible(output[["neumaticos-kpi_consistencia"]]), NA)
    expect_error(invisible(output[["neumaticos-grafico_tiempos_carrera"]]), NA)
    expect_error(invisible(output[["neumaticos-tabla_stints"]]), NA)
    expect_error(invisible(output[["neumaticos-grafico_neumaticos"]]), NA)
    expect_error(invisible(output[["neumaticos-tabla_coeficientes"]]), NA)
    expect_error(invisible(output[["comparador-tabla_comparador"]]), NA)
    expect_error(invisible(output[["comparador-grafico_comparador"]]), NA)
    expect_error(invisible(output[["comparador-tabla_stints"]]), NA)
    expect_error(invisible(output[["carrera-kpi_objetivo"]]), NA)
    expect_error(invisible(output[["carrera-grafico_gap"]]), NA)
    expect_error(invisible(output[["carrera-grafico_sensibilidad"]]), NA)
    expect_error(invisible(output[["informe-tabla_resumen"]]), NA)

    # El selector de demo cambia la fuente de datos.
    session$setInputs(demo_sel = "resistencia")
    expect_equal(nrow(parametros()$datos), 120)

    # El duelo trae dos coches: el comparador debe mostrar dos filas.
    session$setInputs(demo_sel = "duelo")
    expect_equal(nrow(parametros()$datos), 120)
    expect_equal(length(unique(parametros()$datos$coche)), 2)
    expect_error(invisible(output[["comparador-tabla_comparador"]]), NA)

    # Cambiar n_paradas_plan sin recalcular MC NO debe eliminar "Personalizado"
    session$setInputs("plan-n_paradas_plan" = 3)
    expect_equal(plan()$n_paradas, NULL)
    expect_equal(length(plan()$paradas), 3L)
    expect_error(invisible(output[["estrategia-tabla_estrategia"]]), NA)
    expect_error(invisible(output[["neumaticos-tabla_compuestos"]]), NA)

    # Restaurar una sesión guardada no debe fallar (aplica updates de inputs).
    ruta_sesion <- tempfile(fileext = ".rds")
    saveRDS(sesion_actual(list(capacidad_l = 77), plan()), ruta_sesion)
    session$setInputs(archivo_sesion = list(datapath = ruta_sesion, name = "s.rds",
                                            size = 1, type = ""))
    unlink(ruta_sesion)
  })
})
