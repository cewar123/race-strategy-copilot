# Race Strategy & Tyre Copilot — Shiny (3 vistas: Estrategia, Neumáticos, Informe).
# Ejecutar desde la raíz del repo:  .\correr-app.ps1
#                                o  Rscript -e "shiny::runApp('app')"

library(shiny)

# Localiza R/*.R tanto si se corre desde la raíz como desde app/
raiz <- if (file.exists(file.path("R", "load.R"))) "." else ".."
for (f in c("load.R", "fuel.R", "strategy.R", "tyres.R", "report.R")) {
  source(file.path(raiz, "R", f))
}
RUTA_DEMO <- file.path(raiz, "data", "demo", "datos_sinteticos.csv")

formatear_tiempo <- function(s) {
  if (is.na(s)) return("s/d")
  sprintf("%d:%02d", floor(s / 60), round(s %% 60))
}

formatear_pct <- function(x) ifelse(is.na(x), "s/d", sprintf("%.1f %%", 100 * x))

estilo_app <- tags$style(HTML("
  .hero {
    background: linear-gradient(120deg, #ff6b35 0%, #e8491d 55%, #8a2408 100%);
    color: #fff; border-radius: 1rem; padding: 1.4rem 1.6rem; margin-bottom: 1rem;
    box-shadow: 0 8px 24px rgba(232, 73, 29, .35);
  }
  .hero h2 { font-weight: 800; letter-spacing: -.02em; margin-top: 0; }
  .hero p { opacity: .92; margin-bottom: 0; max-width: 62ch; }
  .bslib-card { border-radius: 1rem; }
  .bslib-value-box .value { font-size: 1.8rem; white-space: nowrap; }
  .card-header { font-weight: 700; }
  .sidebar-title-custom { font-size: .8rem; text-transform: uppercase;
    letter-spacing: .08em; opacity: .7; margin-top: .4rem; }
  .recomendacion { border-left: 6px solid #2ecc71; background: rgba(46,204,113,.12);
    border-radius: .5rem; padding: .8rem 1rem; margin-top: .8rem; }
"))

ui <- bslib::page_navbar(
  title = tags$span(fontawesome::fa("flag-checkered"), "Race Strategy & Tyre Copilot"),
  theme = bslib::bs_theme(
    bootswatch = "darkly", primary = "#ff6b35",
    base_font = bslib::font_google("Inter", local = FALSE)
  ),
  selected = "Estrategia",
  window_title = "Race Strategy & Tyre Copilot",
  header = estilo_app,
  sidebar = bslib::sidebar(
    title = "Parámetros de carrera",
    open = "always",
    p(class = "sidebar-title-custom", "Datos de entrada"),
    shiny::fileInput("archivo", NULL, buttonLabel = "Cargar CSV/XLSX...",
                     placeholder = "Sin archivo: se usa la demo sintética",
                     accept = c(".csv", ".xlsx", ".xls")),
    p(class = "sidebar-title-custom",
      fontawesome::fa("wrench"), " Tu plan de paradas"),
    shiny::sliderInput("n_paradas_plan", "N.º de paradas",
                       min = 0, max = 6, value = 2, step = 1),
    shiny::radioButtons("modo_repostaje", "Repostaje de tu plan",
                        choices = c("Tanque lleno" = "lleno",
                                    "Justo por stint" = "justo",
                                    "Litros manuales" = "manual"),
                        selected = "lleno", inline = TRUE),
    shiny::helpText("«Justo por stint»: carga solo lo del siguiente stint (+ reserva) ",
                    "y llegas a cada parada/meta casi en vacío."),
    shiny::uiOutput("plan_inputs_ui"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("reserva_l", "Reserva mínima (l)",
                          value = 0, min = 0, step = 0.5),
      shiny::numericInput("tiempo_extra_parada_s",
                          "Extra gomas/conductor (s)",
                          value = 0, min = 0, step = 1),
      fill = FALSE
    ),
    shiny::uiOutput("resumen_plan"),
    p(class = "sidebar-title-custom", "Coche y carrera"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("capacidad_l", "Tanque (l)", value = 100, min = 1, step = 1),
      shiny::numericInput("consumo_manual", "Consumo manual (l/vuelta)", value = 1.8, min = 0.01, step = 0.05),
      fill = FALSE
    ),
    shiny::checkboxInput("usar_consumo_estimado", "Estimar consumo desde el CSV", value = TRUE),
    shiny::uiOutput("texto_consumo_efectivo"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("vueltas_totales", "Vueltas de carrera", value = 60, min = 1, step = 1),
      shiny::numericInput("perdida_parada_s", "Parada en verde (s)", value = 25, min = 0, step = 1),
      fill = FALSE
    ),
    p(class = "sidebar-title-custom",
      fontawesome::fa("weight-scale"), " Peso y tiempo óptimo"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("peso_auto_piloto_kg", "Auto+piloto sin gasolina (kg)",
                          value = 1200, min = 100, step = 10),
      shiny::numericInput("densidad_gasolina_kg_l", "Gasolina (kg/l)",
                          value = 0.74, min = 0.5, max = 1, step = 0.01),
      fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("tiempo_optimo_s", "Óptimo goma nueva (s) — auto si vacío",
                          value = NA_real_, min = 10, step = 0.1),
      shiny::numericInput("degradacion_s_vuelta", "Degradación (s/vuelta) — auto si vacío",
                          value = NA_real_, min = 0, step = 0.01),
      fill = FALSE
    ),
    shiny::numericInput("exponente_peso", "Exponente de peso (0.3 ≈ empírico)",
                        value = 0.30, min = 0, max = 1, step = 0.05),
    shiny::uiOutput("texto_masas"),
    shiny::helpText("Tiempo de vuelta ∝ (masa total / masa con reserva)^exponente ",
                    "+ degradación. El «óptimo» es con goma nueva y la reserva indicada. ",
                    "Vacío = auto desde los datos (óptimo = percentil 5 en verde; ",
                    "degradación = pendiente de la regresión de neumáticos)."),
    shiny::checkboxGroupInput(
      "compuestos_disponibles", "Compuestos que llevas a la carrera",
      choices = c("Blandos" = "blando", "Medios" = "medio", "Duros" = "duro"),
      selected = c("blando", "medio", "duro")
    ),
    shiny::helpText("La sugerencia automática y los cliffs salen de estos presets ",
                    "(supuestos editables en el código: blando rápido y frágil, duro lento y longevo)."),
    bslib::accordion(
      bslib::accordion_panel(
        "Deltas y cliffs por compuesto",
        shiny::sliderInput("delta_blando_medio_s", "Delta blando → medio (s/vuelta)",
                           min = 0, max = 1.5, value = 0.4, step = 0.05),
        shiny::sliderInput("delta_blando_duro_s", "Delta blando → duro (s/vuelta)",
                           min = 0, max = 3, value = 1.2, step = 0.05),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("factor_degradacion_blando", "Degradación blando (× medio)",
                              value = 1.4, min = 0.5, max = 2.5, step = 0.05),
          shiny::numericInput("factor_degradacion_duro", "Degradación duro (× medio)",
                              value = 0.65, min = 0.2, max = 1.2, step = 0.05),
          fill = FALSE
        ),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput("cliff_blando_vueltas", "Cliff blando (vuelta)",
                              value = 18, min = 1, max = 80, step = 1),
          shiny::numericInput("cliff_medio_vueltas", "Cliff medio (vuelta)",
                              value = 28, min = 1, max = 80, step = 1),
          shiny::numericInput("cliff_duro_vueltas", "Cliff duro (vuelta)",
                              value = 40, min = 1, max = 80, step = 1),
          fill = FALSE
        ),
        shiny::helpText("El medio es la referencia (offset 0): blando = −delta a medio; ",
                        "duro = delta a duro − delta a medio. Típico: blando→medio ",
                        "0.1-0.4 s; blando→duro 1-1.5 s según circuito.")
      )
    ),
    p(class = "sidebar-title-custom", "Safety Car"),
    shiny::numericInput("sc_cada_n_vueltas", "Neutralización esperada cada (vueltas)",
                        value = 100, min = 1, max = 10000, step = 10),
    shiny::uiOutput("texto_sc_derivado"),
    bslib::accordion(
      bslib::accordion_panel(
        "Safety Car avanzado",
        shiny::numericInput("sc_duracion_media_vueltas", "Duración media del SC (vueltas)",
                            value = 3, min = 1, max = 12, step = 0.5),
        shiny::numericInput("sc_penalizacion_s_por_vuelta", "Penalización por vuelta bajo SC (s)",
                            value = 15, min = 0, step = 1),
        shiny::sliderInput("sc_consumo_pct", "Consumo bajo SC (% del normal)",
                           min = 10, max = 100, value = 60),
        shiny::numericInput("perdida_parada_sc_s", "Pérdida por parada bajo SC (s)",
                            value = 12, min = 0, step = 1),
        shiny::helpText("La parada se cobra a la pérdida bajo SC si la vuelta de la ",
                        "parada (o la siguiente) es de SC: esa es la ventana estratégica.")
      )
    ),
    p(class = "sidebar-title-custom", "Cálculo"),
    shiny::selectInput("n_sim_mc", "N.º de simulaciones por escenario",
                       choices = c("500 (rápido)" = 500, "1000 (normal)" = 1000,
                                   "3000 (preciso)" = 3000),
                       selected = 1000),
    shiny::helpText("Dataset mínimo: carrera_id, coche, vuelta, tiempo_vuelta_s. ",
                    "El resto de columnas es opcional.")
  ),
  bslib::nav_panel(
    title = "Estrategia",
    icon = fontawesome::fa("calculator"),
    tags$div(
      class = "hero",
      tags$h2("Estrategia de carrera en 30 segundos"),
      tags$p("Edita tus paradas en el panel izquierdo, en «Tu plan de paradas». ",
             "El plan de combustible se actualiza solo; la simulación de escenarios se recalcula ",
             "con el botón cuando cambies parámetros. Pasa el cursor sobre los ",
             "gráficos para comparar escenarios vuelta a vuelta.")
    ),
    bslib::layout_columns(
      col_widths = c(4, 8),
      shiny::actionButton("recalcular_mc", label = "Recalcular simulación",
                          icon = fontawesome::fa("rotate-right"),
                          class = "btn-primary w-100"),
      shiny::uiOutput("estado_mc"),
      fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      shiny::uiOutput("kpi_mejor_plan"),
      shiny::uiOutput("kpi_prob_acabar"),
      shiny::uiOutput("kpi_riesgo"),
      shiny::uiOutput("kpi_tiempo"),
      fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("gas-pump"),
                         " Combustible restante por vuelta — todos los escenarios"),
      plotly::plotlyOutput("grafico_combustible", height = "380px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("stopwatch"),
                         " Tiempo total por estrategia (peso + neumáticos, sin SC)"),
      plotly::plotlyOutput("grafico_tiempo_total", height = "320px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("lightbulb"),
                         " Sugerencia automática según tus datos"),
      shiny::uiOutput("texto_recomendacion"),
      tags$div(class = "table-responsive", shiny::tableOutput("tabla_recomendaciones")),
      shiny::actionButton("aplicar_recomendacion",
                          label = "Usar la mejor estrategia en mi plan",
                          icon = fontawesome::fa("check"),
                          class = "btn-primary"),
      shiny::helpText("Busca en determinista entre n.º de paradas × patrón temprano/equilibrado/tardío ",
                      "× repostaje × compuesto por stint (con su punto de caída). ",
                      "Es una propuesta: tu plan sigue siendo editable a la izquierda.")
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("table"),
                         " Comparativa de escenarios (tu plan: «Personalizado» — edítalo a la izquierda)"),
      tags$div(class = "table-responsive", shiny::tableOutput("tabla_estrategia"))
    )
  ),
  bslib::nav_panel(
    title = "Neumáticos",
    icon = fontawesome::fa("life-ring"),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      shiny::uiOutput("kpi_degradacion"),
      shiny::uiOutput("kpi_caida"),
      shiny::uiOutput("kpi_modelo"),
      fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("chart-line"),
                         " Curva de degradación (vueltas en verde)"),
      plotly::plotlyOutput("grafico_neumaticos", height = "380px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("gauge-high"),
                         " Tiempo óptimo según gasolina a bordo y desgaste del stint"),
      plotly::plotlyOutput("grafico_tiempo_optimo", height = "340px"),
      shiny::helpText("Modelo: tiempo óptimo × (masa total / masa con reserva)^exponente ",
                      "+ degradación por vuelta de stint. Ajusta peso, densidad y ",
                      "exponente en el panel izquierdo («Peso y tiempo óptimo»)."),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(5, 7),
      bslib::card(
        bslib::card_header(fontawesome::fa("list-check"),
                           " Coeficientes del modelo"),
        tags$div(class = "table-responsive", shiny::tableOutput("tabla_coeficientes"))
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("comment-dots"), " Lectura del modelo"),
        shiny::uiOutput("texto_neumaticos")
      ),
      fill = FALSE
    )
  ),
  bslib::nav_panel(
    title = "Informe",
    icon = fontawesome::fa("file-pdf"),
    bslib::card(
      bslib::card_header(fontawesome::fa("flag-checkered"), " Resumen de la carrera"),
      tags$div(class = "table-responsive", shiny::tableOutput("tabla_resumen"))
    ),
    bslib::card(
      shiny::downloadButton("descargar_pdf", "Generar informe PDF (Quarto)",
                            class = "btn-primary btn-lg w-100"),
      shiny::helpText("El PDF se genera con Quarto desde reports/informe-post-carrera.qmd ",
                      "y queda listo para enviar al equipo. Requiere Quarto + TinyTeX (ya ",
                      "instalados en esta máquina).")
    )
  )
)

server <- function(input, output, session) {
  datos <- reactive({
    archivo <- input$archivo
    if (is.null(archivo)) return(cargar_vueltas_csv(RUTA_DEMO))
    cargar_vueltas_csv(archivo$datapath)
  })

  observeEvent(datos(), {
    d <- datos()
    updateNumericInput(session, "vueltas_totales", value = max(d$vuelta))
    # El tiempo óptimo y la degradación automáticos se calculan dentro de
    # modelo_peso() (sin tocar los inputs): así simulación y gráficos usan
    # siempre los mismos valores desde el primer cálculo.
  })

  consumo <- reactive({
    estimado <- estimar_consumo_l_vuelta(datos())
    if (isTRUE(input$usar_consumo_estimado) && !is.na(estimado)) estimado else input$consumo_manual
  })

  # Si el usuario edita el consumo manual, manda el manual: sin esto el
  # checkbox de estimación lo ignoraba en silencio y recalcular no cambiaba nada.
  observeEvent(input$consumo_manual, {
    if (!is.null(input$consumo_manual) && !is.na(input$consumo_manual)) {
      updateCheckboxInput(session, "usar_consumo_estimado", value = FALSE)
    }
  }, ignoreInit = TRUE)

  output$texto_consumo_efectivo <- renderUI({
    estimado <- estimar_consumo_l_vuelta(datos())
    if (isTRUE(input$usar_consumo_estimado) && !is.na(estimado)) {
      tags$p(class = "small text-success mb-1",
             sprintf("En uso ahora: %.2f l/v (estimado del CSV). Si editas el manual, se desactiva.", estimado))
    } else {
      manual_txt <- if (is.null(input$consumo_manual) || is.na(input$consumo_manual)) {
        "s/d"
      } else {
        sprintf("%.2f", input$consumo_manual)
      }
      tags$p(class = "small text-warning mb-1",
             sprintf("En uso ahora: %s l/v (manual).", manual_txt))
    }
  })

  desvio_consumo <- reactive({
    estimado <- estimar_desvio_consumo_l_vuelta(datos())
    if (!is.na(estimado)) estimado else 0.05 * consumo()
  })

  tiempo_base <- reactive(stats::median(preparar_datos_neumaticos(datos())$tiempo_vuelta_s))

  # Parámetros del modelo peso+neumáticos; si faltan, la simulación vuelve
  # al tiempo base constante (tiempo_optimo_s = NA).
  modelo_peso <- reactive({
    peso <- input$peso_auto_piloto_kg
    # Óptimo manual o automático (percentil 5 en verde de los datos).
    t_opt <- input$tiempo_optimo_s
    if (is.null(t_opt) || is.na(t_opt)) {
      verdes <- preparar_datos_neumaticos(datos())
      t_opt <- if (nrow(verdes) > 0) {
        unname(stats::quantile(verdes$tiempo_vuelta_s, 0.05, na.rm = TRUE))
      } else {
        NA_real_
      }
    }
    # Degradación manual o automática (pendiente de la regresión).
    deg <- input$degradacion_s_vuelta
    if (is.null(deg) || is.na(deg)) {
      ajuste_datos <- tryCatch(ajustar_degradacion(datos()), error = function(e) NULL)
      deg <- if (!is.null(ajuste_datos) && !is.na(ajuste_datos$coef_degradacion_s_vuelta)) {
        max(0, ajuste_datos$coef_degradacion_s_vuelta)
      } else {
        0
      }
    }
    if (is.null(peso) || is.na(peso) || peso <= 0 ||
        is.null(t_opt) || is.na(t_opt) || t_opt <= 0) {
      return(list(peso_auto_piloto_kg = NA_real_, densidad_gasolina_kg_l = 0.74,
                  exponente_peso = 0.30, tiempo_optimo_s = NA_real_,
                  degradacion_s_vuelta = 0))
    }
    list(
      peso_auto_piloto_kg = peso,
      densidad_gasolina_kg_l = ifelse(is.na(input$densidad_gasolina_kg_l),
                                      0.74, input$densidad_gasolina_kg_l),
      exponente_peso = ifelse(is.na(input$exponente_peso), 0.30, input$exponente_peso),
      tiempo_optimo_s = t_opt,
      degradacion_s_vuelta = deg
    )
  })

  # Parámetros editables de compuesto (deltas entre tipos, factores y cliffs).
  params_compuestos <- reactive({
    num <- function(x, defecto) if (is.null(x) || is.na(x)) defecto else x
    list(
      delta_blando_medio_s = num(input$delta_blando_medio_s, 0.4),
      delta_blando_duro_s = num(input$delta_blando_duro_s, 1.2),
      factor_degradacion_blando = num(input$factor_degradacion_blando, 1.4),
      factor_degradacion_duro = num(input$factor_degradacion_duro, 0.65),
      cliff_blando_vueltas = num(input$cliff_blando_vueltas, 18),
      cliff_medio_vueltas = num(input$cliff_medio_vueltas, 28),
      cliff_duro_vueltas = num(input$cliff_duro_vueltas, 40)
    )
  })

  output$texto_masas <- renderUI({
    mp <- modelo_peso()
    if (is.na(mp$tiempo_optimo_s)) {
      return(tags$p(class = "small text-warning",
                    "Completa peso y tiempo óptimo para activar el modelo."))
    }
    masa_reserva <- mp$peso_auto_piloto_kg + reserva() * mp$densidad_gasolina_kg_l
    masa_lleno <- mp$peso_auto_piloto_kg + input$capacidad_l * mp$densidad_gasolina_kg_l
    delta <- mp$tiempo_optimo_s * ((masa_lleno / masa_reserva)^mp$exponente_peso - 1)
    tags$p(class = "small text-muted",
           sprintf("Masa con reserva: %g kg · tanque lleno: %g kg · llevarlo lleno cuesta ≈ %.2f s/vuelta.",
                   masa_reserva, masa_lleno, delta))
  })

  reserva <- reactive({
    v <- input$reserva_l
    if (is.null(v) || is.na(v)) 0 else v
  })

  extra_parada <- reactive({
    v <- input$tiempo_extra_parada_s
    if (is.null(v) || is.na(v)) 0 else v
  })

  escenarios <- reactive({
    escenarios_paradas(input$vueltas_totales, input$capacidad_l, consumo(),
                       perdida_parada_s = input$perdida_parada_s,
                       reserva_l = reserva(),
                       tiempo_extra_parada_s = extra_parada())
  })

  # Plan personalizado: vueltas de parada y cargas editables por el usuario.
  # Si un input aún no llegó del cliente se usa la parada equilibrada.
  plan_personalizado <- reactive({
    req(!is.null(input$n_paradas_plan))
    n <- as.integer(input$n_paradas_plan)
    defecto <- paradas_equilibradas(input$vueltas_totales, n)
    laps <- if (n == 0) integer(0) else vapply(seq_len(n), function(i) {
      v <- input[[paste0("parada_lap_", i)]]
      if (is.null(v) || is.na(v)) defecto[i] else round(v)
    }, numeric(1))
    cargas <- NULL
    if (identical(input$modo_repostaje, "manual") && n > 0) {
      anteriores <- c(0, defecto[-length(defecto)])
      cargas <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("repostaje_litros_", i)]]
        if (is.null(v)) {
          # Aún sin sincronizar desde el cliente: estimación por defecto.
          min(input$capacidad_l, consumo() * (defecto[i] - anteriores[i]))
        } else if (is.na(v)) {
          0  # campo vaciado a mano = sin carga en esa parada
        } else v
      }, numeric(1))
    }
    nombres_comp <- vapply(seq_len(n + 1), function(i) {
      v <- input[[paste0("compuesto_stint_", i)]]
      if (is.null(v) || is.na(v) || !v %in% compuestos_predefinidos()$nombre) {
        "medio"
      } else {
        v
      }
    }, character(1))
    pc <- params_compuestos()
    compuestos_plan <- tryCatch(
      compuestos_para_plan(nombres_comp, modelo_peso()$degradacion_s_vuelta,
                           pc$delta_blando_medio_s, pc$delta_blando_duro_s,
                           pc$factor_degradacion_blando, pc$factor_degradacion_duro,
                           pc$cliff_blando_vueltas, pc$cliff_medio_vueltas,
                           pc$cliff_duro_vueltas),
      error = function(e) compuestos_para_plan(
        rep("medio", n + 1), modelo_peso()$degradacion_s_vuelta,
        pc$delta_blando_medio_s, pc$delta_blando_duro_s,
        pc$factor_degradacion_blando, pc$factor_degradacion_duro,
        pc$cliff_blando_vueltas, pc$cliff_medio_vueltas, pc$cliff_duro_vueltas)
    )
    tryCatch(
      list(valido = TRUE, paradas = laps, repostajes_l = cargas,
           compuestos = compuestos_plan, nombres_compuestos = nombres_comp,
           detalle = resumir_plan(
             input$vueltas_totales, input$capacidad_l, consumo(),
             paradas = laps, repostajes_l = cargas,
             modo_repostaje = input$modo_repostaje, reserva_l = reserva(),
             perdida_parada_s = input$perdida_parada_s,
             tiempo_extra_parada_s = extra_parada())),
      error = function(e) list(valido = FALSE, mensaje = conditionMessage(e),
                               paradas = laps, repostajes_l = cargas,
                               compuestos = compuestos_plan,
                               nombres_compuestos = nombres_comp)
    )
  })

  # Monte Carlo SOLO bajo demanda (botón): es lo caro de recalcular y sus
  # resultados quedan marcados como desactualizados al cambiar parámetros.
  # Lo determinista (escenarios, consumo, neumáticos) sí se actualiza solo.
  clave_mc <- reactive({
    plan <- plan_personalizado()
    paste(
      nrow(datos()), round(sum(datos()$tiempo_vuelta_s), 3),
      round(consumo(), 5), round(desvio_consumo(), 5),
      input$capacidad_l, input$vueltas_totales, input$perdida_parada_s,
      input$sc_cada_n_vueltas, input$sc_duracion_media_vueltas,
      input$sc_penalizacion_s_por_vuelta, input$sc_consumo_pct,
      input$perdida_parada_sc_s, input$n_sim_mc, input$modo_repostaje,
      input$peso_auto_piloto_kg, input$densidad_gasolina_kg_l,
      input$exponente_peso, input$tiempo_optimo_s, input$degradacion_s_vuelta,
      input$delta_blando_medio_s, input$delta_blando_duro_s,
      input$factor_degradacion_blando, input$factor_degradacion_duro,
      input$cliff_blando_vueltas, input$cliff_medio_vueltas, input$cliff_duro_vueltas,
      reserva(), extra_parada(),
      paste(plan$paradas, collapse = ","), paste(plan$repostajes_l, collapse = ","),
      paste(plan$nombres_compuestos, collapse = ","),
      paste(input$compuestos_disponibles, collapse = ","),
      collapse = "|"
    )
  })
  ultima_clave_mc <- reactiveVal(NULL)

  # Caché del Monte Carlo: se calcula al primer acceso y al pulsar el botón
  # (cambia el contador de clicks); con cambios de parámetros devuelve el
  # resultado anterior y el aviso de desactualizado lo refleja.
  cache_mc <- new.env(parent = emptyenv())
  cache_mc$valor <- NULL
  cache_mc$clicks <- NULL

  montecarlo <- reactive({
    clicks <- input$recalcular_mc
    if (is.null(clicks)) clicks <- 0
    if (is.null(cache_mc$valor) || !identical(cache_mc$clicks, clicks)) {
      req(!is.na(input$sc_cada_n_vueltas), input$sc_cada_n_vueltas > 0)
      mp <- modelo_peso()
      base_mc <- monte_carlo_escenarios(
        vueltas_totales = input$vueltas_totales, capacidad_l = input$capacidad_l,
        consumo_medio_l_vuelta = consumo(), consumo_sd_l_vuelta = desvio_consumo(),
        perdida_parada_s = input$perdida_parada_s,
        sc_tasa_por_vuelta = 1 / input$sc_cada_n_vueltas,
        sc_duracion_media_vueltas = input$sc_duracion_media_vueltas,
        sc_penalizacion_s_por_vuelta = input$sc_penalizacion_s_por_vuelta,
        sc_factor_consumo = input$sc_consumo_pct / 100,
        perdida_parada_sc_s = input$perdida_parada_sc_s,
        reserva_l = reserva(), tiempo_extra_parada_s = extra_parada(),
        peso_auto_piloto_kg = mp$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = mp$densidad_gasolina_kg_l,
        exponente_peso = mp$exponente_peso,
        tiempo_optimo_s = mp$tiempo_optimo_s,
        degradacion_s_vuelta = mp$degradacion_s_vuelta,
        tiempo_vuelta_base_s = tiempo_base(),
        n_sim = as.integer(input$n_sim_mc), semilla = 42
      )
      plan <- plan_personalizado()
      personalizado_mc <- if (isTRUE(plan$valido)) {
        simular_escenario_mc(
          vueltas_totales = input$vueltas_totales, capacidad_l = input$capacidad_l,
          consumo_medio_l_vuelta = consumo(), consumo_sd_l_vuelta = desvio_consumo(),
          perdida_parada_s = input$perdida_parada_s,
          sc_tasa_por_vuelta = 1 / input$sc_cada_n_vueltas,
          sc_duracion_media_vueltas = input$sc_duracion_media_vueltas,
          sc_penalizacion_s_por_vuelta = input$sc_penalizacion_s_por_vuelta,
          sc_factor_consumo = input$sc_consumo_pct / 100,
          perdida_parada_sc_s = input$perdida_parada_sc_s,
          paradas = plan$paradas, repostajes_l = plan$repostajes_l,
          modo_repostaje = input$modo_repostaje, compuestos = plan$compuestos,
          reserva_l = reserva(), tiempo_extra_parada_s = extra_parada(),
          peso_auto_piloto_kg = mp$peso_auto_piloto_kg,
          densidad_gasolina_kg_l = mp$densidad_gasolina_kg_l,
          exponente_peso = mp$exponente_peso,
          tiempo_optimo_s = mp$tiempo_optimo_s,
          degradacion_s_vuelta = mp$degradacion_s_vuelta,
          tiempo_vuelta_base_s = tiempo_base(),
          n_sim = as.integer(input$n_sim_mc), semilla = 42
        )
      } else {
        data.frame(
          n_paradas = length(plan$paradas), prob_acabar = NA_real_,
          riesgo_sin_combustible = NA_real_, sc_eventos_esperados = NA_real_,
          sc_vueltas_esperadas = NA_real_, tiempo_total_mediana_s = NA_real_,
          tiempo_total_p10_s = NA_real_, tiempo_total_p90_s = NA_real_,
          stringsAsFactors = FALSE
        )
      }
      valor <- list(base = base_mc, personalizado = personalizado_mc)
      cache_mc$valor <- valor
      cache_mc$clicks <- clicks
      ultima_clave_mc(clave_mc())
      valor
    } else {
      cache_mc$valor
    }
  })

  mc_desactualizado <- reactive({
    is.null(ultima_clave_mc()) || !identical(ultima_clave_mc(), clave_mc())
  })

  output$estado_mc <- renderUI({
    if (mc_desactualizado()) {
      tags$div(class = "alert alert-warning py-2 mb-0",
               fontawesome::fa("triangle-exclamation"),
               " Parámetros cambiados: la simulación mostrada es la anterior. ",
               "Pulsa «Recalcular simulación».")
    } else {
      tags$div(class = "alert alert-success py-2 mb-0",
               fontawesome::fa("circle-check"),
               sprintf(" Simulación actualizada (%s sim./escenario).",
                       input$n_sim_mc))
    }
  })

  output$texto_sc_derivado <- renderUI({
    req(!is.na(input$sc_cada_n_vueltas), input$sc_cada_n_vueltas > 0)
    tasa <- 1 / input$sc_cada_n_vueltas
    tags$p(class = "small text-muted",
           sprintf("En %g vueltas: %.1f neutralizaciones esperadas · P(al menos una) ≈ %.0f%%. Puede haber varias.",
                   input$vueltas_totales, input$vueltas_totales * tasa,
                   100 * prob_al_menos_un_sc(tasa, input$vueltas_totales)))
  })

  # Estado (no reactivo) para decidir si al re-renderizar mandan los
  # valores por defecto (cambió n.º de paradas/vueltas) o lo ya tecleado
  # (cambió solo el modo de repostaje).
  plan_ui_previo <- new.env(parent = emptyenv())
  plan_ui_previo$n <- NULL
  plan_ui_previo$vueltas <- NULL

  output$plan_inputs_ui <- renderUI({
    req(!is.null(input$n_paradas_plan), !is.null(input$vueltas_totales))
    n <- as.integer(input$n_paradas_plan)
    # Con n = 0 no hay filas de parada, pero sí el selector del único stint.
    sin_paradas <- n == 0
    defecto <- paradas_equilibradas(input$vueltas_totales, n)
    manual <- identical(input$modo_repostaje, "manual")
    anteriores <- c(0, defecto[-length(defecto)])
    cambio_estructura <- !identical(plan_ui_previo$n, n) ||
      !identical(plan_ui_previo$vueltas, input$vueltas_totales)
    plan_ui_previo$n <- n
    plan_ui_previo$vueltas <- input$vueltas_totales
    # isolate(): leer estos inputs al renderizar sin suscribirse a ellos;
    # si no, cada edición recrea la UI (pierde foco y salta el scroll).
    valor_actual <- function(id, defecto_valor) {
      if (cambio_estructura) return(defecto_valor)
      v <- shiny::isolate(input[[id]])
      if (is.null(v) || is.na(v)) defecto_valor else v
    }
    consumo_defecto <- shiny::isolate(consumo())
    filas <- lapply(seq_len(n), function(i) {
      lap <- shiny::numericInput(
        paste0("parada_lap_", i), sprintf("Parada %d tras la vuelta", i),
        value = valor_actual(paste0("parada_lap_", i), defecto[i]), min = 1,
        max = max(1, input$vueltas_totales - 1), step = 1, width = "100%"
      )
      if (manual) {
        carga <- shiny::numericInput(
          paste0("repostaje_litros_", i), "Litros a cargar",
          value = valor_actual(paste0("repostaje_litros_", i),
                               round(min(input$capacidad_l,
                                         consumo_defecto * (defecto[i] - anteriores[i])))),
          min = 0, max = input$capacidad_l,
          step = 1, width = "100%"
        )
        bslib::layout_columns(col_widths = c(6, 6), lap, carga, fill = FALSE)
      } else {
        lap
      }
    })
    disponibles <- input$compuestos_disponibles
    if (is.null(disponibles) || length(disponibles) == 0) disponibles <- "medio"
    valor_comp <- function(id) {
      defecto_comp <- if ("medio" %in% disponibles) "medio" else disponibles[1]
      if (cambio_estructura) return(defecto_comp)
      v <- shiny::isolate(input[[id]])
      if (is.null(v) || is.na(v) || !v %in% disponibles) defecto_comp else v
    }
    selects <- lapply(seq_len(n + 1), function(i) {
      tags$div(
        class = "col-6",
        shiny::selectInput(paste0("compuesto_stint_", i), sprintf("Stint %d", i),
                           choices = disponibles,
                           selected = valor_comp(paste0("compuesto_stint_", i)),
                           width = "100%")
      )
    })
    tags$div(
      if (sin_paradas) {
        tags$p(class = "text-muted mb-1",
               "Sin paradas: todo el tanque para la carrera completa.")
      },
      filas,
      tags$p(class = "small text-muted mb-1 mt-1", "Compuesto por stint:"),
      tags$div(class = "row", selects)
    )
  })

  output$resumen_plan <- renderUI({
    plan <- plan_personalizado()
    if (!isTRUE(plan$valido)) {
      return(tags$div(
        class = "alert alert-danger py-2 mb-0",
        fontawesome::fa("triangle-exclamation"),
        sprintf(" Plan no válido: %s Revisa las vueltas de parada.", plan$mensaje)
      ))
    }
    d <- plan$detalle
    r <- d$resumen
    segmentos_txt <- paste(
      sprintf("%dv / %.1f l", d$segmentos$vueltas, d$segmentos$consumo_l),
      collapse = " → "
    )
    estado_txt <- if (r$factible && !isTRUE(r$excede_capacidad)) {
      sprintf("Factible con reserva de %.1f l", reserva())
    } else if (r$factible) {
      "Factible, pero una carga supera el tanque (se llenará hasta arriba)"
    } else {
      sprintf("No factible: baja de la reserva de %.1f l", reserva())
    }
    tags$div(
      class = ifelse(r$factible && !isTRUE(r$excede_capacidad),
                     "alert alert-success py-2 mb-0",
                     "alert alert-warning py-2 mb-0"),
      sprintf("Stints: %s · %s · Combustible mínimo: %.1f l · %s",
              segmentos_txt,
              paste0("Compuestos: ", paste(plan$nombres_compuestos, collapse = " → ")),
              r$combustible_minimo_l, estado_txt)
    )
  })

  recomendacion <- reactive({
    req(length(input$compuestos_disponibles) > 0)
    mp <- modelo_peso()
    pc <- params_compuestos()
    buscar_estrategia_optima(
      vueltas_totales = input$vueltas_totales, capacidad_l = input$capacidad_l,
      consumo_l_vuelta = consumo(), reserva_l = reserva(),
      perdida_parada_s = input$perdida_parada_s,
      tiempo_extra_parada_s = extra_parada(),
      tiempo_optimo_s = mp$tiempo_optimo_s, tiempo_base_s = tiempo_base(),
      peso_auto_piloto_kg = mp$peso_auto_piloto_kg,
      densidad_gasolina_kg_l = mp$densidad_gasolina_kg_l,
      exponente_peso = mp$exponente_peso,
      degradacion_base_s_vuelta = mp$degradacion_s_vuelta,
      compuestos_disponibles = input$compuestos_disponibles,
      delta_blando_medio_s = pc$delta_blando_medio_s,
      delta_blando_duro_s = pc$delta_blando_duro_s,
      factor_degradacion_blando = pc$factor_degradacion_blando,
      factor_degradacion_duro = pc$factor_degradacion_duro,
      cliff_blando_vueltas = pc$cliff_blando_vueltas,
      cliff_medio_vueltas = pc$cliff_medio_vueltas,
      cliff_duro_vueltas = pc$cliff_duro_vueltas,
      max_paradas = 4, top_n = 3
    )
  })

  output$texto_recomendacion <- renderUI({
    rec <- recomendacion()
    if (nrow(rec) == 0) {
      return(tags$p(class = "alert alert-warning py-2 mb-0",
                    "Ninguna combinación es viable con estos datos y compuestos."))
    }
    r <- rec[1, ]
    tags$p(class = "mb-1",
           sprintf("La más rápida predicha: %d parada(s) en vuelta %s, repostaje %s, compuestos %s → %s.",
                   r$n_paradas,
                   ifelse(r$paradas_en_vuelta == "", "—", r$paradas_en_vuelta),
                   ifelse(r$modo_repostaje == "justo", "justo por stint", "tanque lleno"),
                   r$compuestos, formatear_tiempo(r$total_s)),
           " Revísala abajo y úsala en tu plan si te convence: la tuya puede ser mejor.")
  })

  output$tabla_recomendaciones <- renderTable({
    rec <- recomendacion()
    if (nrow(rec) == 0) {
      return(data.frame(Idea = "Sin opciones viables con estos compuestos",
                        check.names = FALSE))
    }
    data.frame(
      "#" = seq_len(nrow(rec)),
      Paradas = rec$n_paradas,
      "En vuelta" = ifelse(rec$paradas_en_vuelta == "", "—", rec$paradas_en_vuelta),
      Repostaje = ifelse(rec$modo_repostaje == "justo", "Justo", "Lleno"),
      Compuestos = rec$compuestos,
      "Total (m:ss)" = vapply(rec$total_s, formatear_tiempo, character(1)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE)

  observeEvent(input$aplicar_recomendacion, {
    rec <- recomendacion()
    req(nrow(rec) > 0)
    r <- rec[1, ]
    updateSliderInput(session, "n_paradas_plan", value = r$n_paradas)
    updateRadioButtons(session, "modo_repostaje", selected = r$modo_repostaje)
    laps <- if (r$n_paradas > 0) {
      as.integer(strsplit(r$paradas_en_vuelta, ",")[[1]])
    } else {
      integer(0)
    }
    for (i in seq_len(6)) {
      if (i <= length(laps)) {
        updateNumericInput(session, paste0("parada_lap_", i), value = laps[i])
      }
      comps <- trimws(strsplit(r$compuestos, "→")[[1]])
      updateSelectInput(session, paste0("compuesto_stint_", i),
                        selected = comps[min(i, length(comps))])
    }
    showNotification("Recomendación aplicada a tu plan. Revisa las vueltas y recalcula la simulación.",
                     type = "message", duration = 8)
  })

  comparativa <- reactive({
    esc <- escenarios()
    esc$escenario <- sprintf("%d parada(s)", esc$n_paradas)
    plan <- plan_personalizado()
    esc_custom <- if (isTRUE(plan$valido)) {
      plan$detalle$resumen
    } else {
      data.frame(
        n_paradas = length(plan$paradas), vueltas_por_stint_max = NA_real_,
        combustible_por_stint_max_l = NA_real_, combustible_total_l = NA_real_,
        factible = FALSE, combustible_minimo_l = NA_real_,
        tiempo_perdido_paradas_s = NA_real_,
        paradas_en_vuelta = paste(plan$paradas, collapse = ", "),
        escenario = "Personalizado", stringsAsFactors = FALSE
      )
    }
    cols <- c("n_paradas", "vueltas_por_stint_max", "combustible_por_stint_max_l",
              "combustible_total_l", "factible", "tiempo_perdido_paradas_s",
              "paradas_en_vuelta", "escenario")
    esc_all <- rbind(esc[, cols], esc_custom[, cols])

    mc <- montecarlo()
    mc_base <- mc$base
    mc_base$escenario <- sprintf("%d parada(s)", mc_base$n_paradas)
    mc_custom <- mc$personalizado
    mc_custom$escenario <- "Personalizado"
    mc_all <- rbind(mc_base, mc_custom)

    merge(esc_all, mc_all, by = c("escenario", "n_paradas"), sort = FALSE)
  })

  mejor_escenario <- reactive({
    comp <- comparativa()
    candidatas <- comp[comp$factible, , drop = FALSE]
    if (nrow(candidatas) == 0) candidatas <- comp
    candidatas[order(-candidatas$prob_acabar, candidatas$tiempo_total_mediana_s), , drop = FALSE][1, ]
  })

  output$kpi_mejor_plan <- renderUI({
    m <- mejor_escenario()
    bslib::value_box(
      title = "Mejor plan",
      value = as.character(m$n_paradas),
      showcase = fontawesome::fa("flag-checkered"),
      theme = "primary",
      p(sprintf("parada(s) · en vuelta %s", m$paradas_en_vuelta))
    )
  })

  output$kpi_prob_acabar <- renderUI({
    m <- mejor_escenario()
    bslib::value_box(
      title = "Probabilidad de acabar",
      value = sprintf("%.0f%%", 100 * m$prob_acabar),
      showcase = fontawesome::fa("shield"),
      theme = "success",
      p("Escenario recomendado (simulación)")
    )
  })

  output$kpi_riesgo <- renderUI({
    m <- mejor_escenario()
    bslib::value_box(
      title = "Riesgo sin combustible",
      value = sprintf("%.0f%%", 100 * m$riesgo_sin_combustible),
      showcase = fontawesome::fa("gas-pump"),
      theme = if (m$riesgo_sin_combustible > 0.10) "danger" else "warning",
      p(sprintf("Tanque: %g l · Consumo: %.2f l/vuelta",
                input$capacidad_l, consumo()))
    )
  })

  output$kpi_tiempo <- renderUI({
    m <- mejor_escenario()
    bslib::value_box(
      title = "Tiempo total estimado",
      value = formatear_tiempo(m$tiempo_total_mediana_s),
      showcase = fontawesome::fa("stopwatch"),
      theme = "info",
      p(sprintf("P90: %s (con SC desfavorable)", formatear_tiempo(m$tiempo_total_p90_s)))
    )
  })

  output$tabla_estrategia <- renderTable({
    comp <- comparativa()
    data.frame(
      Escenario = comp$escenario,
      Paradas = comp$n_paradas,
      "Paradas en vuelta" = comp$paradas_en_vuelta,
      "¿Factible?" = ifelse(comp$factible, "Sí", "No"),
      "Prob. acabar" = formatear_pct(comp$prob_acabar),
      "Riesgo sin combustible" = formatear_pct(comp$riesgo_sin_combustible),
      "SC esperados" = round(comp$sc_eventos_esperados, 2),
      "Tiempo med. (m:ss)" = vapply(comp$tiempo_total_mediana_s, formatear_tiempo, character(1)),
      "P90 (m:ss)" = vapply(comp$tiempo_total_p90_s, formatear_tiempo, character(1)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE)

  output$grafico_combustible <- plotly::renderPlotly({
    marcos <- lapply(1:3, function(np) {
      paradas <- paradas_equilibradas(input$vueltas_totales, np)
      tray <- combustible_restante_por_vuelta(input$vueltas_totales, input$capacidad_l,
                                              consumo(), paradas)
      tray$escenario <- sprintf("%d parada(s)", np)
      tray
    })
    plan <- plan_personalizado()
    paradas_todas <- unlist(lapply(1:3, function(np)
      paradas_equilibradas(input$vueltas_totales, np)))
    if (isTRUE(plan$valido)) {
      tray_custom <- plan$detalle$trayectoria
      tray_custom$escenario <- "Personalizado"
      marcos[[length(marcos) + 1]] <- tray_custom
      paradas_todas <- c(paradas_todas, plan$paradas)
    }
    datos_plot <- do.call(rbind, marcos)
    formas <- lapply(unique(paradas_todas), function(x) {
      list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = input$capacidad_l,
           line = list(color = "rgba(255,255,255,.45)", dash = "dash", width = 1))
    })
    formas <- c(formas, list(list(type = "line", x0 = 0, x1 = input$vueltas_totales,
                                  y0 = 0, y1 = 0,
                                  line = list(color = "#ff4757", dash = "dash", width = 2))))
    plotly::plot_ly(datos_plot, x = ~vuelta, y = ~combustible_l, color = ~escenario,
                    colors = c("#ff6b35", "#4da3ff", "#2ecc71", "#ffffff"),
                    type = "scatter", mode = "lines", line = list(width = 3),
                    hovertemplate = "Vuelta %{x}<br>%{y:.1f} l<extra>%{fullData.name}</extra>") |>
      plotly::layout(
        title = list(text = "Combustible restante por vuelta"),
        xaxis = list(title = "Vuelta", gridcolor = "rgba(255,255,255,.08)"),
        yaxis = list(title = "Combustible (l)", gridcolor = "rgba(255,255,255,.08)",
                     rangemode = "tozero"),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        font = list(color = "#dee2e6"), hovermode = "x unified",
        shapes = formas, margin = list(t = 50, b = 40, l = 50, r = 20)
      ) |>
      plotly::config(displaylogo = FALSE, responsive = TRUE)
  })

  output$grafico_tiempo_total <- plotly::renderPlotly({
    mp <- modelo_peso()
    # Solo planes factibles de combustible: uno inviable no puede "ganar"
    # en el cronómetro (en la práctica se queda en boxes).
    esc_ref <- escenarios()
    planes <- lapply(1:3, function(np) {
      if (!isTRUE(esc_ref$factible[esc_ref$n_paradas == np])) return(NULL)
      list(escenario = sprintf("%d parada(s)", np),
           paradas = paradas_equilibradas(input$vueltas_totales, np),
           modo = "lleno", cargas = NULL)
    })
    planes <- Filter(Negate(is.null), planes)
    plan <- plan_personalizado()
    if (isTRUE(plan$valido) && isTRUE(plan$detalle$resumen$factible)) {
      planes[[length(planes) + 1]] <- list(
        escenario = "Personalizado", paradas = plan$paradas,
        modo = input$modo_repostaje, cargas = plan$repostajes_l,
        compuestos = plan$compuestos
      )
    }
    filas <- lapply(planes, function(p) {
      tt <- tiempo_total_plan(
        input$vueltas_totales, input$capacidad_l, consumo(),
        paradas = p$paradas, repostajes_l = p$cargas, modo_repostaje = p$modo,
        compuestos = p$compuestos,
        reserva_l = reserva(), perdida_parada_s = input$perdida_parada_s,
        tiempo_extra_parada_s = extra_parada(),
        tiempo_optimo_s = mp$tiempo_optimo_s, tiempo_base_s = tiempo_base(),
        peso_auto_piloto_kg = mp$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = mp$densidad_gasolina_kg_l,
        exponente_peso = mp$exponente_peso,
        degradacion_s_vuelta = mp$degradacion_s_vuelta
      )
      data.frame(escenario = p$escenario, tiempo_vueltas_s = tt$tiempo_vueltas_s,
                 tiempo_paradas_s = tt$tiempo_paradas_s, total_s = tt$total_s,
                 stringsAsFactors = FALSE)
    })
    df <- do.call(rbind, filas)
    if (is.null(df) || nrow(df) == 0) {
      return(plotly::layout(plotly::plot_ly(),
                            title = list(text = "Sin planes factibles con estos parámetros")))
    }
    plotly::plot_ly(df, x = ~escenario, y = ~tiempo_vueltas_s, type = "bar",
                    name = "Vueltas (peso + neumáticos)",
                    marker = list(color = "#4da3ff"),
                    customdata = ~total_s,
                    hovertemplate = "%{x}<br>Total: %{customdata:.0f} s<extra>Vueltas</extra>") |>
      plotly::add_bars(x = ~escenario, y = ~tiempo_paradas_s, name = "Paradas",
                       marker = list(color = "#ff6b35"),
                       customdata = ~total_s,
                       hovertemplate = "%{x}<br>Total: %{customdata:.0f} s<extra>Paradas</extra>",
                       inherit = FALSE) |>
      plotly::layout(
        barmode = "stack",
        title = list(text = "Tiempo total estimado por estrategia (sin SC)"),
        xaxis = list(title = NULL, categoryorder = "array",
                     categoryarray = df$escenario),
        yaxis = list(title = "Tiempo total (s)"),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        font = list(color = "#dee2e6"), margin = list(t = 50, b = 40, l = 60, r = 20),
        annotations = lapply(seq_len(nrow(df)), function(i) {
          list(x = df$escenario[i], y = df$total_s[i],
               text = formatear_tiempo(df$total_s[i]),
               showarrow = FALSE, yanchor = "bottom",
               font = list(color = "#ffffff", size = 13))
        })
      ) |>
      plotly::config(displaylogo = FALSE, responsive = TRUE)
  })

  ajuste <- reactive(ajustar_degradacion(datos()))

  output$kpi_degradacion <- renderUI({
    aj <- ajuste()
    bslib::value_box(
      title = "Degradación",
      value = if (is.na(aj$coef_degradacion_s_vuelta)) "s/d" else sprintf("+%.3f", aj$coef_degradacion_s_vuelta),
      showcase = fontawesome::fa("arrow-trend-up"),
      theme = "danger",
      p("segundos por vuelta del stint")
    )
  })

  output$kpi_caida <- renderUI({
    caida <- vuelta_caida_rendimiento(ajuste(), umbral_s = 1)
    bslib::value_box(
      title = "Caída +1 s en la vuelta",
      value = if (is.na(caida)) "—" else as.character(caida),
      showcase = fontawesome::fa("circle-exclamation"),
      theme = "warning",
      p("Vuelta del stint donde se pierde 1 s vs. el inicio")
    )
  })

  output$kpi_modelo <- renderUI({
    aj <- ajuste()
    bslib::value_box(
      title = "Observaciones del modelo",
      value = as.character(aj$n_obs),
      showcase = fontawesome::fa("database"),
      theme = "info",
      p(sprintf("Predictores: %s", paste(aj$predictoras, collapse = " + ")))
    )
  })

  output$grafico_neumaticos <- plotly::renderPlotly({
    aj <- ajuste()
    base <- preparar_datos_neumaticos(datos())
    curva <- predecir_curva_degradacion(
      aj, seq_len(max(40, max(base$vueltas_stint, na.rm = TRUE)))
    )
    p <- plotly::plot_ly(base, x = ~vueltas_stint, y = ~tiempo_vuelta_s,
                         type = "scatter", mode = "markers",
                         marker = list(color = "rgba(77,163,255,.65)", size = 8),
                         name = "Vueltas green",
                         hovertemplate = "Vuelta de stint %{x}<br>%{y:.2f} s<extra></extra>")
    if (!all(is.na(curva$tiempo_predicho_s))) {
      p <- p |> plotly::add_lines(
        data = curva, x = ~vueltas_stint, y = ~tiempo_predicho_s,
        inherit = FALSE, line = list(color = "#ff6b35", width = 3),
        name = "Curva estimada",
        hovertemplate = "Vuelta de stint %{x}<br>%{y:.2f} s<extra>Estimada</extra>"
      )
    }
    formas <- list()
    caida <- vuelta_caida_rendimiento(aj, umbral_s = 1)
    if (!is.na(caida)) {
      formas <- list(list(type = "line", x0 = caida, x1 = caida,
                          y0 = min(base$tiempo_vuelta_s, na.rm = TRUE),
                          y1 = max(base$tiempo_vuelta_s, na.rm = TRUE),
                          line = list(color = "#2ecc71", dash = "dash", width = 2)))
    }
    p |> plotly::layout(
      title = list(text = "Degradación de neumáticos"),
      xaxis = list(title = "Vueltas del stint", gridcolor = "rgba(255,255,255,.08)"),
      yaxis = list(title = "Tiempo de vuelta (s)", gridcolor = "rgba(255,255,255,.08)"),
      paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = "#dee2e6"), hovermode = "closest",
      shapes = formas, margin = list(t = 50, b = 40, l = 60, r = 20)
    ) |>
      plotly::config(displaylogo = FALSE, responsive = TRUE)
  })

  output$grafico_tiempo_optimo <- plotly::renderPlotly({
    mp <- modelo_peso()
    peso <- if (is.na(mp$peso_auto_piloto_kg)) 1200 else mp$peso_auto_piloto_kg
    t_opt <- if (is.na(mp$tiempo_optimo_s)) tiempo_base() else mp$tiempo_optimo_s
    cargas <- sort(unique(pmin(c(reserva(), 25, 50, 75, 100), input$capacidad_l)))
    marcos <- lapply(cargas, function(carga) {
      stint <- seq_len(40)
      data.frame(
        vueltas_stint = stint,
        tiempo_s = tiempo_vuelta_modelo(
          carga, stint, peso, mp$densidad_gasolina_kg_l, mp$exponente_peso,
          reserva(), t_opt, mp$degradacion_s_vuelta
        ),
        carga = sprintf("%g l", carga),
        stringsAsFactors = FALSE
      )
    })
    datos_curvas <- do.call(rbind, marcos)
    plotly::plot_ly(datos_curvas, x = ~vueltas_stint, y = ~tiempo_s, color = ~carga,
                    type = "scatter", mode = "lines", line = list(width = 3),
                    hovertemplate = "Stint %{x} · %{fullData.name}<br>%{y:.2f} s<extra></extra>") |>
      plotly::layout(
        title = list(text = "Tiempo de vuelta óptimo (modelo)"),
        xaxis = list(title = "Vueltas del stint", gridcolor = "rgba(255,255,255,.08)"),
        yaxis = list(title = "Tiempo de vuelta (s)", gridcolor = "rgba(255,255,255,.08)"),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        font = list(color = "#dee2e6"), hovermode = "x unified",
        margin = list(t = 50, b = 40, l = 60, r = 20)
      ) |>
      plotly::config(displaylogo = FALSE, responsive = TRUE)
  })

  output$tabla_coeficientes <- renderTable({
    aj <- ajuste()
    if (is.null(aj$modelo)) {
      data.frame(Término = "—", "Coeficiente (s)" = aj$mensaje, check.names = FALSE)
    } else {
      coefs <- stats::coef(aj$modelo)
      data.frame(
        Término = names(coefs),
        "Coeficiente (s)" = round(unname(coefs), 4),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }
  }, striped = TRUE, hover = TRUE)

  output$texto_neumaticos <- renderUI({
    aj <- ajuste()
    if (is.null(aj$modelo)) {
      return(tags$p(class = "text-warning", aj$mensaje,
                    " Se necesitan al menos 10 vueltas green con los predictores disponibles."))
    }
    caida <- vuelta_caida_rendimiento(aj, umbral_s = 1)
    tags$div(
      tags$p(aj$mensaje),
      tags$div(
        class = "recomendacion",
        tags$strong("Recomendación: "),
        if (is.na(caida)) {
          "con el umbral de +1 s el neumático llega al final del stint sin caída crítica en 60 vueltas."
        } else {
          sprintf("el rendimiento cae +1 s hacia la vuelta %d del stint: planificar el cambio antes de ese punto.",
                  caida)
        }
      )
    )
  })

  output$tabla_resumen <- renderTable({
    r <- resumen_carrera(datos())
    data.frame(
      Indicador = c("Vueltas registradas", "Coches", "Mejor vuelta (s)",
                    "Tiempo total (m:ss)", "Consumo estimado (l/vuelta)",
                    "Temperatura media de pista (°C)", "Vueltas bajo SC/VSC"),
      Valor = c(r$n_vueltas, r$n_coches, round(r$mejor_vuelta_s, 3),
                formatear_tiempo(unname(r$tiempo_total_s[1])),
                ifelse(is.na(r$consumo_estimado_l_vuelta), "s/d",
                       round(r$consumo_estimado_l_vuelta, 3)),
                ifelse(is.na(r$temperatura_media_c), "s/d",
                       round(r$temperatura_media_c, 1)),
                r$vueltas_sc),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, striped = TRUE, hover = TRUE)

  output$descargar_pdf <- downloadHandler(
    filename = function() "informe-post-carrera.pdf",
    content = function(ruta_salida) {
      csv_temp <- tempfile(fileext = ".csv")
      utils::write.csv(datos(), csv_temp, row.names = FALSE)
      qmd <- normalizePath(file.path(raiz, "reports", "informe-post-carrera.qmd"),
                           winslash = "/", mustWork = TRUE)
      parametros <- list(
        laps_path = normalizePath(csv_temp, winslash = "/"),
        capacidad_l = input$capacidad_l,
        consumo_l_vuelta = consumo(),
        perdida_parada_s = input$perdida_parada_s,
        sc_cada_n_vueltas = input$sc_cada_n_vueltas,
        sc_duracion_media_vueltas = input$sc_duracion_media_vueltas,
        sc_penalizacion_s_por_vuelta = input$sc_penalizacion_s_por_vuelta,
        sc_factor_consumo = input$sc_consumo_pct / 100,
        perdida_parada_sc_s = input$perdida_parada_sc_s,
        reserva_l = reserva(),
        tiempo_extra_parada_s = extra_parada(),
        peso_auto_piloto_kg = modelo_peso()$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = modelo_peso()$densidad_gasolina_kg_l,
        exponente_peso = modelo_peso()$exponente_peso,
        tiempo_optimo_s = modelo_peso()$tiempo_optimo_s,
        degradacion_s_vuelta = modelo_peso()$degradacion_s_vuelta
      )
      salida <- file.path(normalizePath(tempdir(), winslash = "/"),
                          "informe-post-carrera.pdf")
      pdf <- tryCatch(
        render_informe_pdf(qmd, parametros = parametros, salida = salida),
        error = function(e) {
          showNotification(paste("No se pudo generar el PDF:", conditionMessage(e)),
                           type = "error", duration = 20)
          stop(e)
        }
      )
      file.copy(pdf, ruta_salida, overwrite = TRUE)
    }
  )
}

shinyApp(ui = ui, server = server)
