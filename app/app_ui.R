# UI de la app: sidebar con los parámetros compartidos y una pestaña por
# módulo (Estrategia, Neumáticos, Informe).

estilo_app <- shiny::tags$style(shiny::HTML("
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
  title = shiny::tags$span(fontawesome::fa("flag-checkered"),
                          "Race Strategy & Tyre Copilot"),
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

    shiny::p(class = "sidebar-title-custom", "Datos de entrada"),
    shiny::fileInput("archivo", NULL, buttonLabel = "Cargar CSV/XLSX...",
                     placeholder = "Sin archivo: se usa una demo",
                     accept = c(".csv", ".xlsx", ".xls")),
    shiny::selectInput("demo_sel", "Carrera de ejemplo (sin archivo)",
                       choices = stats::setNames(names(ETIQUETAS_DEMO), ETIQUETAS_DEMO),
                       selected = "sprint"),
    shiny::uiOutput("texto_fuente"),

    shiny::p(class = "sidebar-title-custom",
             fontawesome::fa("wrench"), " Tu plan de paradas"),
    mod_plan_ui("plan"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("reserva_l", "Margen de seguridad (l)",
                          value = CFG$reserva_l, min = 0, step = 0.5),
      shiny::numericInput("tiempo_extra_parada_s",
                          "Extra gomas/conductor (s)",
                          value = CFG$tiempo_extra_parada_s, min = 0, step = 1),
      fill = FALSE
    ),
    shiny::helpText("Margen de seguridad: mínimo de combustible al terminar cada ",
                    "vuelta para considerarla segura. No es un depósito aparte; ",
                    "súbelo si el consumo es variable o tienes pocos datos."),
    shiny::uiOutput("resumen_plan"),

    shiny::p(class = "sidebar-title-custom", "Coche y carrera"),
    shiny::uiOutput("selector_coche"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("capacidad_l", "Tanque (l)",
                          value = CFG$capacidad_l, min = 1, step = 1),
      shiny::numericInput("consumo_manual", "Consumo manual (l/vuelta)",
                          value = CFG$consumo_l_vuelta, min = 0.01, step = 0.05),
      fill = FALSE
    ),
    shiny::checkboxInput("usar_consumo_estimado", "Estimar consumo desde el CSV",
                         value = TRUE),
    shiny::uiOutput("texto_consumo_efectivo"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("vueltas_totales", "Vueltas de carrera",
                          value = 60, min = 1, step = 1),
      shiny::numericInput("perdida_parada_s", "Parada en verde (s)",
                          value = CFG$perdida_parada_s, min = 0, step = 1),
      fill = FALSE
    ),

    bslib::accordion(
      bslib::accordion_panel(
        "Modelo de rendimiento (peso y tiempo óptimo)",
        icon = fontawesome::fa("weight-scale"), open = FALSE,
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("peso_auto_piloto_kg", "Auto+piloto sin gasolina (kg)",
                              value = CFG$peso_auto_piloto_kg, min = 100, step = 10),
          shiny::numericInput("densidad_gasolina_kg_l", "Gasolina (kg/l)",
                              value = CFG$densidad_gasolina_kg_l, min = 0.5, max = 1, step = 0.01),
          fill = FALSE
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("tiempo_optimo_s", "Vuelta de referencia (s) · goma nueva",
                              value = NA_real_, min = 10, step = 0.1),
          shiny::numericInput("degradacion_s_vuelta", "Degradación (s/vuelta de stint)",
                              value = NA_real_, min = 0, step = 0.01),
          fill = FALSE
        ),
        shiny::numericInput("exponente_peso", "Exponente de peso (0.3 ≈ empírico)",
                            value = CFG$exponente_peso, min = 0, max = 1, step = 0.05),
        shiny::uiOutput("texto_masas"),
        shiny::helpText("Tiempo de vuelta ∝ (masa total / masa de referencia)^exponente ",
                        "+ degradación. La referencia es la vuelta con goma nueva y tanque ",
                        "vacío. Vacío = auto desde los datos (referencia = percentil 5 en ",
                        "verde; degradación = pendiente de la regresión de neumáticos).")
      ),
      bslib::accordion_panel(
        "Compuestos y cliffs",
        icon = fontawesome::fa("life-ring"), open = FALSE,
        shiny::checkboxGroupInput(
          "compuestos_disponibles", "Compuestos que llevas a la carrera",
          choices = c("Blandos" = "blando", "Medios" = "medio", "Duros" = "duro"),
          selected = c("blando", "medio", "duro")
        ),
        shiny::helpText("La sugerencia automática y los cliffs salen de estos presets ",
                        "(supuestos editables: blando rápido y frágil, duro lento y longevo)."),
        shiny::sliderInput("delta_blando_medio_s", "Delta blando → medio (s/vuelta)",
                           min = 0, max = 1.5, value = CFG$delta_blando_medio_s, step = 0.05),
        shiny::sliderInput("delta_blando_duro_s", "Delta blando → duro (s/vuelta)",
                           min = 0, max = 3, value = CFG$delta_blando_duro_s, step = 0.05),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("factor_degradacion_blando", "Degradación blando (× medio)",
                              value = CFG$factor_degradacion_blando, min = 0.5, max = 2.5, step = 0.05),
          shiny::numericInput("factor_degradacion_duro", "Degradación duro (× medio)",
                              value = CFG$factor_degradacion_duro, min = 0.2, max = 1.2, step = 0.05),
          fill = FALSE
        ),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput("cliff_blando_vueltas", "Cliff blando (vuelta del stint)",
                              value = CFG$cliff_blando_vueltas, min = 1, max = 80, step = 1),
          shiny::numericInput("cliff_medio_vueltas", "Cliff medio (vuelta del stint)",
                              value = CFG$cliff_medio_vueltas, min = 1, max = 80, step = 1),
          shiny::numericInput("cliff_duro_vueltas", "Cliff duro (vuelta del stint)",
                              value = CFG$cliff_duro_vueltas, min = 1, max = 80, step = 1),
          fill = FALSE
        ),
        shiny::helpText("El medio es la referencia (offset 0): blando = −delta a medio; ",
                        "duro = delta a duro − delta a medio. Típico: blando→medio ",
                        "0.1-0.4 s; blando→duro 1-1.5 s según circuito.")
      )
    ),

    shiny::p(class = "sidebar-title-custom", "Safety Car"),
    shiny::numericInput("sc_cada_n_vueltas", "SC: 1 neutralización cada (vueltas)",
                        value = CFG$sc_cada_n_vueltas, min = 1, max = 10000, step = 10),
    shiny::uiOutput("texto_sc_derivado"),
    bslib::accordion(
      bslib::accordion_panel(
        "Safety Car avanzado",
        icon = fontawesome::fa("car-burst"), open = FALSE,
        shiny::numericInput("sc_duracion_media_vueltas", "Duración media del SC (vueltas)",
                            value = CFG$sc_duracion_media_vueltas, min = 1, max = 12, step = 0.5),
        shiny::numericInput("sc_penalizacion_s_por_vuelta", "Penalización por vuelta bajo SC (s)",
                            value = CFG$sc_penalizacion_s_por_vuelta, min = 0, step = 1),
        shiny::sliderInput("sc_consumo_pct", "Consumo bajo SC (% del normal)",
                           min = 10, max = 100, value = 100 * CFG$sc_factor_consumo),
        shiny::numericInput("perdida_parada_sc_s", "Pérdida por parada bajo SC (s)",
                            value = CFG$perdida_parada_sc_s, min = 0, step = 1),
        shiny::helpText("La parada se cobra a la pérdida bajo SC si la vuelta de la ",
                        "parada (o la siguiente) es de SC: esa es la ventana estratégica.")
      )
    ),

    shiny::p(class = "sidebar-title-custom", "Cálculo"),
    shiny::selectInput("n_sim_mc", "N.º de simulaciones por escenario",
                       choices = stats::setNames(
                         CFG$n_sim_opciones,
                         sprintf("%d simulaciones", CFG$n_sim_opciones)
                       ),
                       selected = CFG$n_sim),
    shiny::helpText("Dataset mínimo: carrera_id, coche, vuelta, tiempo_vuelta_s. ",
                    "El resto de columnas es opcional."),

    bslib::accordion(
      bslib::accordion_panel(
        "Ayuda rápida",
        icon = fontawesome::fa("circle-question"), open = FALSE,
        shiny::tags$ol(
          class = "small",
          shiny::tags$li("Carga un CSV/XLSX o elige una demo sintética arriba."),
          shiny::tags$li("Ajusta tanque, consumo y tu plan de paradas: el combustible se recalcula solo."),
          shiny::tags$li("Pulsa «Recalcular simulación» para el riesgo y descarga el PDF en «Informe».")
        ),
        shiny::downloadButton("descargar_plantilla", "Descargar plantilla CSV",
                              class = "btn-outline-secondary btn-sm")
      ),
      bslib::accordion_panel(
        "Sesión (guardar / cargar)",
        icon = fontawesome::fa("floppy-disk"), open = FALSE,
        shiny::downloadButton("guardar_sesion", "Guardar sesión (.rds)",
                              class = "btn-outline-secondary btn-sm"),
        shiny::fileInput("archivo_sesion", NULL, buttonLabel = "Cargar sesión (.rds)...",
                         accept = ".rds"),
        shiny::helpText("Guarda los parámetros del panel y tu plan de paradas ",
                        "para reutilizarlos en otra sesión.")
      )
    )
  ),
  mod_estrategia_ui("estrategia"),
  mod_carrera_ui("carrera"),
  mod_neumaticos_ui("neumaticos"),
  mod_comparador_ui("comparador"),
  mod_informe_ui("informe")
)
