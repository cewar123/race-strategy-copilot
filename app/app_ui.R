# UI de la app: sidebar con los parámetros compartidos y cinco vistas
# (Estrategia, Carrera, Neumáticos, Comparador, Informe).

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
  .btn-outline-light { color: #e9ecef; border-color: rgba(255,255,255,.35); }
  .btn-outline-light:hover { color: #181a1b; background-color: #e9ecef; border-color: #e9ecef; }
  .btn-outline-secondary { color: #dee2e6; border-color: rgba(255,255,255,.32); }
  /* Desplegables e inputs acordes al tema oscuro (evita cajas blancas) */
  .selectize-input, .form-select, .form-control {
    background-color: #212529 !important;
    color: #e9ecef !important;
    border-color: rgba(255,255,255,.22) !important;
  }
  .selectize-input > input, .selectize-input .item { color: #e9ecef !important; }
  .selectize-dropdown {
    background-color: #212529 !important;
    color: #e9ecef !important;
    border-color: rgba(255,255,255,.22) !important;
  }
  .selectize-dropdown .option { color: #e9ecef !important; }
  .selectize-dropdown .active {
    background-color: #ff6b35 !important;
    color: #ffffff !important;
  }
  .selectize-control.single .selectize-input:after {
    border-top-color: #ced4da !important;
  }
  .selectize-input.focus {
    border-color: #ff6b35 !important;
    box-shadow: 0 0 0 .15rem rgba(255,107,53,.28) !important;
  }
"))

ui <- bslib::page_navbar(
  title = shiny::tags$span(fontawesome::fa("flag-checkered"),
                          "Race Strategy & Tyre Copilot"),
  theme = bslib::bs_theme(
    bootswatch = "darkly", primary = "#ff6b35",
    base_font = "system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif"
  ),
  selected = "Estrategia",
  window_title = "Race Strategy & Tyre Copilot",
  header = estilo_app,
  sidebar = bslib::sidebar(
    title = "Configura tu carrera",
    open = "always",

    shiny::p(class = "sidebar-title-custom", "1 · Tus datos"),
    shiny::fileInput("archivo", NULL, buttonLabel = "Subir tiempos...",
                     placeholder = "Ningún archivo (usando ejemplo)",
                     accept = c(".csv", ".xlsx", ".xls")),
    shiny::helpText("CSV o Excel con tus tiempos de vuelta. Basta con dos columnas: ",
                    "número de vuelta y tiempo (p. ej. 1:32.450)."),
    shiny::uiOutput("ui_limpiar_archivo"),
    shiny::uiOutput("ui_demo_sel"),
    shiny::uiOutput("texto_fuente"),
    shiny::downloadButton("descargar_plantilla", "Descargar plantilla CSV",
                          class = "btn-outline-light btn-sm w-100 mb-2"),

    shiny::p(class = "sidebar-title-custom", "2 · Tipo de coche"),
    shiny::selectInput(
      "preset_categoria", "Rellenar valores típicos de una categoría",
      choices = c(
        "No, prefiero ponerlos yo" = "",
        stats::setNames(
          names(PRESETS_CATEGORIA),
          vapply(PRESETS_CATEGORIA, function(x) x$nombre, character(1))
        )
      ),
      selected = ""
    ),

    shiny::p(class = "sidebar-title-custom", "3 · La carrera y el coche"),
    shiny::uiOutput("selector_coche"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("vueltas_totales", "Vueltas totales",
                          value = 60, min = 1, step = 1),
      shiny::numericInput("capacidad_l", "Tamaño del tanque (litros)",
                          value = CFG$capacidad_l, min = 1, step = 1),
      fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("combustible_inicial_l", "Litros al salir",
                          value = CFG$capacidad_l, min = 1, step = 1),
      shiny::numericInput("consumo_manual", "Gasto por vuelta (litros)",
                          value = CFG$consumo_l_vuelta, min = 0.01, step = 0.05),
      fill = FALSE
    ),
    shiny::checkboxInput("usar_consumo_estimado",
                         "Calcular el gasto con mis datos (si traen columna de gasolina)",
                         value = TRUE),
    shiny::uiOutput("texto_consumo_efectivo"),

    shiny::p(class = "sidebar-title-custom",
             fontawesome::fa("wrench"), " 4 · Tu plan de paradas"),
    mod_plan_ui("plan"),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::numericInput("perdida_parada_s", "Tiempo perdido al entrar a boxes (s)",
                          value = CFG$perdida_parada_s, min = 0, step = 1),
      shiny::numericInput("tiempo_extra_parada_s",
                          "Segundos extra (cambio de gomas o piloto)",
                          value = CFG$tiempo_extra_parada_s, min = 0, step = 1),
      fill = FALSE
    ),
    shiny::numericInput("reserva_l", "Gasolina mínima de seguridad (litros)",
                        value = CFG$reserva_l, min = 0, step = 0.5),
    shiny::helpText("Tiempo perdido en boxes: cuánto más lenta es la vuelta en la que ",
                    "paras, comparada con una vuelta normal (entrar, detenerte y salir). ",
                    "Gasolina mínima: nunca quieres bajar de esta cantidad; si el plan ",
                    "baja de ahí, se marca como arriesgado. Súbela si tu gasto varía mucho."),
    shiny::uiOutput("resumen_plan"),

    bslib::accordion(
      bslib::accordion_panel(
        "Avanzado · Peso del coche y ritmo",
        icon = fontawesome::fa("weight-scale"), open = FALSE,
        shiny::helpText("Un coche con más gasolina pesa más y es más lento, y las gomas ",
                        "pierden rendimiento con cada vuelta. Si dejas en blanco los dos ",
                        "campos de tiempo, se calculan solos con tus datos."),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("peso_auto_piloto_kg", "Peso coche + piloto, sin gasolina (kg)",
                              value = CFG$peso_auto_piloto_kg, min = 100, step = 10),
          shiny::numericInput("densidad_gasolina_kg_l", "Peso de 1 litro de gasolina (kg)",
                              value = CFG$densidad_gasolina_kg_l, min = 0.5, max = 1, step = 0.01),
          fill = FALSE
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("tiempo_optimo_s", "Mejor vuelta posible (s): gomas nuevas y tanque vacío",
                              value = NA_real_, min = 10, step = 0.1),
          shiny::numericInput("degradacion_s_vuelta", "Segundos que pierdes por vuelta por desgaste de gomas",
                              value = NA_real_, min = 0, step = 0.01),
          fill = FALSE
        ),
        shiny::numericInput("exponente_peso", "Sensibilidad al peso (0.3 es lo habitual)",
                            value = CFG$exponente_peso, min = 0, max = 1, step = 0.05),
        shiny::helpText("Sensibilidad al peso: cuánto se nota cada kilo extra en el ",
                        "cronómetro. 0 = el peso no importa; más alto = importa más."),
        shiny::uiOutput("texto_masas")
      ),
      bslib::accordion_panel(
        "Avanzado · Neumáticos",
        icon = fontawesome::fa("life-ring"), open = FALSE,
        shiny::checkboxGroupInput(
          "compuestos_disponibles", "¿Qué gomas tienes para esta carrera?",
          choices = c("Blandas" = "blando", "Medias" = "medio", "Duras" = "duro"),
          selected = c("blando", "medio", "duro")
        ),
        shiny::helpText("Las blandas son más rápidas pero duran menos; las duras al revés. ",
                        "Las medias son la referencia. Si no conoces estos valores, deja los ",
                        "que vienen: son aproximados y sirven para comparar estrategias."),
        shiny::sliderInput("delta_blando_medio_s", "¿Cuánto más rápida es la blanda que la media? (s/vuelta)",
                           min = 0, max = 1.5, value = CFG$delta_blando_medio_s, step = 0.05),
        shiny::sliderInput("delta_blando_duro_s", "¿Cuánto más rápida es la blanda que la dura? (s/vuelta)",
                           min = 0, max = 3, value = CFG$delta_blando_duro_s, step = 0.05),
        bslib::layout_columns(
          col_widths = c(6, 6),
          shiny::numericInput("factor_degradacion_blando", "La blanda se gasta... (veces la media)",
                              value = CFG$factor_degradacion_blando, min = 0.5, max = 2.5, step = 0.05),
          shiny::numericInput("factor_degradacion_duro", "La dura se gasta... (veces la media)",
                              value = CFG$factor_degradacion_duro, min = 0.2, max = 1.2, step = 0.05),
          fill = FALSE
        ),
        shiny::helpText("Ejemplo: 1.4 = la blanda se desgasta un 40 % más rápido que la media; ",
                        "0.65 = la dura se desgasta un 35 % más lento."),
        shiny::tags$p(class = "small mb-1 mt-2",
                      shiny::tags$strong("¿En qué vuelta las gomas «se caen»?"),
                      " A partir de esa vuelta pierden agarre de golpe y el tiempo empeora mucho."),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput("cliff_blando_vueltas", "Blanda",
                              value = CFG$cliff_blando_vueltas, min = 1, max = 80, step = 1),
          shiny::numericInput("cliff_medio_vueltas", "Media",
                              value = CFG$cliff_medio_vueltas, min = 1, max = 80, step = 1),
          shiny::numericInput("cliff_duro_vueltas", "Dura",
                              value = CFG$cliff_duro_vueltas, min = 1, max = 80, step = 1),
          fill = FALSE
        )
      )
    ),

    shiny::p(class = "sidebar-title-custom", "5 · Safety Car (coche de seguridad)"),
    shiny::numericInput("sc_cada_n_vueltas", "Sale un Safety Car, de media, cada... (vueltas)",
                        value = CFG$sc_cada_n_vueltas, min = 1, max = 10000, step = 10),
    shiny::helpText("Número más bajo = más Safety Cars. En circuitos urbanos o con muchos ",
                    "accidentes suele salir más a menudo."),
    shiny::uiOutput("texto_sc_derivado"),
    bslib::accordion(
      bslib::accordion_panel(
        "Avanzado · Safety Car",
        icon = fontawesome::fa("car-burst"), open = FALSE,
        shiny::numericInput("sc_duracion_media_vueltas", "¿Cuántas vueltas dura? (media)",
                            value = CFG$sc_duracion_media_vueltas, min = 1, max = 12, step = 0.5),
        shiny::numericInput("sc_penalizacion_s_por_vuelta", "Segundos más lenta cada vuelta tras el Safety Car",
                            value = CFG$sc_penalizacion_s_por_vuelta, min = 0, step = 1),
        shiny::sliderInput("sc_consumo_pct", "Gasolina que gastas detrás del Safety Car (% de lo normal)",
                           min = 10, max = 100, value = 100 * CFG$sc_factor_consumo),
        shiny::numericInput("perdida_parada_sc_s", "Tiempo perdido si paras durante el Safety Car (s)",
                            value = CFG$perdida_parada_sc_s, min = 0, step = 1),
        shiny::helpText("Parar con Safety Car en pista cuesta menos tiempo porque todos van ",
                        "despacio: por eso a veces conviene adelantar o retrasar la parada.")
      )
    ),

    shiny::p(class = "sidebar-title-custom", "6 · Precisión del cálculo"),
    shiny::selectInput("n_sim_mc", "Carreras simuladas por estrategia",
                       choices = stats::setNames(
                         CFG$n_sim_opciones,
                         c("500 (rápido)", "1000 (recomendado)", "3000 (más preciso, más lento)")
                       ),
                       selected = CFG$n_sim),
    shiny::helpText("La app «corre» la carrera muchas veces con Safety Cars y gasto ",
                    "variables al azar para estimar el riesgo de cada estrategia."),

    bslib::accordion(
      bslib::accordion_panel(
        "¿Cómo se usa?",
        icon = fontawesome::fa("circle-question"), open = FALSE,
        shiny::tags$ol(
          class = "small",
          shiny::tags$li("Sube tus tiempos de vuelta (o usa una carrera de ejemplo)."),
          shiny::tags$li("Elige el tipo de coche y revisa tanque, gasto y vueltas."),
          shiny::tags$li("Prepara tu plan de paradas: la app te dice si te alcanza la gasolina."),
          shiny::tags$li("En «Estrategia», pulsa «Recalcular simulación» para ver el riesgo."),
          shiny::tags$li("En «Informe», descarga el resumen para tu equipo.")
        ),
        shiny::tags$p(class = "small mb-0",
                      shiny::tags$strong("Glosario: "),
                      "stint = tramo entre dos paradas · SC = Safety Car · ",
                      "degradación = pérdida de rendimiento de las gomas.")
      ),
      bslib::accordion_panel(
        "Guardar o recuperar mi configuración",
        icon = fontawesome::fa("floppy-disk"), open = FALSE,
        shiny::downloadButton("guardar_sesion", "Guardar configuración",
                              class = "btn-outline-light btn-sm"),
        shiny::fileInput("archivo_sesion", NULL, buttonLabel = "Abrir configuración...",
                         accept = ".rds"),
        shiny::helpText("Guarda todos los valores de este panel y tu plan de paradas en ",
                        "un archivo para recuperarlos otro día.")
      )
    )
  ),
  mod_estrategia_ui("estrategia"),
  mod_carrera_ui("carrera"),
  mod_neumaticos_ui("neumaticos"),
  mod_comparador_ui("comparador"),
  mod_informe_ui("informe")
)
