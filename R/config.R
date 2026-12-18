# Parámetros por defecto del proyecto en un único sitio.
#
# La app, el núcleo y el informe leen de aquí: así no hay copias del mismo
# número repartidas por varios archivos que acaben divergiendo. Los valores
# del bloque `params` del .qmd deben reflejar este archivo (Quarto necesita
# los literales en el YAML para poder renderizar desde la línea de comandos).
#
# Importante: config.R se carga ANTES que el resto del núcleo (ver
# cargar_nucleo.R), porque las funciones usan `CFG$...` como valor por defecto.

parametros_default <- function() {
  list(
    # Coche y combustible
    capacidad_l = 100,
    consumo_l_vuelta = 1.8,
    peso_auto_piloto_kg = 1200,
    densidad_gasolina_kg_l = 0.74,
    exponente_peso = 0.30,
    # Combustible de referencia del modelo de peso: la "vuelta de referencia"
    # se define con esta carga (0 = tanque vacío). NO usar la reserva: si la
    # masa de referencia cambia con el margen de seguridad, subir el margen
    # haría bajar los tiempos modelados (efecto contra-intuitivo).
    combustible_referencia_l = 0,
    max_consumo_l_vuelta = 50,      # descarta consumos imposibles al estimar

    # Paradas y estrategia
    perdida_parada_s = 25,
    perdida_parada_sc_s = 12,
    reserva_l = 0,
    tiempo_extra_parada_s = 0,
    max_paradas_plan = 6,          # slider «Tu plan de paradas»
    max_paradas_busqueda = 4,      # buscador automático
    escenarios_base = 1:3,         # escenarios equilibrados de la comparativa

    # Safety Car
    sc_cada_n_vueltas = 100,
    sc_duracion_media_vueltas = 3,
    sc_penalizacion_s_por_vuelta = 15,
    sc_factor_consumo = 0.6,
    sc_factor_degradacion = 0.2,    # bajo SC el desgaste de goma cae drásticamente

    # Simulación
    n_sim = 1000,
    semilla = 42,
    n_sim_opciones = c(500, 1000, 3000),

    # Compuestos (supuestos editables, no datos de fabricante)
    delta_blando_medio_s = 0.4,
    delta_blando_duro_s = 1.2,
    factor_degradacion_blando = 1.4,
    factor_degradacion_duro = 0.65,
    cliff_blando_vueltas = 18,
    cliff_medio_vueltas = 28,
    cliff_duro_vueltas = 40,
    salto_cliff_blando_s = 1.2,
    salto_cliff_medio_s = 1.0,
    salto_cliff_duro_s = 0.8,
    degradacion_cliff_blando_s_vuelta = 0.35,
    degradacion_cliff_medio_s_vuelta = 0.25,
    degradacion_cliff_duro_s_vuelta = 0.15,

    # Neumáticos / ingesta
    min_obs_regresion = 10,
    max_vueltas_curva = 60,

    # Duelo con el coche de delante y adelantamientos (supuestos editables:
    # sin datos de velocidad por curva no se pueden calibrar, solo exponer).
    delta_umbral_adelantamiento_s = 0.4,  # delta para 50% de pase por vuelta
    escala_adelantamiento_s = 0.15,       # sensibilidad de P(pase) al delta
    coste_aire_sucio_s = 0.25,            # tiempo perdido por vuelta pegado
    umbral_aire_sucio_s = 1.0,            # gap por debajo del cual entra aire sucio
    dificultad_pista = 0.7,               # 0.3 callejero ... 1.0 pista rápida
    umbral_pegado_s = 0.5,                # gap para considerarse «pegado»
    gap_por_posicion_s = 1.0,             # gap medio entre posiciones
    rival_desvio_s = 0.3,                 # incertidumbre del ritmo rival
    rival_desvio_vuelta_s = 0.15,         # variabilidad vuelta a vuelta del rival
    rival_paradas = 2,
    n_sim_duelo = 500,
    sc_agrupa_s_por_vuelta = 5,           # el pelotón se junta bajo SC
    sc_gap_objetivo_s = 1.0               # gap al que se agrupa bajo SC
  )
}

CFG <- parametros_default()

# Umbral de plausibilidad para detectar tiempos en milisegundos al ingerir.
# Una vuelta de más de una hora es imposible: por encima, asumimos ms.
CFG_UMBRAL_MS_S <- 3600

# Demos sintéticas incluidas (documentadas como sintéticas en el README).
rutas_demo <- function(raiz = ".") {
  c(
    "sprint" = file.path(raiz, "data", "demo", "datos_sinteticos.csv"),
    "resistencia" = file.path(raiz, "data", "demo", "datos_demo_resistencia.csv"),
    "duelo" = file.path(raiz, "data", "demo", "datos_demo_duelo.csv")
  )
}
etiquetas_demo <- c(
  "sprint" = "Sprint (60 v \u00b7 blando/medio/duro)",
  "resistencia" = "Resistencia (120 v \u00b7 2 pilotos, 3 gomas)",
  "duelo" = "Duelo entre 2 coches (60 v cada uno)"
)
