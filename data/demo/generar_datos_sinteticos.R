# Genera datos DEMO 100% sintéticos (no son datos de ningún equipo real).
# Ejecutar desde la raíz del repo:  Rscript data/demo/generar_datos_sinteticos.R
# - Sprint: 60 vueltas, paradas en la 20 y la 40, SC en vueltas 30-32.
# - Resistencia: 120 vueltas, 4 stints, 2 pilotos, repostajes y 2 SC.

dir.create(file.path("data", "demo"), showWarnings = FALSE, recursive = TRUE)

# --- Demo 1: carrera sprint -------------------------------------------------
set.seed(7)
n_vueltas <- 60
vueltas <- seq_len(n_vueltas)

tipo <- ifelse(vueltas <= 20, "blando", ifelse(vueltas <= 40, "medio", "blando"))
vueltas_stint <- c(seq_len(20), seq_len(20), seq_len(20))
es_sc <- vueltas %in% 30:32

temperatura <- round(28 + 2 * sin(vueltas / 9) + stats::rnorm(n_vueltas, 0, 0.4), 1)
tiempo <- 94 + 0.07 * vueltas_stint + 0.02 * (temperatura - 25) +
  ifelse(es_sc, c(0, 0, 28, 20, 12)[match(vueltas, c(29, 30, 31, 32, 33))], 0) +
  stats::rnorm(n_vueltas, 0, 0.25)
tiempo <- ifelse(is.na(tiempo), 94, tiempo)

consumo_real <- ifelse(es_sc, 1.0, 1.75)
combustible <- numeric(n_vueltas)
nivel <- 100
for (v in vueltas) {
  combustible[v] <- nivel
  nivel <- nivel - consumo_real[v]
  if (v %in% c(20, 40)) nivel <- 100  # repostaje en la parada
}

datos <- data.frame(
  carrera_id = "demo-sintetica-001",
  coche = "07",
  piloto = "sintetico",
  vuelta = vueltas,
  tiempo_vuelta_s = round(tiempo, 3),
  tiempo_acumulado_s = round(cumsum(tiempo), 3),
  combustible_l = round(combustible, 2),
  tipo_neumatico = tipo,
  presion_neumatico = round(1.45 + 0.02 * sin(vueltas / 5), 2),
  temperatura_pista = temperatura,
  flag = ifelse(es_sc, "SC", "green"),
  posicion = 5L,
  notas = ifelse(es_sc, "SC: no parar", ""),
  stringsAsFactors = FALSE
)

ruta <- file.path("data", "demo", "datos_sinteticos.csv")
utils::write.csv(datos, ruta, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("Escrito %s (%d vueltas, consumo real=%.2f l/vuelta)\n",
            ruta, nrow(datos), 1.75))

# --- Demo 2: resistencia con SC, degradación y cambio de piloto ------------
set.seed(11)
n2 <- 120L
v2 <- seq_len(n2)
paradas2 <- c(30L, 60L, 90L)
stint2 <- findInterval(v2 - 1L, paradas2) + 1L
vueltas_stint2 <- v2 - c(0L, paradas2)[stint2]
compuesto2 <- c("blando", "medio", "duro", "blando")[stint2]
piloto2 <- c("ana", "ana", "luis", "luis")[stint2]  # cambio de piloto en la parada 60
es_sc2 <- v2 %in% c(45:47, 88:89)
temp2 <- round(30 + 3 * sin(v2 / 15) + stats::rnorm(n2, 0, 0.5), 1)
degradacion2 <- c(0.09, 0.06, 0.04, 0.09)[stint2]
tiempo2 <- 101 + degradacion2 * vueltas_stint2 + 0.02 * (temp2 - 25) +
  ifelse(es_sc2, 25, 0) + stats::rnorm(n2, 0, 0.3)
consumo2 <- ifelse(es_sc2, 1.1, 1.85)
combustible2 <- numeric(n2)
nivel2 <- 100
for (v in v2) {
  combustible2[v] <- nivel2
  nivel2 <- nivel2 - consumo2[v]
  if (v %in% paradas2) nivel2 <- 100
}

datos2 <- data.frame(
  carrera_id = "demo-resistencia-001",
  coche = "12",
  piloto = piloto2,
  vuelta = v2,
  tiempo_vuelta_s = round(tiempo2, 3),
  tiempo_acumulado_s = round(cumsum(tiempo2), 3),
  combustible_l = round(combustible2, 2),
  tipo_neumatico = compuesto2,
  presion_neumatico = round(1.5 + 0.03 * sin(v2 / 7), 2),
  temperatura_pista = temp2,
  flag = ifelse(es_sc2, "SC", "green"),
  posicion = ifelse(v2 <= 60, 3L, 4L),
  notas = ifelse(es_sc2, "SC: mantenimiento", ""),
  stringsAsFactors = FALSE
)

ruta2 <- file.path("data", "demo", "datos_demo_resistencia.csv")
utils::write.csv(datos2, ruta2, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("Escrito %s (%d vueltas, 4 stints, 2 pilotos)\n", ruta2, nrow(datos2)))
