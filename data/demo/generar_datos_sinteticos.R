# Genera datos DEMO 100% sintéticos (no son datos de ningún equipo real).
# Ejecutar desde la raíz del repo:  Rscript data/demo/generar_datos_sinteticos.R
# Carrera simulada: 60 vueltas, paradas en la 20 y la 40, SC en vueltas 30-32.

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
dir.create(dirname(ruta), showWarnings = FALSE, recursive = TRUE)
utils::write.csv(datos, ruta, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("Escrito %s (%d vueltas, consumo real=%.2f l/vuelta)\n",
            ruta, nrow(datos), 1.75))
