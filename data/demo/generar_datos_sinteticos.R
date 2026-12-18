# Genera datos DEMO 100% sintéticos (no son datos de ningún equipo real).
# Ejecutar desde la raíz del repo:  Rscript data/demo/generar_datos_sinteticos.R
# - Sprint: 60 vueltas, paradas en la 20 y la 40, SC en vueltas 30-32.
# - Resistencia: 120 vueltas, 4 stints, 2 pilotos, repostajes y 2 SC.
# - Duelo: 2 coches (03 y 21) con estrategias distintas (2 paradas vs 1 parada).

dir.create(file.path("data", "demo"), showWarnings = FALSE, recursive = TRUE)

# --- Demo 1: carrera sprint (3 compuestos: blando, medio, duro) -------------
set.seed(7)
n_vueltas <- 60
vueltas <- seq_len(n_vueltas)
paradas1 <- c(20L, 40L)

tipo <- ifelse(vueltas <= 20, "blando", ifelse(vueltas <= 40, "medio", "duro"))
offset1 <- ifelse(tipo == "blando", -0.45, ifelse(tipo == "medio", 0.0, 0.75))
deg1 <- ifelse(tipo == "blando", 0.095, ifelse(tipo == "medio", 0.06, 0.035))
vueltas_stint <- c(seq_len(20), seq_len(20), seq_len(20))
es_sc <- vueltas %in% 30:32
es_pit1 <- vueltas %in% paradas1

temperatura <- round(28 + 2 * sin(vueltas / 9) + stats::rnorm(n_vueltas, 0, 0.4), 1)
tiempo <- 94 + offset1 + deg1 * (vueltas_stint - 1) + 0.02 * (temperatura - 25) +
  ifelse(es_sc, c(0, 0, 28, 20, 12)[match(vueltas, c(29, 30, 31, 32, 33))], 0) +
  ifelse(es_pit1, 25, 0) +
  stats::rnorm(n_vueltas, 0, 0.25)
tiempo <- ifelse(is.na(tiempo), 94, tiempo)

consumo_real <- ifelse(es_sc, 1.0, 1.75)
combustible <- numeric(n_vueltas)
nivel <- 100
for (v in vueltas) {
  combustible[v] <- nivel
  nivel <- nivel - consumo_real[v]
  if (v %in% paradas1) nivel <- 100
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
  flag = ifelse(es_pit1, "pit", ifelse(es_sc, "SC", "green")),
  posicion = 5L,
  notas = ifelse(es_pit1, "Parada en boxes", ifelse(es_sc, "SC: no parar", "")),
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
offset2 <- c(-0.4, 0.0, 0.8, -0.4)[stint2]
piloto2 <- c("ana", "ana", "luis", "luis")[stint2]
es_sc2 <- v2 %in% c(45:47, 88:89)
es_pit2 <- v2 %in% paradas2
temp2 <- round(30 + 3 * sin(v2 / 15) + stats::rnorm(n2, 0, 0.5), 1)
degradacion2 <- c(0.09, 0.06, 0.04, 0.09)[stint2]
tiempo2 <- 101 + offset2 + degradacion2 * (vueltas_stint2 - 1) + 0.02 * (temp2 - 25) +
  ifelse(es_sc2, 25, 0) + ifelse(es_pit2, 28, 0) + stats::rnorm(n2, 0, 0.3)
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
  flag = ifelse(es_pit2, "pit", ifelse(es_sc2, "SC", "green")),
  posicion = ifelse(v2 <= 60, 3L, 4L),
  notas = ifelse(es_pit2, "Repostaje + cambio", ifelse(es_sc2, "SC: mantenimiento", "")),
  stringsAsFactors = FALSE
)

ruta2 <- file.path("data", "demo", "datos_demo_resistencia.csv")
utils::write.csv(datos2, ruta2, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("Escrito %s (%d vueltas, 4 stints, 2 pilotos)\n", ruta2, nrow(datos2)))

# --- Demo 3: duelo entre dos coches con estrategias distintas --------------
set.seed(23)
n3 <- 60L
v3 <- seq_len(n3)
es_sc3 <- v3 %in% 25:27
coches3 <- c("03", "21")
estrategias3 <- list(c(20L, 40L), c(30L))
compuestos3 <- list(c("blando", "medio", "blando"), c("medio", "duro"))

filas3 <- lapply(seq_along(coches3), function(i) {
  paradas3 <- estrategias3[[i]]
  stint3 <- findInterval(v3 - 1L, paradas3) + 1L
  vs3 <- v3 - c(0L, paradas3)[stint3]
  compuesto3 <- compuestos3[[i]][stint3]
  offset3 <- ifelse(compuesto3 == "blando", -0.4, ifelse(compuesto3 == "duro", 0.7, 0))
  es_pit3 <- v3 %in% paradas3
  temp3 <- round(27 + 2 * sin(v3 / 10) + stats::rnorm(n3, 0, 0.4), 1)
  tiempo3 <- c(92.5, 92.9)[i] + offset3 + c(0.06, 0.08)[i] * (vs3 - 1) +
    0.02 * (temp3 - 25) + ifelse(es_sc3, 18, 0) + ifelse(es_pit3, 25, 0) +
    stats::rnorm(n3, 0, c(0.25, 0.45)[i])
  consumo3 <- ifelse(es_sc3, 1.0, c(1.75, 1.68)[i])
  nivel3 <- 100
  comb3 <- numeric(n3)
  for (v in v3) {
    comb3[v] <- nivel3
    nivel3 <- nivel3 - consumo3[v]
    if (v %in% paradas3) nivel3 <- 100
  }
  data.frame(
    carrera_id = "demo-duelo-001",
    coche = coches3[i],
    piloto = c("ana", "luis")[i],
    vuelta = v3,
    tiempo_vuelta_s = round(tiempo3, 3),
    tiempo_acumulado_s = round(cumsum(tiempo3), 3),
    combustible_l = round(comb3, 2),
    tipo_neumatico = compuesto3,
    presion_neumatico = round(1.45 + 0.02 * sin(v3 / 5), 2),
    temperatura_pista = temp3,
    flag = ifelse(es_pit3, "pit", ifelse(es_sc3, "SC", "green")),
    posicion = ifelse(coches3[i] == "03", 1L, 2L),
    notas = ifelse(es_pit3, "Pit stop", ""),
    stringsAsFactors = FALSE
  )
})
datos3 <- do.call(rbind, filas3)
ruta3 <- file.path("data", "demo", "datos_demo_duelo.csv")
utils::write.csv(datos3, ruta3, row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("Escrito %s (%d vueltas, 2 coches)\n", ruta3, nrow(datos3)))
