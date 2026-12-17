# MVP Brief: Race Strategy & Tyre Copilot (R + Shiny)

> Especificación técnica del primer entregable gratuito para un equipo de carreras.
> Regla del MVP: funciones con datos mínimos (tiempos de vuelta), sin sensores.

## 1. Objetivo del MVP

Recibir los tiempos de vuelta de una carrera y devolver, en minutos:

1. Un plan de paradas óptimo (combustible + ventanas de Safety Car).
2. Probabilidad de terminar cada escenario (Monte Carlo).
3. Curva de vida del neumático (regresión simple).
4. Un informe PDF listo para enviar al equipo.

## 2. Stack

- R 4.4+, `renv` para reproducibilidad.
- `tidyverse`, `shiny`, `bslib`, `plotly`, `tidymodels` (o `lm`/`mgcv`), `quarto`.
- `testthat` para tests de las funciones de estrategia.
- Opcional Python: `ldparser` si un equipo entrega logs MoTeC `.ld`.

## 3. Estructura del repositorio

```
race-strategy-copilot/
├── README.md
├── renv.lock
├── data/
│   ├── demo/                 # datos de simracing o públicos
│   └── templates/
│       └── laps_template.csv # plantilla para el equipo
├── R/
│   ├── load.R                # ingesta CSV/Excel → tibble normalizada
│   ├── fuel.R                # consumo, stint planner, cálculo de paradas
│   ├── strategy.R           # Monte Carlo de carrera
│   ├── tyres.R               # regresión de degradación
│   └── report.R              # generación del informe
├── app/
│   └── app.R                 # Shiny: 3 vistas
├── reports/
│   └── informe-post-carrera.qmd
└── tests/
    └── testthat/
```

## 4. Modelo de datos mínimo (laps_template.csv)

| columna | tipo | obligatorio | descripción |
|---|---|---|---|
| carrera_id | texto | sí | identificador de la carrera |
| coche | texto | sí | número o nombre del coche |
| piloto | texto | no | piloto de la vuelta |
| vuelta | entero | sí | número de vuelta |
| tiempo_vuelta_s | decimal | sí | tiempo de vuelta en segundos |
| tiempo_acumulado_s | decimal | no | se calcula si falta |
| combustible_l | decimal | no | litros al inicio de la vuelta |
| tipo_neumatico | texto | no | seco / lluvia / compuesto |
| presion_neumatico | decimal | no | presión media (bar) |
| temperatura_pista | decimal | no | °C |
| flag | texto | no | green / SC / VSC / FCY / red |
| posicion | entero | no | posición en pista |
| notas | texto | no | comentarios del ingeniero |

## 5. Las 3 vistas de la app

1. **Estrategia**
   - Inputs: capacidad del tanque, consumo medio (l/vuelta o l/h), pérdida de tiempo en parada, duración de la carrera.
   - Outputs: tabla de escenarios (1, 2 o 3 paradas), gráfico de combustible restante por vuelta, ventana de parada con probabilidad de Safety Car.
2. **Neumáticos**
   - Regresión `tiempo_vuelta ~ vueltas_stint + temperatura + combustible` (con datos disponibles).
   - Output: curva de degradación, vuelta estimada de caída de rendimiento, recomendación de cambio.
3. **Informe**
   - Botón "Generar PDF" (Quarto) con: resumen de carrera, plan propuesto, riesgo estimado, gráficos y notas para el ingeniero.

## 6. Monte Carlo de carrera (núcleo)

```
para cada simulación (1000 por escenario):
    muestrear duración de SC/VSC (histórico o input)
    muestrear consumo por vuelta (media ± desvío estimado)
    simular carrera vuelta a vuelta aplicando plan de paradas
    registrar: posición final, paradas usadas, riesgo de combustible
agregar: probabilidad de acabar, percentil de tiempo total, riesgo de quedarse sin combustible
```

Criterios de aceptación:

- [ ] Con un CSV de demo, la app corre sin errores y genera el PDF.
- [ ] El plan de combustible nunca deja el tanque negativo en el escenario medio.
- [ ] Los tests cubren: cálculo de paradas, consumo, regresión con datos faltantes.
- [ ] README en español con capturas y vídeo de 2 minutos.
- [ ] `renv::restore()` reproduce el entorno en otra máquina.

## 7. Datos de demo para la semana 1

- Exportaciones de simracing (ACC/iRacing) o una carrera de Speedhive.
- Si no hay datos reales aún: generar un CSV sintético realista con `simstudy`/script
  propio y documentarlo como sintético.
- La plantilla `laps_template.csv` es lo que se le pide al equipo (mínimo: tiempos de vuelta).

## 8. Roadmap

| Fase | Alcance |
|---|---|
| MVP (semanas 1-2) | 3 vistas + informe PDF + demo |
| Piloto (semanas 6-8) | Parsers para los formatos que entregan los equipos (Excel, CSV, MoTeC .ld) |
| v2 | Telemetría completa (CAN, MoTeC, AiM) + comparador de pilotos por curva |
| v3 | Modelo de degradación con más features + optimización de setup |

## 9. Riesgos y mitigaciones

- **Datos insuficientes**: el MVP funciona con solo tiempos de vuelta; los sensores son extras.
- **Desconfianza del equipo**: NDA + entregable por carrera + cero costo + código abierto propio.
- **Falta de tiempo del equipo**: informes cortos (1 página) y llamadas de 30 min máximo.
- **Confundir voluntariado con trabajo encubierto**: acuerdo escrito que aclara que es gratuito,
  con crédito y referencia como única contraprestación.
