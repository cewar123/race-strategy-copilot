# Race Strategy & Tyre Copilot (R + Shiny)

Herramienta gratuita para equipos de carreras: recibe los tiempos de vuelta
de una carrera y devuelve un plan de paradas/combustible, riesgo estimado por
simulación de escenarios, curva de degradación de neumáticos e informe PDF. Funciona con
**solo tiempos de vuelta**; los sensores son opcionales.

> Estado: MVP semana 1-2 (ver `MVP-BRIEF.md`). Vídeo de 2 minutos: pendiente.

## Datos de demo (sintéticos)

`data/demo/datos_sinteticos.csv` es **100% sintético** (60 vueltas, coche 07,
paradas en 20 y 40, SC en 30-32), generado por
`data/demo/generar_datos_sinteticos.R`:

```powershell
Rscript data/demo/generar_datos_sinteticos.R
```

## Formato de entrada

CSV (o XLSX con el paquete `readxl`) con columnas en español. Obligatorias:
`carrera_id`, `coche`, `vuelta`, `tiempo_vuelta_s`. Opcionales:
`tiempo_acumulado_s` (se calcula si falta), `combustible_l`, `tipo_neumatico`,
`temperatura_pista`, `presion_neumatico`, `flag`, `posicion`, `piloto`,
`notas`. Plantilla lista para rellenar en `data/templates/laps_template.csv`.

## Uso

Requisitos: R 4.4+ y Quarto (para el PDF; también hace falta LaTeX/TinyTeX).
**Todos los comandos van desde la raíz del repo** (`proyectos de carreras`),
no desde `app\`. Las rutas pueden llevar espacios: entrecomillar en PowerShell.

Si PowerShell dice que `Rscript` no se reconoce (el instalador de R no lo
añade al PATH), una sola vez por sesión:

```powershell
$env:PATH = "C:\Program Files\R\R-4.6.2\bin;" + $env:PATH
```

…o lanza la app con el script incluido (funciona desde cualquier carpeta):

```powershell
.\correr-app.ps1
```

```powershell
# 1) Restaurar el entorno desde renv.lock
Rscript -e "renv::restore()"

# 2) Tests del núcleo (paradas, consumo, simulación, regresión)
Rscript -e "testthat::test_dir('tests/testthat')"

# 3) App Shiny (demo sintética por defecto; botón para cargar tu CSV)
Rscript -e "shiny::runApp('app')"

# 4) Informe PDF con los datos demo
quarto render reports/informe-post-carrera.qmd --to pdf
```

Las 3 vistas: **Estrategia** (escenarios de 1-3 paradas + simulación de riesgo y
combustible restante por vuelta),
**Neumáticos** (regresión `tiempo_vuelta ~ vueltas_stint + temperatura +
combustible` con los datos disponibles) e **Informe** (resumen y descarga
del PDF).

**Safety Car:** se parametriza por frecuencia, no por "% de carrera":
"1 neutralización cada N vueltas" (tasa por vuelta). De ahí se deriva la
probabilidad de al menos un SC en la carrera, y pueden ocurrir varios. En
el acordeón avanzado van duración media, penalización por vuelta, consumo
bajo SC y pérdida reducida por parar bajo SC (la ventana estratégica).

**Tu plan de paradas:** ajusta el número de paradas (0-6), la vuelta de
cada una y el repostaje de tu plan (tanque lleno, **justo por stint** —solo
lo que necesita el siguiente stint + reserva, para llegar a cada parada y a
meta casi en vacío— o litros manuales por parada), más la reserva mínima de
seguridad y el tiempo extra por parada (gomas/conductor). El panel muestra
el consumo en uso; al editar el consumo manual se desactiva la estimación
del CSV. Se ve como fila «Personalizado» en la comparativa y como
trayectoria blanca en el gráfico —si se queda sin gasolina, la trayectoria
se dibuja bajo cero para ver dónde se seca, el resumen lo marca no factible
y desaparece del gráfico de barras—; también dispara el aviso de
desactualizado hasta recalcular la simulación.

**Sugerencia automática:** estilo F1 Manager, el buscador prueba
combinaciones de n.º de paradas × patrón (temprano/equilibrado/tardío) ×
repostaje × compuesto por stint, con caída abrupta (cliff) del neumático
tras su vuelta límite, y recomienda la más rápida predicha según tus datos.
Es una propuesta editable: «Usar la mejor estrategia» la vuelca a tu plan.
Los compuestos se parametrizan en el panel («Deltas y cliffs por
compuesto»): delta blando→medio y blando→duro en s/vuelta (el medio es la
referencia; valores típicos 0.1-0.4 y 1-1.5 según circuito), factor de
degradación relativo y vuelta de cliff por compuesto. El salto del cliff
sigue siendo un supuesto del código (`compuestos_predefinidos()`), no un
dato de fabricante.

**Peso y tiempo óptimo:** la vuelta se modela como
`óptimo × (masa total / masa con reserva)^exponente + degradación × (vuelta de stint − 1)`,
con `masa total = peso auto+piloto + litros × densidad`. Así, cargar menos
combustible (stints más ligeros) se traduce en tiempo, y el gráfico de
barras compara el tiempo total de cada estrategia. Óptimo y degradación se
auto-estiman de los datos si se dejan vacíos (percentil 5 en verde y
pendiente de la regresión, respectivamente); el peso (1200 kg), la densidad
(0.74 kg/l) y el exponente (0.3) son ajustables en el panel.

**Recálculo:** lo determinista (combustible, neumáticos, informe) se
actualiza solo al cambiar un dato. La simulación de escenarios es bajo demanda
(botón «Recalcular simulación»): si cambias parámetros, el aviso marca
los resultados como desactualizados hasta recalcular. Las simulaciones
por escenario son configurables (500/1000/3000).

## Capturas

![Vista Estrategia con combustible por escenario](docs/capturas/estrategia.jpg)

![Vista Neumáticos con curva de degradación](docs/capturas/neumaticos.jpg)

Capturas con la demo sintética (`data/demo/datos_sinteticos.csv`).

## Estructura

| Ruta | Qué es |
|---|---|
| `R/load.R` | Ingesta CSV/Excel → data.frame normalizada (calcula acumulado y stint) |
| `R/fuel.R` | Consumo estimado, stint planner y escenarios de paradas |
| `R/strategy.R` | Simulación de escenarios de carrera (combustible + Safety Car) |
| `R/tyres.R` | Regresión de degradación de neumáticos |
| `R/report.R` | Resumen de carrera y render del informe con Quarto |
| `app/app.R` | Shiny, 3 vistas |
| `data/demo/`, `data/templates/` | Demo sintética y plantilla para equipos |
| `reports/informe-post-carrera.qmd` | Informe PDF |
| `tests/testthat/` | Tests del núcleo |

El núcleo (`R/`) usa solo R base, así los tests corren sin instalar
`tidyverse`; la app usa `shiny` + `bslib` + `plotly` (gráficos interactivos
con comparativa de escenarios al pasar el cursor), y los tests `testthat`.

## Reglas de trabajo (ver `PLAN.md` §8)

- Nunca commitear datos reales de un equipo; NDA/acuerdo escrito antes de
  recibirlos, y se publica solo el método, nunca sus datos.
- El plan de combustible del escenario medio nunca debe dejar el tanque
  negativo (cubierto por tests).
