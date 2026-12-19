# Race Strategy & Tyre Copilot (R + Shiny)

Herramienta gratuita para equipos de carreras: recibe los tiempos de vuelta
de una carrera y devuelve un plan de paradas/combustible, riesgo estimado por
simulación de escenarios, curva de degradación de neumáticos e informe PDF. Funciona con
**solo tiempos de vuelta**; los sensores son opcionales.

> Estado: v0.2.0 (`racestrategy` + Shiny modular). Tests del núcleo y de
> integración de la app en verde en CI (`.github/workflows/ci.yml`).
> **Manual de usuario:** [docs/manual-de-usuario.pdf](docs/manual-de-usuario.pdf)
> (instalación, estructura CSV/XLSX y guía de uso paso a paso).
> Cambios recientes en `CHANGELOG.md` y decisiones de arquitectura en
> `docs/decisiones.md`.

## Datos de demo (sintéticos)

Hay dos carreras **100% sintéticas** para probar la herramienta sin datos de un
equipo, elegibles en la app («Carrera de ejemplo»):

- `data/demo/datos_sinteticos.csv`: sprint de 60 vueltas, coche 07, paradas en
  20 y 40, SC en 30-32.
- `data/demo/datos_demo_resistencia.csv`: resistencia de 120 vueltas, 4 stints
  con tres compuestos, dos pilotos y dos neutralizaciones.
- `data/demo/datos_demo_duelo.csv`: dos coches (03 y 21) con pilotos distintos
  en la misma carrera, para probar el selector y el comparador.

Se regeneran con:

```powershell
Rscript data/demo/generar_datos_sinteticos.R
```

Ambos archivos están generados por script y **no contienen datos de ningún
equipo real**.

## Formato de entrada

CSV (o XLSX con el paquete `readxl`) con columnas en español. Mínimo absoluto:
`vuelta` y `tiempo_vuelta_s` (si faltan `carrera_id` o `coche`, se completan
automáticamente). Opcionales: `carrera_id`, `coche`, `tiempo_acumulado_s`
(se calcula si falta), `combustible_l`, `tipo_neumatico`, `temperatura_pista`,
`presion_neumatico`, `flag`, `posicion`, `piloto`, `notas`. Plantilla lista
con filas de ejemplo en `data/templates/laps_template.csv`.

La ingesta tolera lo que exportan las herramientas reales: encabezados en
inglés (`lap`, `lap_time`, `car`, `driver`, `fuel`, `tire`...), tiempos en
formato `m:ss.xxx`, `mm:ss,xxx` o `hh:mm:ss.xxx` (Speedhive/Alkamel/iRacing/ACC),
CSV con `;` o tabulador, coma decimal (`58,25`), BOM/Latin-1 y tiempos en
milisegundos. Además detecta automáticamente vueltas de boxes (`flag` pit/box
o saltos anómalos de tiempo sin sensores) para no contaminar consumo ni
degradación. Rechaza con mensaje claro vueltas `< 1`, tiempos `<= 0` y
vueltas duplicadas. Si el archivo trae varios coches o carreras, la app
muestra un selector para elegir cuál analizar.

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

# 2) Tests del núcleo + integración de la app (los de app se saltan sin shiny)
Rscript -e "testthat::test_dir('tests/testthat')"
#    o, equivalente:
Rscript tests/testthat.R

# 3) App Shiny (demo sintética por defecto; botón para cargar tu CSV)
Rscript -e "shiny::runApp('app')"

# 4) Informe PDF con los datos demo
quarto render reports/informe-post-carrera.qmd --to pdf
```

Las 5 vistas: **Estrategia** (escenarios de 1-3 paradas + simulación de riesgo y
combustible restante por vuelta, con exportación de la comparativa y del plan a
CSV), **Carrera** (duelo con el coche de delante: probabilidad de adelantar,
aire sucio, undercut y solver de cuánto ritmo falta para ganar posiciones),
**Neumáticos** (regresión `tiempo_vuelta ~ vueltas_stint + temperatura +
combustible` con los datos disponibles, más consistencia del piloto, resumen por
stint y tiempos por vuelta con el SC sombreado), **Comparador** (ritmo,
consistencia y distribución de tiempos por coche/piloto, con la tabla de stints
de todos los participantes) e **Informe** (resumen y descarga del PDF). En el
panel izquierdo, «Ayuda rápida» resume los tres pasos y permite descargar la
plantilla de entrada; «Sesión» guarda y restaura los parámetros y el plan en un
`.rds`; las secciones avanzadas (modelo de rendimiento, compuestos y SC) están en
acordeones para no saturar.

**Safety Car:** se parametriza por frecuencia, no por "% de carrera":
"1 neutralización cada N vueltas" (tasa por vuelta). De ahí se deriva la
probabilidad de al menos un SC en la carrera, y pueden ocurrir varios. En
el acordeón avanzado van duración media, penalización por vuelta, consumo
bajo SC y pérdida reducida por parar bajo SC (la ventana estratégica).

**Tu plan de paradas:** ajusta el número de paradas (0-6), la vuelta de
cada una y el repostaje de tu plan (tanque lleno, **justo por stint** —solo
lo que necesita el siguiente stint + margen de seguridad, para llegar a cada
parada y a meta casi en vacío— o litros manuales por parada), más el margen
de seguridad y el tiempo extra por parada (gomas/conductor). El margen no es
un depósito aparte: es el mínimo de combustible al terminar cada vuelta para
considerarla segura (la simulación lo usa para decidir si un escenario
«acaba»). El panel muestra el consumo en uso; al editar el consumo manual se
desactiva la estimación del CSV. Se ve como fila «Personalizado» en la
comparativa y como trayectoria blanca en el gráfico —si se queda sin
gasolina, la trayectoria se dibuja bajo cero para ver dónde se seca, el
resumen lo marca no factible y desaparece del gráfico de barras—; también
dispara el aviso de desactualizado hasta recalcular la simulación.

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
`referencia × (masa total / masa de referencia)^exponente + degradación × (vuelta de stint − 1)`,
con `masa total = peso auto+piloto + litros × densidad` y `masa de referencia`
la del tanque vacío (independiente del margen de seguridad). Así, cargar menos
combustible (stints más ligeros) se traduce en tiempo, y el gráfico de
barras compara el tiempo total de cada estrategia. Referencia y degradación se
auto-estiman de los datos si se dejan vacíos (percentil 5 en verde y
pendiente de la regresión, respectivamente); el peso (1200 kg), la densidad
(0.74 kg/l) y el exponente (0.3) son ajustables en el panel.

**Carrera (adelantar):** el modelo es en tiempo, no espacial. El gap al coche
de delante evoluciona con el ritmo de cada uno (y las paradas); cerca del rival
se paga un coste de aire sucio y, pegado, se intenta el pase con
`P = logística((delta_efectivo − umbral) / escala) × dificultad de pista`.
Así, un plan «más rápido» que no logra pasar no sale mejor: queda atrapado.
El Safety Car entra en el duelo con los parámetros del panel izquierdo:
agrupa el pelotón, abarata la parada y no permite pases en pista (sí ganar
la posición en boxes). La pestaña muestra el gap por vuelta, la sensibilidad
de P(adelantar) al delta, y un solver que encadena un duelo por posición
ganada y busca por bisección el ritmo extra necesario para tu posición
objetivo y confianza. Todos los parámetros (umbral, aire sucio, dificultad)
son supuestos editables: sin datos de velocidad por curva no se pueden
calibrar. El informe PDF incluye también el resumen del duelo.

**Recálculo:** lo determinista (combustible, neumáticos, informe) se
actualiza solo al cambiar un dato. La simulación de escenarios es bajo demanda
(botón «Recalcular simulación»): si cambias parámetros, el aviso marca
los resultados como desactualizados hasta recalcular. Las simulaciones
por escenario son configurables (500/1000/3000) y la tabla muestra el
intervalo de confianza del 95% de «probabilidad de acabar»; los tiempos
(mediana y P90) se resumen solo sobre las simulaciones que terminan, no
mezclando abandonos.

**Informe:** descarga instantánea en **HTML autocontenido** (sin necesidad de
Quarto ni LaTeX) o generación en **PDF** con Quarto en segundo plano (`callr`)
desde `reports/informe-post-carrera.qmd`; ambos incluyen tu plan personalizado
y el resumen del duelo.

## Despliegue en contenedor (Docker / Hugging Face Spaces)

El proyecto incluye `DESCRIPTION`, `NAMESPACE`, `Dockerfile` y `.dockerignore`
para publicar la app Shiny sin instalar R manualmente:

```powershell
docker build -t race-strategy-copilot .
docker run -p 7860:7860 race-strategy-copilot
```

## Capturas

![Vista Estrategia con combustible por escenario](docs/capturas/estrategia.jpg)

![Vista Neumáticos con curva de degradación](docs/capturas/neumaticos.jpg)

Capturas con la demo sintética (`data/demo/datos_sinteticos.csv`).

## Estructura

| Ruta | Qué es |
|---|---|
| `R/cargar_nucleo.R` | Loader único del núcleo (complementa al paquete `racestrategy`) |
| `R/config.R` | Parámetros por defecto en un solo sitio (`CFG`) |
| `R/domain.R` | Constructores S3 (`coche_spec`, `sc_spec`, `circuito_spec`) y presets |
| `R/load.R` | Ingesta CSV/Excel → data.frame normalizada (alias, unidades, validación) |
| `R/fuel.R` | Consumo, trayectoria única de combustible y modelo de tiempo de vuelta |
| `R/plan.R` | Plan personalizado: validación, resumen y construcción pura |
| `R/simulation.R` | Simulación de escenarios (combustible + Safety Car) |
| `R/race.R` | Duelo con el coche de delante, adelantamiento y solver de ritmo |
| `R/strategy_search.R` | Presets de compuesto y buscador de estrategias |
| `R/tyres.R` | Regresión de degradación de neumáticos |
| `R/report.R` | Resumen de carrera, formato y render del informe con Quarto |
| `app/app.R` | Arranque de la app |
| `app/app_ui.R`, `app/app_server.R` | UI y estado compartido |
| `app/mod_plan.R` | Módulo del plan de paradas editable |
| `app/mod_estrategia.R` | Vista Estrategia (simulación, KPIs, gráficos, sugerencia) |
| `app/mod_carrera.R` | Vista Carrera (duelo, sensibilidad y solver de delta) |
| `app/mod_neumaticos.R` | Vista Neumáticos |
| `app/mod_comparador.R` | Vista Comparador (ritmo por coche/piloto) |
| `app/mod_informe.R` | Vista Informe (generación asíncrona del PDF) |
| `data/demo/`, `data/templates/` | Demo sintética y plantilla para equipos |
| `reports/informe-post-carrera.qmd` | Informe PDF |
| `tests/testthat/` | Tests del núcleo y de integración de la app |
| `.github/workflows/ci.yml` | CI: tests en cada push |

El núcleo (`R/`) usa solo R base (más `stats`/`utils`/`tools`), así los tests
corren sin instalar `tidyverse`; la app usa `shiny` + `bslib` + `plotly` +
`fontawesome`, el informe `callr` (opcional: sin él se renderiza en primer
plano) y los tests `testthat`.

## Reglas de trabajo (ver `PLAN.md` §8)

- Nunca commitear datos reales de un equipo; NDA/acuerdo escrito antes de
  recibirlos, y se publica solo el método, nunca sus datos.
- El plan de combustible del escenario medio nunca debe dejar el tanque
  negativo (cubierto por tests).
- Lo pendiente y las propuestas viven en `docs/roadmap.md`; las decisiones de
  arquitectura en `docs/decisiones.md`; los cambios, en `CHANGELOG.md`.
