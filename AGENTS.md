# AGENTS.md

## Estado actual

- MVP completo y verificado: núcleo en `R/` (solo R base + `stats`/`utils`/`tools`), app Shiny modular en `app/` (`app.R` arranca, `app_ui.R`/`app_server.R` y `mod_plan/estrategia/neumaticos/comparador/informe.R`), tests `testthat` del núcleo y de integración de la app en verde, tres demos sintéticas en `data/demo/` (sprint, resistencia y duelo de dos coches), plantilla en `data/templates/laps_template.csv`, informe en `reports/informe-post-carrera.qmd` (PDF OK) y `README.md` en español. Repo con git y CI (`.github/workflows/ci.yml`); `renv` en estado consistente (`snapshot.type = "all"`). Vídeo de 2 min pendiente (capturas en `docs/capturas/`).
- Arquitectura y decisiones vigentes (no revertirlas sin motivo): `R/cargar_nucleo.R` es el loader único (app, tests e informe); `R/config.R` centraliza TODOS los defaults (`CFG`) y las funciones los usan como valores por defecto; `R/fuel.R` tiene la ÚNICA trayectoria de combustible (`niveles_combustible()`), compartida por plan determinista, resumen y simulación; `R/plan.R` construye el plan desde la UI de forma pura (`construir_plan()`); `R/simulation.R` y `R/strategy_search.R` separan simulación de búsqueda de estrategia; la app comparte `parametros()` entre módulos y la clave de caché del Monte Carlo se DERIVA de ella (`clave_mc`), no se enumeran inputs a mano.
- Recálculo híbrido: determinista en vivo; simulación de escenarios (Monte Carlo por dentro; en UI/README/PDF se llama «simulación de escenarios») solo con el botón `recalcular_mc` + aviso de desactualizado. No volver a auto-recalcularla en cada cambio.
- Reglas de UI que costó aprender: las tarjetas de gráficos necesitan `fill = FALSE`; los inputs dinámicos del plan se leen con `isolate()` al renderizar y su estado vive en el módulo (`reactiveValues`), no en el servidor global; `updateRadioButtons`/`updateSelectInput` usan `selected=`, no `value=`.
- El informe se genera en segundo plano con `callr` (si falta, en primer plano) y Quarto; la app pasa los datos por RDS y la raíz del repo como parámetro.
- `CHANGELOG.md` resume los cambios, `docs/decisiones.md` las decisiones de arquitectura y `docs/roadmap.md` lo pendiente y las propuestas. `MVP-BRIEF.md` es la especificación vigente del primer entregable; `PLAN.md` es contexto estratégico/outreach (no implementar su lista de ideas como si fuera alcance).
- En esta máquina, R 4.6.2 va instalado en `C:\Program Files\R\R-4.6.2` (librería del sistema no escribible): los paquetes CRAN viven en `%LOCALAPPDATA%\R\win-library\4.6`; exportar `R_LIBS_USER` a esa ruta si un `Rscript` no encuentra `shiny`/`testthat`/`knitr` antes de correr `renv::restore()`. El instalador de R (winget) **no añade `Rscript` al PATH**: está añadido al PATH de usuario (efecto en terminales nuevas) y `correr-app.ps1` lo resuelve por sesión. Los comandos de README/tests van desde la raíz del repo (ahí carga `.Rprofile`/`renv`), nunca desde `app\`.

## Alcance del MVP (no desviarse)

- Proyecto: Race Strategy & Tyre Copilot (R + Shiny). Debe funcionar **solo con tiempos de vuelta**, sin sensores; todo sensor/columna extra es opcional y debe degradar con gracia.
- Entregables: plan de paradas/combustible, Monte Carlo de carrera (1000 sims/escenario: duración SC/VSC, consumo/lap, probabilidad de acabar y riesgo de quedarse sin combustible), regresión de degradación de neumáticos e informe PDF (Quarto).
- Fuera del MVP (roadmap v2/v3 o ideas de `PLAN.md`): telemetría CAN/MoTeC/AiM, segmentación GPS, mantenimiento predictivo, comparador por curva. Python solo si hace falta parser para `.ld` en fase piloto, no en el MVP.

## Estructura actual (MVP-BRIEF §3)

```text
R/  cargar_nucleo.R config.R load.R fuel.R plan.R simulation.R race.R strategy_search.R tyres.R report.R
app/  app.R app_ui.R app_server.R mod_plan.R mod_estrategia.R mod_carrera.R mod_neumaticos.R mod_comparador.R mod_informe.R
data/demo/  data/templates/laps_template.csv
reports/informe-post-carrera.qmd
tests/testthat/  (+ tests/testthat.R)
.github/workflows/ci.yml
```

## Datos

- Nombres de columnas en español, snake_case. Obligatorias en `laps_template.csv`: `carrera_id`, `coche`, `vuelta`, `tiempo_vuelta_s`. El resto (`piloto`, `combustible_l`, `tipo_neumatico`, `presion_neumatico`, `temperatura_pista`, `flag`, `posicion`, `tiempo_acumulado_s`, `notas`) es opcional: calcular `tiempo_acumulado_s` si falta y ajustar modelos a los datos disponibles.
- Regresión de neumáticos prevista: `tiempo_vuelta ~ vueltas_stint + temperatura + combustible`, usando solo predictores presentes.
- Datos demo: simracing (ACC/iRacing) o Speedhive públicos; si son sintéticos, generarlos y **documentarlos como sintéticos**, nunca como datos reales.
- Nunca commitear datos reales de un equipo ni pedir setups/datos de piloto al inicio. NDA/acuerdo escrito antes de recibir datos (`PLAN.md` §8); publicar solo el método, nunca sus datos.

## Stack y comandos (una vez creado el scaffold)

- R 4.4+, `renv`, `tidyverse`, `shiny`, `bslib`, `plotly`, `tidymodels` (o `lm`/`mgcv`), `quarto`, `testthat`.
- `renv::restore()` debe reproducir el entorno; mantener `renv.lock` actualizado al añadir paquetes.
- Verificación esperada al implementar: tests de paradas, consumo y regresión con datos faltantes → app sin errores con CSV demo → PDF generado. Ejecutar app: `Rscript -e "shiny::runApp('app')"`; tests: `Rscript -e "testthat::test_dir('tests/testthat')"`; informe: `quarto render reports/informe-post-carrera.qmd`.
- Criterio duro: el plan de combustible nunca deja el tanque negativo en el escenario medio.
- La ruta del repo lleva espacios (`proyectos de carreras`): entrecomillar rutas en shell (PowerShell/Windows).

## Idioma y tono

- Español en README, UI Shiny, informes y nombres de dominio (§ arriba); el README final es en español con capturas.
