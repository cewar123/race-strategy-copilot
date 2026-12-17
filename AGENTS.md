# AGENTS.md

## Estado actual

- Scaffold del MVP creado y verificado el 16/12/2026: núcleo en `R/` (solo R base), app Shiny en `app/app.R`, tests `testthat` en verde, demo sintética en `data/demo/datos_sinteticos.csv`, plantilla en `data/templates/laps_template.csv`, informe en `reports/informe-post-carrera.qmd` (render HTML y PDF OK, verificado 16/12/2026) y `README.md` en español. Todavía sin git; vídeo de 2 min pendiente (capturas ya guardadas en `docs/capturas/`, incrustadas en el README). UI rediseñada con `bslib::page_navbar` + KPIs + `plotly` (las tarjetas de gráficos necesitan `fill = FALSE` o el widget mide 0 de alto). SC parametrizado por frecuencia (`sc_tasa_por_vuelta`, UI: "1 cada N vueltas"; P(≥1) derivada, eventos múltiples posibles, parada bajo SC más barata). Recálculo híbrido: determinista en vivo, simulación de escenarios (Monte Carlo por dentro; en UI/README/PDF se llama «simulación de escenarios», sin decir Monte Carlo) solo con botón `recalcular_mc` + aviso de desactualizado (`clave_mc`/`ultima_clave_mc`) — no volver a auto-recalcularla en cada cambio. Plan personalizado editable en Estrategia (0-6 paradas, vuelta y litros por parada, reserva, extra por parada) vía `resumir_plan()` en `R/fuel.R` y `paradas=`/`repostajes_l=` en `simular_escenario_mc()`; los inputs dinámicos conservan lo tecleado salvo cambio de n.º de paradas/vueltas (`plan_ui_previo`) y se leen con `isolate()` al renderizar (si no, editar un campo recrea la UI y pierde foco/scroll). El combustible negativo se clampa a 0 en `tiempo_vuelta_modelo()` y los planes inviables se excluyen del gráfico de barras (su trayectoria sí se dibuja bajo cero). Modos de repostaje del plan: `lleno`/`justo` (helper `repostajes_para_plan()`)/`manual`; «justo» carga solo el siguiente stint + reserva. Al editar `consumo_manual` se desactiva `usar_consumo_estimado` (si no, el manual se ignora en silencio y recalcular parece no hacer nada). Modelo de vuelta por peso+neumáticos: `tiempo_vuelta_modelo()`/`tiempo_total_plan()` en `R/fuel.R`, integrado en la simulación (`tiempo_optimo_s`/`degradacion_s_vuelta`); óptimo/degradación vacíos = auto desde datos dentro de `modelo_peso()` (no con observer, para que el primer cálculo sea coherente). Gráfico de barras de tiempo total por estrategia en Estrategia y curvas por carga en Neumáticos. Buscador automático `buscar_estrategia_optima()` (en `R/strategy.R`): candidatos deterministas paradas×patrón×modo×compuesto/stint con cliff (`compuestos_predefinidos()` supuestos; `tiempo_vuelta_modelo()` acepta offset/cliff por stint vía `compuestos=`); la UI recomienda el top-3 y «Usar» aplica slider/radio/laps/compuestos (ojo: `updateRadioButtons`/`updateSelectInput` usan `selected=`, no `value=`). Deltas/factores/cliffs por compuesto son editables en UI (`params_compuestos()`: delta blando→medio y blando→duro con el medio de referencia offset 0, factores y vueltas de cliff; el salto de cliff sigue en el preset del código) y entran en `clave_mc`. `renv.lock` generado con `renv::snapshot(type = "all")` incluyendo `knitr`/`rmarkdown`/`readxl`/`plotly` (Quarto, la ingesta Excel y los gráficos los necesitan, aunque el código no siempre haga `library()` de ellos); con `renv` activo los tests corren sin tocar `R_LIBS_USER`.
- `MVP-BRIEF.md` es la especificación vigente del primer entregable. `PLAN.md` es contexto estratégico/outreach: no implementar su lista de ideas como si fuera alcance.
- En esta máquina, R 4.6.2 va instalado en `C:\Program Files\R\R-4.6.2` (librería del sistema no escribible): los paquetes CRAN viven en `%LOCALAPPDATA%\R\win-library\4.6`; exportar `R_LIBS_USER` a esa ruta si un `Rscript` no encuentra `shiny`/`testthat`/`knitr` antes de correr `renv::restore()`. El instalador de R (winget) **no añade `Rscript` al PATH**: está añadido al PATH de usuario (efecto en terminales nuevas) y `correr-app.ps1` lo resuelve por sesión. Los comandos de README/tests van desde la raíz del repo (ahí carga `.Rprofile`/`renv`), nunca desde `app\`.

## Alcance del MVP (no desviarse)

- Proyecto: Race Strategy & Tyre Copilot (R + Shiny). Debe funcionar **solo con tiempos de vuelta**, sin sensores; todo sensor/columna extra es opcional y debe degradar con gracia.
- Entregables: plan de paradas/combustible, Monte Carlo de carrera (1000 sims/escenario: duración SC/VSC, consumo/lap, probabilidad de acabar y riesgo de quedarse sin combustible), regresión de degradación de neumáticos e informe PDF (Quarto).
- Fuera del MVP (roadmap v2/v3 o ideas de `PLAN.md`): telemetría CAN/MoTeC/AiM, segmentación GPS, mantenimiento predictivo, comparador por curva. Python solo si hace falta parser para `.ld` en fase piloto, no en el MVP.

## Estructura planeada (MVP-BRIEF §3)

```text
R/load.R fuel.R strategy.R tyres.R report.R   # ingesta, combustible/paradas, Monte Carlo, neumáticos, informe
app/app.R                                     # Shiny, 3 vistas: Estrategia, Neumáticos, Informe
data/demo/  data/templates/laps_template.csv
reports/informe-post-carrera.qmd
tests/testthat/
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
