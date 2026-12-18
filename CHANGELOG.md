# Changelog

Formato basado en [Keep a Changelog](https://keepachangelog.com/es-ES/1.1.0/).
El proyecto no publica versiones numeradas todavía (MVP en curso).

## [0.2.0] - 2026-12-18

### Añadido
- **Paquete R formal (`racestrategy`)**: `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `.Rbuildignore` y 68 páginas en `man/*.Rd` con `R CMD check --no-manual` en verde (0 errores, 0 warnings, 0 notas).
- **Modelos de dominio S3 y presets (`R/domain.R`)**: `especificacion_coche()`, `especificacion_sc()`, `especificacion_circuito()` y `presets_categoria()` (`GT3`, `TCR`, `Monoplaza`, `Simracing`) integrados en el sidebar.
- **Carga inicial parcial de combustible** (`combustible_inicial_l`) en trayectoria, resumen, buscador, simulación Monte Carlo, duelo, informes y UI.
- **Informe HTML instantáneo sin LaTeX (`generar_informe_html()`)** junto al PDF Quarto, ambos alimentados por `preparar_datos_informe()` incluyendo el plan personalizado y el duelo calculado fuera del hilo principal de Shiny.
- **Ingesta ampliada (`R/load.R`)**: tiempos `m:ss.xxx` / `mm:ss,xxx` / `hh:mm:ss.xxx`, CSVs mínimos de 2 columnas (`vuelta`, `tiempo_vuelta_s`), banderas de pit (`pit`/`box`/`in`/`out`) y detección automática de vueltas de box por MAD cuando faltan sensores.
- **Regresión por compuesto (`ajustar_degradacion_por_compuesto()`)** y estimación de consumo por coche (`estimar_consumo_por_coche()`).
- **Contenedor y CI ampliado**: `Dockerfile`, `.dockerignore` y workflow `.github/workflows/ci.yml` con `rcmd-check` + `tests-completos` (Shiny `testServer` + informes).

### Cambiado
- **Monte Carlo vectorizado y Markov SC (`R/simulation.R`)**: matrices `[n_sim x vueltas]`, transición Verde ↔ SC sin eventos solapados y desgaste de neumáticos atenuado bajo SC (`sc_factor_degradacion`).
- **Buscador de estrategias (`R/strategy_search.R`)**: combinaciones reales no monótonas de compuestos y patrones de parada anclados al `cliff` de cada compuesto.
- **Regresión de neumáticos (`R/tyres.R`)**: descuento físico previo del peso del combustible (eliminando colinealidad con `vueltas_stint`), exclusión de `es_pit_lap` e interacción por `tipo_neumatico`.
- **Duelo (`R/race.R`)**: bloqueo físico detrás del rival (sin «coche fantasma»), adelantamientos bidireccionales al parar más tarde, variabilidad vuelta a vuelta del rival y `umbral_aire_sucio_s` configurable.
- **Shiny UX**: botón para volver a las demos tras subir un CSV, selector de rival real desde el CSV en `mod_carrera`, `debounce` en el duelo, aviso de desactualización en `delta_necesario`, boxplot del comparador filtrado en verde y gráficos de neumáticos por compuesto.
- **Demos (`data/demo/generar_datos_sinteticos.R`) y plantilla (`data/templates/laps_template.csv`)**: paradas realistas con tiempo de pit stop, offsets por compuesto y filas de ejemplo en la plantilla.

### Corregido
- `mod_plan` no volcaba la recomendación o sesión restaurada si `n_paradas` y `modo_repostaje` coincidían con los actuales (`version_aplicar`).
- `mod_estrategia` eliminaba la fila `Personalizado` de la comparativa al cambiar `n_paradas` antes de recalcular el Monte Carlo.
- `mod_informe` ignoraba el plan personalizado, confundía `tiempo_base` con `tiempo_optimo_s` (doble conteo de peso) y bloqueaba Shiny al simular el duelo antes de lanzar `callr`.
- `render_informe_pdf()` enviaba flags `-P` huérfanos ante parámetros `NULL`/`NA`, y `preparar_datos_informe()` fallaba cuando faltaba `combustible_l`.
- `app_server.R` desactivaba `usar_consumo_estimado` al restaurar sesión y mostraba el nombre de un CSV erróneo en verde.
- `patrones()` en `R/strategy_search.R` comparaba contra valores en lugar de `names(unicos)`.

## [Unreleased] - 2026-12-17

### Añadido

**Infraestructura y documentación**
- Repositorio git con historial y CI (`.github/workflows/ci.yml`) que corre los
  tests del núcleo en cada push.
- Runner de tests `tests/testthat.R`.
- `docs/decisiones.md` (ADRs breves), `docs/roadmap.md` (hoja de ruta) y este
  `CHANGELOG.md`.

**Núcleo**
- `R/config.R`: todos los parámetros por defecto en un único sitio (`CFG`),
  usados por el núcleo, la app y el informe.
- `R/cargar_nucleo.R`: loader único del núcleo.
- `R/plan.R`: plan personalizado como función pura (`construir_plan()`,
  `clave_plan()`), testeable sin Shiny.
- `preparar_modelo_tiempo()` y `resolver_cargas()`: únicos sitios donde se
  indexan compuestos por stint y se deciden las cargas de repostaje.
- Ingesta tolerante: alias de columnas en inglés, separador `;`/tabulador,
  coma decimal y miles, BOM/Latin-1, tiempos en milisegundos, y validación con
  mensajes claros (vueltas < 1, tiempos <= 0, duplicadas).
- Detección de repostajes como corte de stint y `vueltas_stint` vectorizado.
- Selector de carrera/coche en la app cuando el CSV trae varios.
- Simulación: intervalo de confianza 95 % (Wilson) de la probabilidad de acabar,
  tiempos (mediana/P10/P90) resumidos solo sobre las simulaciones que acaban y
  opción `devolver_muestras = TRUE`.
- `R/race.R`: duelo con el coche de delante (`simular_duelo()`) y solver de
  ritmo necesario (`delta_necesario()`). El duelo modela gap en tiempo, aire
  sucio, pase probabilístico, undercut/overcut, Safety Car (agrupamiento del
  pelotón, parada más barata bajo SC, sin pases en pista) y encadena varios
  rivales para el solver.

**App**
- Vista **Carrera**: rival editable, parámetros de adelantamiento, KPIs, gap por
  vuelta, sensibilidad P(adelantar) vs delta y solver «cuánto ritmo necesito».
- Vista **Comparador**: ritmo, consistencia y distribución de tiempos por
  coche/piloto (`resumen_por_coche()`), con tabla de stints de todos los
  participantes.
- Vista Neumáticos ampliada: KPIs de mejor vuelta, consistencia (% dentro de
  +1 s) y P90, gráfico de tiempos por vuelta con el SC sombreado y tabla
  resumen por stint (`resumen_consistencia()`/`resumen_stints()`).
- Guardar/cargar **sesión** (`.rds`) con los parámetros del panel y el plan de
  paradas (`sesion_actual()`/`leer_sesion()`/`restaurar_campos()`).
- Exportación a CSV de la comparativa de estrategias y de la trayectoria del plan.
- Ayuda rápida en el sidebar y descarga de la plantilla CSV desde la app.
- Botón para restablecer el plan y secciones avanzadas del sidebar en acordeones.
- Tres demos sintéticas (sprint, resistencia y duelo de dos coches) con selector.
- El informe PDF incorpora el resumen del duelo.

**Tests**
- Tests nuevos: bordes de paradas, formato de tiempos, CSV "sucio", flags de SC,
  plan puro, resumen de carrera, IC/muestras de la simulación, duelo y solver,
  sesión, comparador, demos y una prueba de integración de la app completa con
  `testServer`.

### Cambiado

- La app monolítica (`app/app.R`, ~1200 líneas) se dividió en módulos:
  `app/app.R` (arranque), `app/app_ui.R`, `app/app_server.R`, `app/mod_plan.R`,
  `app/mod_estrategia.R`, `app/mod_carrera.R`, `app/mod_neumaticos.R`,
  `app/mod_comparador.R`, `app/mod_informe.R` y `app/helpers.R`.
- La clave de caché del Monte Carlo se deriva de `parametros()` en vez de
  enumerar inputs a mano.
- `R/strategy.R` se separó en `R/simulation.R` y `R/strategy_search.R`.
- Una sola trayectoria de combustible (`niveles_combustible()`) usada por el plan
  determinista, su resumen y la simulación.
- El Monte Carlo y el duelo calculan una vez lo invariante (compuestos por vuelta,
  vector de stint) fuera del bucle de simulaciones, y no alteran el RNG global.
- El informe se genera en segundo plano con `callr`; la app pasa los datos por
  RDS y la raíz del repo como parámetro, y el `.qmd` deja de depender del
  directorio de trabajo.
- `renv`: `snapshot.type = "all"` en `renv/settings.json` y `renv::snapshot()`
  (el proyecto vuelve a estar en estado consistente).
- CI sin restaurar `renv` (solo instala `testthat`): los tests de app se saltan
  si no están `shiny`/`bslib`/`plotly`/`fontawesome`.
- «Reserva mínima (l)» pasa a llamarse **«Margen de seguridad (l)»** en la UI,
  con ayuda explícita (no es un depósito aparte). El identificador interno
  sigue siendo `reserva_l`. Se aclararon también las etiquetas de «vuelta de
  referencia», «degradación por vuelta de stint», cliffs y frecuencia de SC.

### Corregido

- `paradas_equilibradas()` devolvía paradas en la vuelta 0 o en la meta con
  carreras cortas (p. ej. 2 vueltas y 6 paradas); ahora recorta a `vueltas - 1`.
- `formatear_tiempo()` mostraba `"1:60"` / `"0:60"` en lugar de `"2:00"` / `"1:00"`.
- Quarto no acepta rutas en `-o`: la descarga del PDF desde la app nunca
  encontraba el archivo. Ahora se renderiza desde el directorio de salida.
- `system2()` no entrecomilla argumentos: las rutas con espacios (la del repo)
  ahora van con `shQuote()`.
- El buscador devolvía error en lugar de una tabla vacía cuando no había
  candidatos viables.
- La regresión de neumáticos conservaba vueltas de SC cuando no había ninguna
  vuelta marcada como verde.
- Defaults divergentes entre UI y funciones (p. ej. delta blando→duro 1.2 vs 0.9).
- La masa de referencia del modelo de peso ya no depende del margen de
  seguridad (nuevo `combustible_referencia_l` en `CFG`): subir el margen no
  reduce los tiempos modelados. Test nuevo que lo fija.
- El CSV se lee como texto y se normaliza después: los identificadores como el
  n.º de coche `"03"` ya no se convierten en `3`.
- La app no arrancaba con `runApp()` si los módulos se llamaban `ui.R`/`server.R`
  (Shiny los trata como formato clásico e ignora `app.R`); renombrados a
  `app_ui.R`/`app_server.R` y carga explícita en un entorno propio de la app.
