# Changelog

Formato basado en [Keep a Changelog](https://keepachangelog.com/es-ES/1.1.0/).
El proyecto no publica versiones numeradas todavía (MVP en curso).

## [Unreleased] - 2026-12-17

### Añadido

- Vista **Carrera** con modelo de duelo y adelantamiento (`R/race.R`):
  `simular_duelo()` (gap en tiempo, aire sucio, pase probabilístico,
  undercut/overcut) y `delta_necesario()` (solver por bisección que encadena
  un duelo por posición). Incluye KPIs, gap por vuelta, curva de sensibilidad
  y pruebas de las aproximaciones. El Safety Car del panel entra en el duelo
  (agrupamiento del pelotón, parada más barata bajo SC y sin pases en pista)
  y el informe PDF incorpora el resumen del duelo.
- `preparar_modelo_tiempo()` y `resolver_cargas()` en el núcleo como únicos
  sitios donde se indexan compuestos por stint y se deciden las cargas.
- Segunda carrera demo (resistencia: 120 vueltas, 4 stints, 2 pilotos, 2 SC) y
  selector de demo en la app.
- Ayuda rápida en el sidebar y descarga de la plantilla CSV desde la app.
- Botón para restablecer el plan y secciones avanzadas del sidebar en acordeones.
- Vista Neumáticos ampliada: KPIs de mejor vuelta, consistencia (% dentro de
  +1 s) y P90, gráfico de tiempos por vuelta con el SC sombreado y tabla
  resumen por stint (`resumen_consistencia()`/`resumen_stints()` en el núcleo).
- Exportación a CSV de la comparativa de estrategias y de la trayectoria del plan.
- Vista **Comparador**: ritmo, consistencia y distribución de tiempos por
  coche/piloto (`resumen_por_coche()` en el núcleo) con tabla de stints de todos
  los participantes, y tercera demo de dos coches (`datos_demo_duelo.csv`).
- Guardar/cargar **sesión** (`.rds`) con los parámetros del panel y el plan de
  paradas (`sesion_actual()`/`leer_sesion()`/`restaurar_campos()`).
- Tests de las nuevas funciones del núcleo y de los tres CSV demo.

### Corregido

- La masa de referencia del modelo de peso ya no depende del margen de
  seguridad (nuevo `combustible_referencia_l` en `CFG`): subir el margen no
  reduce los tiempos modelados. Test nuevo que lo fija.
- El CSV se lee como texto y se normaliza después: los identificadores como el
  n.º de coche `"03"` ya no se convierten en `3`.

- Repositorio git con historial y CI (`.github/workflows/ci.yml`) que corre los
  tests del núcleo en cada push.
- Runner de tests `tests/testthat.R`.
- `R/config.R`: todos los parámetros por defecto en un único sitio (`CFG`), usados
  por el núcleo, la app y el informe.
- `R/cargar_nucleo.R`: loader único del núcleo.
- `R/plan.R`: plan personalizado como función pura (`construir_plan()`,
  `clave_plan()`), testeable sin Shiny.
- Ingesta tolerante: alias de columnas en inglés, separador `;`/tabulador,
  coma decimal y miles, BOM/Latin-1, tiempos en milisegundos, y validación con
  mensajes claros (vueltas < 1, tiempos <= 0, duplicadas).
- Detección de repostajes como corte de stint y `vueltas_stint` vectorizado.
- Selector de carrera/coche en la app cuando el CSV trae varios.
- Simulación: intervalo de confianza 95 % (Wilson) de la probabilidad de acabar,
  tiempos (mediana/P10/P90) resumidos solo sobre las simulaciones que acaban y
  opción `devolver_muestras = TRUE`.
- Tests nuevos: bordes de paradas, formato de tiempos, CSV "sucio", flags de SC,
  plan puro, resumen de carrera, IC/muestras de la simulación y una prueba de
  integración de la app completa con `testServer`.
- `docs/decisiones.md` (ADRs breves) y este `CHANGELOG.md`.

### Cambiado

- «Reserva mínima (l)» pasa a llamarse **«Margen de seguridad (l)»** en la UI,
  con ayuda explícita (no es un depósito aparte). El identificador interno
  sigue siendo `reserva_l`. Se aclararon también las etiquetas de «vuelta de
  referencia», «degradación por vuelta de stint», cliffs y frecuencia de SC.
- La app monolítica (`app/app.R`, ~1200 líneas) se dividió en módulos:
  `app/app_ui.R`, `app/app_server.R`, `app/mod_plan.R`, `app/mod_estrategia.R`,
  `app/mod_neumaticos.R`, `app/mod_informe.R` y `app/helpers.R`.
- La clave de caché del Monte Carlo se deriva de `parametros()` en vez de
  enumerar inputs a mano.
- `R/strategy.R` se separó en `R/simulation.R` y `R/strategy_search.R`.
- Una sola trayectoria de combustible (`niveles_combustible()`) usada por el plan
  determinista, su resumen y la simulación.
- El Monte Carlo calcula una vez lo invariante (compuestos por vuelta, vector de
  stint) fuera del bucle de simulaciones, y ya no altera el RNG global.
- El informe se genera en segundo plano con `callr`; la app pasa los datos por
  RDS y la raíz del repo como parámetro, y el `.qmd` deja de depender del
  directorio de trabajo.
- `renv`: `snapshot.type = "all"` en `renv/settings.json` y `renv::snapshot()`
  (el proyecto vuelve a estar en estado consistente).
- CI sin restaurar `renv` (solo instala `testthat`): los tests de app se saltan
  si no están `shiny`/`bslib`/`plotly`/`fontawesome`.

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
