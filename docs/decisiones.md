# Decisiones de arquitectura

Registro breve de decisiones (estilo ADR) para que no se reviertan por
descuido. Al cambiar una de estas reglas, actualizar aquí y en el
`CHANGELOG.md`.

## ADR-0001: paquete R formal `racestrategy` + compatibilidad con `cargar_nucleo()`

**Contexto:** el MVP nació como scripts R sueltos cargados con `source()`, sin `DESCRIPTION`, `NAMESPACE` ni `man/`, lo que impedía pasar `R CMD check` y forzaba `renv` con `snapshot.type = "all"`.

**Decisión:** empaquetar el núcleo en `DESCRIPTION`/`NAMESPACE`/`man/` (`racestrategy`), introduciendo constructores S3 validados (`especificacion_coche()`, `especificacion_sc()`, `especificacion_circuito()`) en `R/domain.R`, manteniendo `R/cargar_nucleo.R` para desarrollo rápido sin reinstalar.

**Consecuencia:** `R CMD check --no-manual` pasa limpio (0 errores/warnings/notas), la app puede instalarse dentro de contenedores (`Dockerfile`) y `renv` usa `snapshot.type = "implicit"`.

## ADR-0002: una única trayectoria de combustible

**Contexto:** el plan determinista, el resumen del plan y la simulación
calculaban el nivel de combustible por separado, con pequeñas diferencias de
semántica.

**Decisión:** `niveles_combustible()` en `R/fuel.R` es la única fuente.
`combustible_restante_por_vuelta()` es un envoltorio de tabla y la simulación
usa el vector directamente (con consumo y factor de SC por vuelta).

**Consecuencia:** cualquier cambio de semántica (margen de seguridad, manera
de recortar la carga al tanque) se hace una vez y afecta a todos por igual.

## ADR-0003: app modular con un `parametros()` compartido

**Contexto:** `app.R` monolítico, con lógica de negocio mezclada con UI y
estado global ad hoc.

**Decisión:** `server.R` calcula una lista reactiva `parametros()` (datos,
consumo, modelo, compuestos, SC...) y los módulos (`mod_*`) la consumen.
La clave de caché de la simulación se deriva de esa lista + `plan$clave`,
no se enumeran inputs a mano.

**Consecuencia:** añadir un parámetro al modelo no exige tocar la clave de
caché ni cada vista. El estado del plan editable vive en `mod_plan` con
`reactiveValues`.

## ADR-0004: la simulación se recalcula solo a demanda

**Contexto:** el Monte Carlo es lo caro; recalcularlo en cada cambio de slider
congelaba la app.

**Decisión:** se cachea y solo se recalcula con el botón `recalcular_mc`; el
aviso de desactualizado compara `clave_mc()` con la clave del último cálculo.

**Consecuencia:** la UI puede mostrar resultados antiguos de forma explícita;
nunca en silencio.

## ADR-0005: el informe ofrece HTML instantáneo y PDF asíncrono

**Contexto:** Quarto + LaTeX tarda varios segundos, bloqueaba la sesión y exige ~1 GB en despliegues web gratuitos. Además `mod_informe` no pasaba el plan personalizado al informe y `tiempo_base` se confundía con `tiempo_optimo_s`.

**Decisión:** añadir `generar_informe_html()` (HTML autocontenido con gráficos base64 en R puro, cero dependencias externas) junto a `iniciar_informe_pdf()` (`callr::r_bg()`, evaluando también el duelo dentro del subproceso) y unificar cálculos en `preparar_datos_informe()` incluyendo el plan personalizado.

**Consecuencia:** la descarga funciona al instante en cualquier servidor (Docker/nube sin LaTeX), el PDF sigue disponible en segundo plano y app/HTML/PDF muestran exactamente el mismo modelo y plan.

## ADR-0006: ingesta tolerante con lo raro, estricta con lo imposible

**Decisión:** aceptar alias de columnas, `;`, coma decimal, Latin-1/BOM y
milisegundos; rechazar vueltas `< 1`, tiempos `<= 0` y duplicados con un
mensaje claro.

**Consecuencia:** mejor un error explícito que una tabla silenciosamente mal
interpretada. Las unidades en milisegundos se detectan por umbral (> 1 hora
de mediana por vuelta), no por adivinar caso a caso.

## ADR-0007: la masa de referencia del modelo de peso es fija

**Contexto:** `masa_ref` incluía el margen de seguridad en litros. Como
`tiempo = referencia × (masa_total / masa_ref)^exponente`, subir el margen
reducía los tiempos modelados: el coche «adelgazaba» por aumentar un margen de
seguridad, que es al revés de lo esperado.

**Decisión:** `masa_ref = peso auto+piloto + combustible_referencia_l × densidad`,
con `combustible_referencia_l` en `CFG` (0 = tanque vacío). El margen de
seguridad queda solo para factibilidad/riesgo y para calcular cargas del modo
«justo».

**Consecuencia:** el margen es una decisión de riesgo y no toca el ritmo
modelado. El nombre visible del parámetro es «Margen de seguridad» (el
identificador interno sigue siendo `reserva_l` por compatibilidad de la
interfaz de datos y del informe).

## ADR-0008: el adelantamiento se modela en tiempo, con supuestos explícitos

**Contexto:** sin datos de velocidad por curva ni GPS no se puede modelar un
adelantamiento espacial, pero ignorar la posición haría que el simulador
recomendara planes «rápidos en papel» imposibles de ejecutar en pista.

**Decisión:** modelar el duelo como evolución del gap en tiempo. Cerca del
rival se paga un coste de aire sucio y, pegado, `P(pase) = logística((delta −
umbral)/escala) × dificultad`. Los parámetros (umbral, escala, aire sucio,
dificultad) son supuestos editables en `CFG` y en la UI, y el resultado se
presenta como escenario, no como predicción. El solver de posiciones encadena
un duelo por posición (`n_rivales = k`) y biseca el ritmo extra: es una
aproximación documentada hasta tener campo completo.

**Consecuencia:** se puede comparar el valor de la posición y la ventana de
boxes sin datos reales. La calibración llegará con datos de equipos; la
estructura ya deja ese hueco.

## ADR-0009: app.R es el único punto de entrada de la app

**Contexto:** al dividir la app en módulos se crearon `app/ui.R` y
`app/server.R`. Shiny interpreta esos nombres como el formato clásico de dos
archivos: ignora `app.R` y carga `ui.R`/`server.R` en su propio entorno, sin
las variables definidas en `app.R` (fallo real: «ETIQUETAS_DEMO no
encontrado» al abrir la app).

**Decisión:** `app.R` es el único punto de entrada; los archivos se llaman
`app_ui.R`, `app_server.R` y `mod_*.R`, y se cargan explícitamente en un
entorno propio (`entorno_app`) creado en `app.R`. No se depende de
`parent.frame()`/`local = TRUE`, porque Shiny evalúa `app.R` dentro de
`..stacktraceon..`.

**Consecuencia:** un archivo nuevo de la app se añade a la lista de `app.R`
(y a la prueba de integración). Nunca llamar `ui.R`/`server.R` a un archivo
dentro del directorio de la app.
