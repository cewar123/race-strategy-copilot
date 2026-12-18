# Hoja de ruta

Documento vivo de lo que falta y de las ideas propuestas. No es un
compromiso: ordena por valor para el equipo y coste de implementación.
Lo hecho está en `CHANGELOG.md`; las reglas arquitectónicas, en
`docs/decisiones.md`.

Criterio de priorización: **modelar lo que cambia una decisión** (posición,
ventana de parada, riesgo) y dejar como parámetro editable lo que no se
puede calibrar sin datos.

## Ahora (siguiente iteración)

### 1. Campo completo

**Qué:** simular la parrilla entera (no solo la cola de coches delante) con
interacciones entre rivales: cada coche puede adelantar a otro, no solo a
nosotros.

**Por qué:** el duelo ya responde «¿puedo pasar al de delante?», pero no da la
distribución de posición final ni valora perder posiciones por parar mal.

**Piezas:**
- Orden de pista por coche con gaps en cadena (el modelo del duelo ya está).
- Ritmo y paradas por rival (reutilizar `preparar_modelo_tiempo()`).
- Agregados: P(acabar en cada posición), posiciones ganadas/perdidas, tiempo en
  tráfico, P(undercut exitoso).
- UI: parrilla editable y gráfico de evolución de posiciones.

**Coste:** alto. Es la evolución natural de `simular_duelo(n_rivales > 1)`,
pero con estado bidireccional (rivales que también se pasan entre ellos).

### 2. Calibrar el modelo de adelantamiento

**Qué:** estimar `delta_umbral`, `escala`, `coste_aire_sucio` y dificultad de
pista con datos reales de equipos (vueltas pegadas, intentos, posiciones).

**Por qué:** hoy son supuestos editables. Sin calibración el duelo sirve para
comparar escenarios, no para predecir.
**Notas:** guardar una versión «calibrada por circuito» y mostrarla en el
informe; mientras tanto, mantener la sensibilidad visible.

### 3. Presets por circuito

**Qué:** biblioteca de configuraciones por circuito (dificultad de pista, frecuencia de SC, pérdida de parada). Los presets por categoría (`GT3`, `TCR`, `Monoplaza`, `Simracing`) ya viven en `presets_categoria()` y en el sidebar.
**Coste:** bajo.

### 4. Informe más rico y plantable

**Qué:** más secciones (comparador, configuración usada, supuestos), plantilla
de una página por equipo, logo/colores y elección de secciones antes de
renderizar.
**Por qué:** es el entregable que ve el equipo. **Coste:** medio.

## Después (v2)

### 5. Comparador de pilotos head-to-head

**Qué:** comparación directa entre dos pilotos/coches con normalización por
stint, delta acumulado vuelta a vuelta y distribución de ritmo.
**Por qué:** el comparador actual resume por coche; falta el «A vs B».
**Coste:** medio (con datos de un solo coche, limitado).

### 6. Ingesta de más formatos

**Qué:** MoTeC `.ld` (en fase piloto, vía `ldparser` de Python), exportaciones
iRacing JSON, Excel con varias hojas, telemetría GPS (v2).
**Por qué:** cada equipo entrega los datos a su manera.
**Notas:** el núcleo debe seguir degradando con gracia si solo hay tiempos de
vuelta.

### 7. Empaquetar el núcleo como paquete R *(Completado)*

- `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `man/*.Rd` y `R CMD check --no-manual` en CI.

### 8. Tests de la UI con shinytest2

**Qué:** pruebas E2E en navegador real (`shinytest2`), complementando `testServer` (que ya corre en CI en `tests-completos`).
**Coste:** medio.

### 9. Despliegue para dar a conocer la herramienta *(Base lista)*

- `Dockerfile` y `.dockerignore` listos (puerto `7860`, compatible con Hugging Face Spaces / Render / Docker local) e informe HTML sin LaTeX. Pendiente: publicar instancia viva y caso de estudio con datos públicos reales (Alkamel/Speedhive).

## v3 (ideas de MVP-BRIEF/PLAN, fuera del MVP)

- Telemetría completa (CAN, MoTeC, AiM) y segmentación GPS.
- Comparador de pilotos por curva.
- Mantenimiento predictivo.
- Modelo de degradación con más variables (temperatura, presión, estilo) y
  optimización de setup.

## Riesgos abiertos

- **Supuestos sin calibrar:** adelantamiento, aire sucio y dificultad de pista.
  Mitigación: sensibilidad visible y defaults editables.
- **Rendimiento:** el campo completo multiplica el coste; el solver ya biseca
  con `n_sim` reducido. Vigilar latencia en Shiny antes de añadir más bucles.
- **Datos reales:** nada de esto sustituye a validar con un equipo bajo NDA;
  las demos son sintéticas y así se documenta.
