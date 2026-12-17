# Plan: proyectos de software para equipos de competición (GT3 y categorías nacionales)

> Documento de trabajo — 16/12/2026
> Perfil: software/datos · Venezuela · remoto · español · tiempo completo · R + Python (pandas/Streamlit)

## 1. Objetivo

Conseguir experiencia real en problemas de equipos de competición ofreciendo, sin costo,
proyectos de software/datos a equipos de carreras: primero nacionales (Venezuela y
latinoamérica), después series hispanohablantes y finalmente GT3 pro-am.

La regla de oro: **resolver un problema que cueste dinero o puntos** (estrategia,
neumáticos, combustible, frenos), no un proyecto genérico.

## 2. Contexto verificado (y lo que falta verificar)

- GT3 es la categoría global dominante del automovilismo de gran turismos: SRO/GT World
  Challenge, DTM, IMSA GTD, Super GT y Le Mans (LMGT3 desde 2024). A enero de 2026 hay
  19 vehículos con homologación válida (fuente: Wikipedia, Group GT3).
- GT World Challenge America: solo GT3 desde 2019 y carreras de 3 horas desde 2026
  (fuente: Wikipedia, GT World Challenge America).
- El ecosistema open source de motorsport es pequeño pero existe: simuladores
  (fastest-lap), telemetría (OpenRaceTelemetry), electrónica (OpenPDM).
  No hay un estándar open source de análisis de telemetría: ese es el hueco.
- **Pendiente de verificar antes de contactar**: grillas GT3 concretas en Sudamérica
  (Endurance Brasil, GT nacional argentino/chileno/uruguayo, México). Las páginas de
  Wikipedia de Endurance Brasil y Campeonato Argentino de GT no existían en la consulta
  del 16/12/2026; confirmar convocatorias vigentes en cada serie.

## 3. Ideas de proyectos por perfil

### A. Software / datos (el perfil propio)

1. Pipeline de telemetría abierta: MoTeC (.ld), AiM, CAN CSV → Parquet + dashboards.
2. Simulador de estrategia de carrera (Monte Carlo): combustible, Safety Cars, stints,
   ventanas de parada, doble stint.
3. Segmentación automática de pista desde GPS + comparador de pilotos y coaching.
4. Modelo de degradación de neumáticos: predicción de vida del stint.
5. Mantenimiento predictivo: anomalías en temperatura de frenos, presiones, vibración.
6. Vídeo-telemetría sincronizada para debrief de pilotos.
7. Gestión de neumáticos: sets, vueltas, horas, asignación coche/piloto.
8. Dashboard de pit wall en vivo (combustible, delta, tráfico).
9. Race replay / debrief automatizado post-carrera.
10. Scouting de pilotos "gentleman" con datos públicos (Speedhive, SRO, Alkamel):
    ayuda a un equipo pro-am a captar pilotos que pagan asiento.

### B. Ingeniería / simulación

1. Modelo de coche en simulador (fastest-lap/OpenFS) + correlación con el coche real.
2. Optimizador de setups con búsqueda bayesiana (pocas vueltas de test).
3. Modelo térmico de frenos (disco/pastilla) para gestionar vida útil.
4. Análisis de amortiguadores / mapeo de dyno.

### C. Operaciones / mecánica

1. App de checklists, logística y roadbook de evento.
2. Análisis de pit stops (vídeo + tiempos por rueda).
3. Inventario y vida de componentes.
4. Base de datos de reglamentos (SRO/IMSA/FIA) con búsqueda.

### D. Diseño / media

1. Data storytelling para sponsors y dashboards visuales.
2. Contenido y herramientas de sim racing para entrenar pilotos.

## 4. Proyecto recomendado

**"Race Strategy & Tyre Copilot"** (fusión de estrategia A2 + neumáticos A4), pensado
para R:

1. **Stint planner y calculadora de combustible**: consumo por vuelta, ventanas de
   parada, impacto de Safety Car.
2. **Monte Carlo de carrera**: 1.000 simulaciones → probabilidad de acabar, riesgo de
   quedarse sin combustible, mejor ventana de parada.
3. **Regresión de degradación de neumáticos**: vida útil del stint según vueltas,
   temperatura, piloto, combustible.
4. **Informe PDF automático (Quarto)** para el equipo después de cada carrera.

Por qué este: no depende de sensores (solo tiempos y datos básicos), explota la
fortaleza estadística, y el valor se ve en 30 segundos ("con estos datos te habrías
ahorrado una parada").

## 5. Stack

- **MVP**: R + tidyverse + Shiny (+ Quarto para informes). Un solo lenguaje = menos
  tiempo perdido.
- **Python**: solo si hace falta un parser que no exista en R
  (p. ej. `ldparser` para MoTeC .ld).
- **Herramientas**: Git/GitHub, `renv` para reproducibilidad, `testthat` para tests.

## 6. Estrategia para llegar a los equipos

Escalera correcta desde Venezuela y solo remoto:

1. **Equipos nacionales venezolanos** (turismos, rally, karting, motos): acceso fácil,
   presupuesto bajo, misma matemática.
2. **Series hispanohablantes** (España GT-CER, México, Brasil).
3. **GT3 pro-am** (Brasil/Endurance, Europa, México/EEUU): recién con 2 pilotos
   documentados y referencias.

Entregable de bajo roce: **informe post-carrera en 48 h** (ellos envían tiempos,
combustible y notas; se devuelve análisis + plan de paradas).

Canales: Instagram/WhatsApp del equipo, LinkedIn del ingeniero o dueño, comunidades de
simracing hispanohablantes, eventos presenciales cuando se pueda.

### Mensaje de contacto (5 líneas)

> Hola, soy [nombre], analista de datos en Venezuela. Hice una herramienta gratuita de
> estrategia: calcula paradas, combustible y vida de neumáticos, y entrega un informe
> después de cada carrera. Se la doy gratis a un equipo esta temporada: sin costo, con
> acuerdo de datos y sin compromiso. ¿30 minutos para mostrársela al ingeniero?

## 7. Plan de 8 semanas (remoto, tiempo completo)

| Semana | Entregable |
|---|---|
| 1 | Alcance del MVP + datos de demo (simracing ACC/iRacing o tiempos públicos de Speedhive) |
| 2 | MVP en R/Shiny con 3 vistas + vídeo de 2 minutos + README en español |
| 3 | Lista de 30 equipos/pilotos venezolanos y 10 hispanohablantes + mensajes personalizados |
| 4-5 | 10 llamadas; primeros acuerdos (NDA simple, un CSV de tiempos) |
| 6-8 | Piloto con 1-2 equipos nacionales: un informe por carrera, referencias escritas |
| Después | Con 2 pilotos documentados: contactar equipos GT3 pro-am |

## 8. Reglas que protegen el trabajo

- Acuerdo simple por escrito: qué datos entregan, qué se puede publicar (solo el método,
  nunca sus datos), crédito en el repo, referencia al final.
- Nunca pedir setups ni datos de pilotos al inicio.
- Publicar el código con licencia abierta: es el portafolio y la carta de presentación.
- NDA firmado antes de recibir cualquier dato del equipo.

## 9. Fuentes consultadas

- Wikipedia: Group GT3 — https://en.wikipedia.org/wiki/Group_GT3
- Wikipedia: GT World Challenge America — https://en.wikipedia.org/wiki/GT_World_Challenge_America
- GitHub topic racecar — https://github.com/topics/racecar
