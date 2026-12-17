# Resumen de carrera, formato de tiempos y render del informe con Quarto
# (MVP-BRIEF §5).

# m:ss con redondeo ANTES de descomponer: antes 119.6 s se mostraba como
# "1:60" en lugar de "2:00".
formatear_tiempo <- function(s) {
  s <- as.numeric(s)
  salida <- rep("s/d", length(s))
  ok <- is.finite(s)
  total <- round(pmax(s[ok], 0))
  salida[ok] <- sprintf("%d:%02d", total %/% 60, total %% 60)
  salida
}

formatear_pct <- function(x) ifelse(is.na(x), "s/d", sprintf("%.1f %%", 100 * x))

resumen_carrera <- function(df) {
  por_coche <- split(seq_len(nrow(df)), list(df$carrera_id, df$coche), drop = TRUE)
  tiempo_total <- vapply(por_coche, function(idx) {
    t <- df$tiempo_acumulado_s[idx]
    t <- t[!is.na(t)]
    if (length(t) == 0) NA_real_ else max(t)
  }, numeric(1))

  list(
    n_vueltas = nrow(df),
    n_coches = length(unique(df$coche)),
    n_carreras = length(unique(df$carrera_id)),
    carreras = unique(df$carrera_id),
    coches = unique(df$coche),
    tiempo_total_s = tiempo_total,
    mejor_vuelta_s = min(df$tiempo_vuelta_s, na.rm = TRUE),
    vuelta_rapida = df$vuelta[which.min(df$tiempo_vuelta_s)],
    consumo_estimado_l_vuelta = estimar_consumo_l_vuelta(df),
    temperatura_media_c = if ("temperatura_pista" %in% names(df)) {
      mean(df$temperatura_pista, na.rm = TRUE)
    } else NA_real_,
    vueltas_sc = if ("flag" %in% names(df)) sum(!es_vuelta_verde(df$flag), na.rm = TRUE) else 0L
  )
}

# Renderiza el .qmd a PDF. Los argumentos con espacios van entrecomillados:
# system2() solo entrecomilla `command`, no `args`, y la ruta del repo los
# tiene ("proyectos de carreras").
#
# Con `salida`, se copia el .qmd a su directorio y se renderiza ahí: Quarto
# no acepta rutas en -o (solo un nombre de archivo). `raiz` es la raíz del
# repo, que el .qmd necesita para localizar R/ cuando ya no vive en reports/.
render_informe_pdf <- function(qmd = "reports/informe-post-carrera.qmd",
                               parametros = list(), salida = NULL, raiz = NULL) {
  if (Sys.which("quarto") == "") {
    stop("Quarto no está en el PATH: instálalo desde https://quarto.org para generar el PDF.")
  }
  if (!file.exists(qmd)) stop(sprintf("No existe el informe: %s", qmd))

  if (!is.null(salida)) {
    dir_render <- dirname(salida)
    dir.create(dir_render, showWarnings = FALSE, recursive = TRUE)
    qmd_render <- file.path(dir_render, basename(qmd))
    if (!file.exists(qmd_render) ||
        normalizePath(qmd) != normalizePath(qmd_render, mustWork = FALSE)) {
      file.copy(qmd, qmd_render, overwrite = TRUE)
    }
    if (!is.null(raiz)) parametros$raiz_repo <- normalizePath(raiz, winslash = "/")
    # Quarto resuelve -o respecto al directorio de trabajo: se renderiza
    # desde el directorio de salida para que el PDF caiga donde se espera.
    wd_previo <- getwd()
    on.exit(setwd(wd_previo), add = TRUE)
    setwd(dir_render)
    args <- c("render", shQuote(basename(qmd_render)), "--to", "pdf",
              "-o", shQuote(basename(salida)))
  } else {
    args <- c("render", shQuote(qmd), "--to", "pdf")
  }
  for (nm in names(parametros)) {
    args <- c(args, "-P", shQuote(sprintf("%s=%s", nm, parametros[[nm]])))
  }

  estado <- system2("quarto", args, stdout = TRUE, stderr = TRUE)
  codigo <- attr(estado, "status")
  if (!is.null(codigo) && codigo != 0) {
    stop(sprintf("Quarto falló (código %s).\n%s", codigo, paste(estado, collapse = "\n")))
  }
  if (!is.null(salida)) {
    if (!file.exists(salida)) stop("Quarto terminó pero no se generó el PDF esperado.")
    return(salida)
  }
  sub("\\.qmd$", ".pdf", qmd)
}

# Lanza el render en segundo plano (callr) para no bloquear la sesión Shiny.
# Devuelve el proceso (con $is_alive(), $get_exit_status(), $get_result()) o
# NULL si callr no está disponible (en ese caso renderiza en primer plano).
iniciar_informe_pdf <- function(raiz, qmd, parametros, salida) {
  if (!requireNamespace("callr", quietly = TRUE)) {
    render_informe_pdf(qmd, parametros = parametros, salida = salida, raiz = raiz)
    return(NULL)
  }
  callr::r_bg(
    function(raiz, qmd, parametros, salida) {
      source(file.path(raiz, "R", "cargar_nucleo.R"), encoding = "UTF-8")
      cargar_nucleo(raiz)
      render_informe_pdf(qmd, parametros = parametros, salida = salida, raiz = raiz)
    },
    args = list(raiz = raiz, qmd = qmd, parametros = parametros, salida = salida),
    supervise = TRUE
  )
}
