# Resumen de carrera y render del informe con Quarto (MVP-BRIEF §5).

resumen_carrera <- function(df) {
  por_coche <- split(seq_len(nrow(df)), list(df$carrera_id, df$coche), drop = TRUE)
  tiempo_total <- vapply(por_coche, function(idx) {
    max(df$tiempo_acumulado_s[idx], na.rm = TRUE)
  }, numeric(1))

  list(
    n_vueltas = nrow(df),
    n_coches = length(unique(df$coche)),
    carreras = unique(df$carrera_id),
    tiempo_total_s = tiempo_total,
    mejor_vuelta_s = min(df$tiempo_vuelta_s),
    vuelta_rapida = df$vuelta[which.min(df$tiempo_vuelta_s)],
    consumo_estimado_l_vuelta = estimar_consumo_l_vuelta(df),
    temperatura_media_c = if ("temperatura_pista" %in% names(df)) {
      mean(df$temperatura_pista, na.rm = TRUE)
    } else NA_real_,
    vueltas_sc = if ("flag" %in% names(df)) sum(tolower(df$flag) %in% c("sc", "vsc"), na.rm = TRUE) else 0L
  )
}

# Renderiza el .qmd a PDF. `parametros` se pasa tal cual a Quarto (-P clave=valor).
render_informe_pdf <- function(qmd = "reports/informe-post-carrera.qmd",
                               parametros = list(), salida = NULL) {
  if (Sys.which("quarto") == "") {
    stop("Quarto no está en el PATH: instálalo desde https://quarto.org para generar el PDF.")
  }
  if (!file.exists(qmd)) stop(sprintf("No existe el informe: %s", qmd))

  # system2() entrecomilla solo los args con espacios (la ruta del repo los tiene).
  args <- c("render", qmd, "--to", "pdf")
  for (nm in names(parametros)) {
    args <- c(args, "-P", sprintf("%s=%s", nm, parametros[[nm]]))
  }
  if (!is.null(salida)) args <- c(args, "-o", salida)

  estado <- system2("quarto", args, stdout = TRUE, stderr = TRUE)
  codigo <- attr(estado, "status")
  if (!is.null(codigo) && codigo != 0) {
    stop(sprintf("Quarto falló (código %s).\n%s", codigo, paste(estado, collapse = "\n")))
  }
  if (!is.null(salida)) return(salida)
  sub("\\.qmd$", ".pdf", qmd)
}
