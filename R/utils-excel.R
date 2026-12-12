# Utilidades para leer los anexos en Excel del DANE.

leer_hoja <- function(ruta, hoja) {
  suppressMessages(readxl::read_excel(ruta, sheet = hoja, col_names = FALSE,
                                      col_types = "text", .name_repair = "minimal"))
}

a_numero <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x)))

# Año a partir de etiquetas como "2024p", "2025pr", "2020**"
a_anio <- function(x) suppressWarnings(as.integer(substr(gsub("[^0-9]", "", x), 1, 4)))

# Lee una tabla "departamento x años" (formato de pobreza monetaria y Gini):
# la fila de encabezado tiene años desde la columna 2 y la tabla termina en
# "Total Nacional". Devuelve formato largo: depto_texto, anio, valor.
leer_tabla_anios <- function(ruta, hoja) {
  x <- leer_hoja(ruta, hoja)
  anios <- apply(x, 1, function(f) sum(!is.na(a_anio(f[-1])) & nchar(gsub("[^0-9]", "", f[-1])) == 4))
  ini <- which(anios >= 2)[1]
  enc <- unlist(x[ini, ])
  fin <- ini + which(grepl("^Total Nacional", x[[1]][-(1:ini)]))[1]
  cuerpo <- x[(ini + 1):fin, ]
  cols <- which(!is.na(a_anio(enc)))
  out <- lapply(cols, function(j) {
    tibble::tibble(depto_texto = cuerpo[[1]], anio = a_anio(enc[j]), valor = a_numero(cuerpo[[j]]))
  })
  dplyr::bind_rows(out) |> dplyr::filter(!is.na(.data$depto_texto))
}

# Agrega código DIVIPOLA a partir de nombres de departamento; descarta
# filas que no son departamentos (totales nacionales, regiones).
con_codigo_depto <- function(df, col = "depto_texto") {
  cod <- spl_codigo_depto(df[[col]], error = FALSE)
  df$cod_depto <- cod
  df <- df[!is.na(cod), ]
  dv <- spl_divipola("depto")
  df$depto <- dv$depto[match(df$cod_depto, dv$cod_depto)]
  df[[col]] <- NULL
  df
}

# Selecciona el año pedido (NULL = último disponible).
filtrar_anio <- function(df, anio) {
  if (is.null(anio)) anio <- max(df$anio, na.rm = TRUE)
  if (identical(anio, "todos")) return(df)
  falta <- setdiff(anio, df$anio)
  if (length(falta)) {
    cli::cli_abort("A\u00f1o{?s} no disponible{?s}: {.val {falta}}. Disponibles: {.val {sort(unique(df$anio))}}.", call = NULL)
  }
  df[df$anio %in% anio, ]
}
