#' Matriz insumo-producto del DANE
#'
#' Descarga y ordena la matriz insumo-producto (MIP) simétrica del DANE
#' (año 2021, base 2015, 68 actividades o productos), en su parte nacional,
#' importada o total.
#'
#' @param tipo `"nacional"` (insumos de origen nacional), `"importada"` o
#'   `"total"` (nacional e importada).
#' @param enfoque `"actividad"` (actividad por actividad, por defecto) o
#'   `"producto"` (producto por producto).
#' @param actualizar Si es `TRUE` vuelve a descargar el archivo del DANE.
#' @return Un objeto de clase `spl_mip`: una lista con
#' \describe{
#'   \item{Z}{Matriz de consumo intermedio (filas: actividades o productos
#'     que venden; columnas: actividades que compran), miles de millones de
#'     pesos.}
#'   \item{demanda_final}{`tibble` con los componentes de la demanda final
#'     y la producción (o uso) total de cada fila.}
#'   \item{filas_extra}{`tibble` en formato largo con las filas que no son
#'     actividades (valor agregado, remuneración, producción total, etc.).}
#'   \item{filas, columnas}{`tibble` con los códigos y nombres de filas y
#'     columnas de `Z`.}
#'   \item{meta}{Lista con la fuente, el año, el tipo y la unidad.}
#' }
#' @export
#' @examples
#' \dontrun{
#' mip <- spl_datos_mip("nacional")
#' mip
#' dim(mip$Z)
#' }
spl_datos_mip <- function(tipo = c("nacional", "importada", "total"),
                          enfoque = c("actividad", "producto"), actualizar = FALSE) {
  tipo <- match.arg(tipo)
  enfoque <- match.arg(enfoque)
  n <- match(tipo, c("nacional", "importada", "total")) + if (enfoque == "actividad") 4 else 0
  hoja <- paste("Cuadro", n)
  con_cache(paste0("mip_", enfoque, "_", tipo), actualizar, function() {
    ruta <- descargar(url_fuente("mip"), actualizar = actualizar)
    m <- leer_matriz_dane(ruta, hoja)
    m$meta <- c(m$meta, list(fuente = "DANE, Matriz insumo-producto", tipo = tipo,
                             enfoque = enfoque))
    m
  })
}

#' Matriz de utilización de productos nacionales e importados (MUPNI)
#'
#' Descarga y ordena la MUPNI del DANE (base 2015): el uso de cada producto
#' (66 divisiones CPC) por cada actividad, separado según su origen nacional
#' o importado, a precios básicos.
#'
#' @param origen `"nacional"` o `"importado"`.
#' @param anio Año (2014 a 2023). `NULL` devuelve el último publicado.
#' @param actualizar Si es `TRUE` vuelve a descargar el archivo del DANE.
#' @return Un objeto de clase `spl_mip` (ver [spl_datos_mip()]), con filas
#'   de productos y columnas de actividades.
#' @export
#' @examples
#' \dontrun{
#' mupni <- spl_datos_mupni("importado")
#' }
spl_datos_mupni <- function(origen = c("nacional", "importado"), anio = NULL,
                            actualizar = FALSE) {
  origen <- match.arg(origen)
  ruta <- descargar(url_fuente("mupni"), actualizar = actualizar)
  ind <- leer_hoja(ruta, 1)
  # El índice alterna: título con el año, cuadro importados, cuadro nacionales
  filas_titulo <- which(grepl("productos nacionales e importados", ind[[2]]))
  anios <- a_anio(regmatches(ind[[2]][filas_titulo],
                             regexpr("(19|20)[0-9]{2}", ind[[2]][filas_titulo])))
  if (is.null(anio)) anio <- max(anios)
  if (!anio %in% anios) {
    cli::cli_abort("A\u00f1o no disponible en la MUPNI: {.val {anio}}. Disponibles: {.val {anios}}.", call = NULL)
  }
  f <- filas_titulo[anios == anio]
  sub <- ind[(f + 1):(f + 2), ]
  hoja <- trimws(sub[[2]][grepl(if (origen == "importado") "importados" else "nacionales", sub[[3]])])
  con_cache(paste0("mupni_", origen, "_", anio), actualizar, function() {
    m <- leer_matriz_dane(ruta, hoja)
    m$meta <- c(m$meta, list(fuente = "DANE, MUPNI", tipo = origen, enfoque = "producto x actividad"))
    m
  })
}

# Lector genérico de las matrices de cuentas nacionales del DANE (MIP, MUPNI).
leer_matriz_dane <- function(ruta, hoja) {
  x <- leer_hoja(ruta, hoja)
  c1 <- x[[1]]
  titulo <- paste(stats::na.omit(c1[1:6]), collapse = " | ")
  anio <- a_anio(regmatches(titulo, regexpr("A\u00f1o (19|20)[0-9]{2}", titulo)))
  # Fila de códigos de columna: primera fila con muchos valores en col >= 3
  llenas <- apply(x[, -(1:2)], 1, function(f) sum(!is.na(f)))
  f_cod <- which(llenas > 20)[1]
  cods_col <- unlist(x[f_cod, ])
  noms_col <- unlist(x[f_cod + 1, ])
  j_tot <- which(grepl("^Total consumo", cods_col))[1]
  j_act <- 3:(j_tot - 1)
  j_act <- j_act[!is.na(cods_col[j_act])]
  # Columnas de demanda final: a la derecha del total de consumo intermedio
  j_df <- (j_tot + 1):ncol(x)
  # Nombre de cada columna: encabezado de grupo (fila superior) + subencabezado
  nombre_df <- character(length(j_df))
  grupo <- NA_character_
  for (k in seq_along(j_df)) {
    j <- j_df[k]
    arriba <- x[[j]][f_cod - 1]
    medio <- x[[j]][f_cod]
    if (!is.na(arriba)) {
      grupo <- if (!is.na(medio)) arriba else NA_character_
      nombre_df[k] <- if (!is.na(medio)) paste(arriba, medio) else arriba
    } else if (!is.na(medio)) {
      nombre_df[k] <- if (!is.na(grupo)) paste(grupo, medio) else medio
    } else {
      nombre_df[k] <- NA_character_
      grupo <- NA_character_
    }
  }
  nombre_df <- gsub("\\s+", " ", nombre_df)
  # Filas de actividades/productos: código en la columna 1 tras el encabezado
  i_ini <- f_cod + 2
  i_cod <- which(seq_len(nrow(x)) >= i_ini & !is.na(c1) & grepl("^[A-Z]?[0-9]", c1))
  i_cod <- i_cod[i_cod < which(seq_len(nrow(x)) > i_ini & grepl("^Fuente", c1))[1]]
  filas <- tibble::tibble(codigo = gsub("\\s+", "", c1[i_cod]), nombre = x[[2]][i_cod])
  columnas <- tibble::tibble(codigo = gsub("\\s+", "", cods_col[j_act]), nombre = noms_col[j_act])
  Z <- vapply(j_act, function(j) a_numero(x[[j]][i_cod]), numeric(length(i_cod)))
  Z[is.na(Z)] <- 0
  dimnames(Z) <- list(filas$codigo, columnas$codigo)

  df <- tibble::tibble(codigo = filas$codigo, nombre = filas$nombre,
                       total_consumo_intermedio = a_numero(x[[j_tot]][i_cod]))
  for (k in seq_along(j_df)) {
    if (is.na(nombre_df[k])) next
    v <- a_numero(x[[j_df[k]]][i_cod])
    if (all(is.na(v))) next
    nombre <- normalizar_columna(nombre_df[k])
    if (nombre %in% names(df)) nombre <- paste0(nombre, "_", k)
    df[[nombre]] <- v
  }

  # Filas adicionales (valor agregado, producción, totales...)
  i_extra <- which(seq_len(nrow(x)) > max(i_cod) & is.na(c1) & !is.na(x[[2]]))
  extra <- dplyr::bind_rows(lapply(i_extra, function(i) {
    v <- a_numero(unlist(x[i, j_act]))
    if (all(is.na(v))) return(NULL)
    tibble::tibble(concepto = gsub("\\s+", " ", trimws(x[[2]][i])),
                   columna = columnas$codigo, valor = v)
  }))

  estructura <- list(Z = Z, demanda_final = df, filas_extra = extra,
                     filas = filas, columnas = columnas,
                     meta = list(titulo = titulo, anio = anio, hoja = hoja,
                                 unidad = "Miles de millones de pesos corrientes"))
  class(estructura) <- "spl_mip"
  estructura
}

normalizar_columna <- function(x) {
  x <- tolower(stringi::stri_trans_general(x, "Latin-ASCII"))
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

#' @export
print.spl_mip <- function(x, ...) {
  cli::cli_text("{.strong Matriz del DANE} ({x$meta$fuente %||% 'DANE'})")
  cli::cli_text("Tipo: {x$meta$tipo %||% ''} | Enfoque: {x$meta$enfoque %||% ''} | A\u00f1o: {x$meta$anio}")
  cli::cli_text("Consumo intermedio Z: {nrow(x$Z)} filas x {ncol(x$Z)} columnas; total = {format(round(sum(x$Z)), big.mark = '.', decimal.mark = ',')} ({x$meta$unidad})")
  cli::cli_text("Demanda final: {.field {setdiff(names(x$demanda_final), c('codigo', 'nombre'))}}")
  if (nrow(x$filas_extra)) cli::cli_text("Filas adicionales: {.val {unique(x$filas_extra$concepto)}}")
  invisible(x)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
