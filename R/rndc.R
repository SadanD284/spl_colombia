#' Leer y estandarizar archivos del RNDC
#'
#' Lee archivos locales del Registro Nacional de Despachos de Carga (RNDC,
#' Ministerio de Transporte) en formato CSV, TXT o Excel, identifica las
#' columnas de origen, destino, valores, flete, peso y fecha, y convierte
#' origen y destino a códigos DIVIPOLA de municipio.
#'
#' La función reconoce los nombres de columna más comunes (por ejemplo
#' `MUNICIPIO_ORIGEN`, `CODIGO_ORIGEN`, `VALOR_FLETE`, `KILOGRAMOS`). Si sus
#' archivos usan otros nombres, indíquelos con `columnas`.
#'
#' @param ruta Ruta a un archivo, a varios archivos o a una carpeta (se leen
#'   todos los `.csv`, `.txt`, `.xlsx` y `.xls` que contenga).
#' @param columnas Lista opcional que asigna nombres de columna del archivo a
#'   los campos estándar: `origen`, `destino`, `valor_mercancia`, `flete`,
#'   `peso_kg`, `fecha`, `producto`. Por ejemplo
#'   `list(origen = "CIUDAD_CARGUE", destino = "CIUDAD_DESCARGUE")`.
#' @param sep Separador de los archivos de texto. `NULL` lo detecta.
#' @param hoja Hoja de los archivos Excel (número o nombre).
#' @return Un `tibble` con `cod_mpio_origen`, `cod_mpio_destino`,
#'   `cod_depto_origen`, `cod_depto_destino`, `intra_depto` (lógico) y los
#'   campos estándar encontrados, seguido de las columnas originales.
#' @export
#' @examples
#' ruta <- system.file("extdata", "rndc_ejemplo.csv", package = "splcolombia")
#' spl_leer_rndc(ruta)
spl_leer_rndc <- function(ruta, columnas = list(), sep = NULL, hoja = 1) {
  archivos <- unlist(lapply(ruta, function(r) {
    if (dir.exists(r)) list.files(r, pattern = "\\.(csv|txt|xlsx|xls)$", full.names = TRUE,
                                  ignore.case = TRUE) else r
  }))
  if (!length(archivos)) cli::cli_abort("No se encontraron archivos en {.path {ruta}}.", call = NULL)
  faltan <- archivos[!file.exists(archivos)]
  if (length(faltan)) cli::cli_abort("No existe{?n}: {.path {faltan}}.", call = NULL)

  datos <- dplyr::bind_rows(lapply(archivos, leer_archivo_tabular, sep = sep, hoja = hoja))
  names(datos) <- normalizar_columna(names(datos))

  patrones <- list(
    origen = c("^cod.*origen", "origen.*cod", "municipio_origen", "ciudad_origen",
               "origen", "cargue"),
    destino = c("^cod.*destino", "destino.*cod", "municipio_destino", "ciudad_destino",
                "destino", "descargue"),
    valor_mercancia = c("valor_mercancia", "valor_carga", "valor_declarado", "^valor$"),
    flete = c("flete", "valor_pactado", "valor_viaje"),
    peso_kg = c("kilogramos", "kilos", "peso", "^kg"),
    fecha = c("fecha_expedicion", "fecha_manifiesto", "fecha"),
    producto = c("mercancia", "producto", "naturaleza", "descripcion")
  )
  usadas <- character()
  elegidas <- list()
  for (campo in names(patrones)) {
    if (!is.null(columnas[[campo]])) {
      col <- normalizar_columna(columnas[[campo]])
      if (!col %in% names(datos)) cli::cli_abort("No existe la columna {.val {columnas[[campo]]}}.", call = NULL)
    } else {
      col <- NA_character_
      for (p in patrones[[campo]]) {
        cand <- setdiff(grep(p, names(datos), value = TRUE), usadas)
        if (campo %in% c("valor_mercancia")) cand <- setdiff(cand, grep("flete", cand, value = TRUE))
        if (length(cand)) { col <- cand[1]; break }
      }
    }
    if (!is.na(col)) { elegidas[[campo]] <- col; usadas <- c(usadas, col) }
  }
  if (is.null(elegidas$origen) || is.null(elegidas$destino)) {
    cli::cli_abort(c(
      "No se identificaron las columnas de origen y destino.",
      "i" = "Columnas del archivo: {.val {names(datos)}}.",
      "i" = "Ind\u00edquelas con {.code columnas = list(origen = ..., destino = ...)}."
    ), call = NULL)
  }
  cli::cli_inform(c("i" = "Columnas usadas: {paste(names(elegidas), unlist(elegidas), sep = ' = ', collapse = '; ')}."))

  res <- tibble::tibble(
    cod_mpio_origen = a_codigo_mpio(datos[[elegidas$origen]]),
    cod_mpio_destino = a_codigo_mpio(datos[[elegidas$destino]])
  )
  res$cod_depto_origen <- substr(res$cod_mpio_origen, 1, 2)
  res$cod_depto_destino <- substr(res$cod_mpio_destino, 1, 2)
  res$intra_depto <- res$cod_depto_origen == res$cod_depto_destino
  for (campo in c("valor_mercancia", "flete", "peso_kg")) {
    if (!is.null(elegidas[[campo]])) res[[campo]] <- a_numero_flexible(datos[[elegidas[[campo]]]])
  }
  if (!is.null(elegidas$fecha)) res$fecha <- a_fecha(datos[[elegidas$fecha]])
  if (!is.null(elegidas$producto)) res$producto <- as.character(datos[[elegidas$producto]])
  sin <- sum(is.na(res$cod_mpio_origen) | is.na(res$cod_mpio_destino))
  if (sin) cli::cli_warn("{sin} registro{?s} sin c\u00f3digo DIVIPOLA de origen o destino.")
  dplyr::bind_cols(res, datos[, setdiff(names(datos), unlist(elegidas)), drop = FALSE])
}

leer_archivo_tabular <- function(archivo, sep = NULL, hoja = 1) {
  ext <- tolower(tools::file_ext(archivo))
  if (ext %in% c("xlsx", "xls")) {
    return(suppressMessages(readxl::read_excel(archivo, sheet = hoja, col_types = "text")))
  }
  lineas <- readLines(archivo, n = 5, warn = FALSE, encoding = "UTF-8")
  if (is.null(sep)) {
    conteos <- vapply(c(";", ",", "\t", "|"), function(s) sum(lengths(strsplit(lineas[1], s, fixed = TRUE))), 0)
    sep <- names(which.max(conteos))
  }
  enc <- if (any(!validUTF8(lineas))) "latin1" else "UTF-8"
  utils::read.table(archivo, sep = sep, header = TRUE, quote = "\"", colClasses = "character",
                    fileEncoding = enc, check.names = FALSE, comment.char = "",
                    na.strings = c("", "NA"), stringsAsFactors = FALSE) |>
    tibble::as_tibble()
}

# Convierte códigos (5 u 8 dígitos) o nombres de municipio a DIVIPOLA.
a_codigo_mpio <- function(x) {
  x <- trimws(as.character(x))
  res <- rep(NA_character_, length(x))
  num <- grepl("^[0-9]+(\\.0+)?$", x)
  d <- sub("\\.0+$", "", x[num])
  d <- ifelse(nchar(d) %in% c(4, 7), paste0("0", d), d)
  res[num] <- substr(d, 1, 5)
  res[num][!res[num] %in% splcolombia::divipola$cod_mpio] <- NA_character_
  if (any(!num & !is.na(x))) {
    u <- unique(x[!num & !is.na(x)])
    cod <- suppressWarnings(spl_homologar_mpio(u))
    # Formato "MUNICIPIO DEPARTAMENTO" sin separador: probar con el depto al final
    faltan <- is.na(cod)
    if (any(faltan)) cod[faltan] <- homologar_con_depto_final(u[faltan])
    res[!num & !is.na(x)] <- cod[match(x[!num & !is.na(x)], u)]
  }
  res
}

homologar_con_depto_final <- function(x) {
  deptos <- spl_divipola("depto")
  nombres <- unique(c(normalizar_texto(deptos$depto), names(.alias_depto)))
  nombres <- nombres[order(-nchar(nombres))]
  vapply(x, function(t) {
    n <- normalizar_texto(t)
    for (d in nombres) {
      if (endsWith(n, paste0(" ", d))) {
        m <- trimws(substr(n, 1, nchar(n) - nchar(d)))
        return(suppressWarnings(spl_homologar_mpio(m, depto = spl_codigo_depto(d, error = FALSE), sep = NULL)))
      }
    }
    NA_character_
  }, "", USE.NAMES = FALSE)
}

a_numero_flexible <- function(x) {
  x <- trimws(as.character(x))
  x <- gsub("[$ ]", "", x)
  # "1.234.567,89" -> "1234567.89"; "1,234,567.89" -> "1234567.89"
  coma_decimal <- grepl(",[0-9]{1,2}$", x)
  x[coma_decimal] <- gsub(",", ".", gsub(".", "", x[coma_decimal], fixed = TRUE), fixed = TRUE)
  x[!coma_decimal] <- gsub(",", "", x[!coma_decimal], fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

a_fecha <- function(x) {
  x <- as.character(x)
  formatos <- c("%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d", "%d-%m-%Y", "%Y%m%d")
  for (f in formatos) {
    d <- as.Date(substr(x, 1, 10), format = f)
    if (mean(!is.na(d[!is.na(x)])) > 0.9) return(d)
  }
  num <- suppressWarnings(as.numeric(x))
  if (mean(!is.na(num[!is.na(x)])) > 0.9) return(as.Date(num, origin = "1899-12-30"))
  x
}
