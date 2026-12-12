#' Carpeta de caché del paquete
#'
#' Las descargas (archivos del DANE, consultas a datos.gov.co, geometrías)
#' se guardan en una carpeta local para no repetirlas. Por defecto es la
#' carpeta de usuario que asigna R (`tools::R_user_dir("splcolombia", "cache")`).
#' Se puede cambiar con `options(splcolombia.cache = "ruta/a/carpeta")`, útil
#' en Google Colab para guardar la caché en Google Drive.
#'
#' @return Ruta (texto) de la carpeta de caché. La crea si no existe.
#' @export
#' @examples
#' spl_cache_dir()
spl_cache_dir <- function() {
  d <- getOption("splcolombia.cache", tools::R_user_dir("splcolombia", "cache"))
  if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

#' Borrar la caché local de descargas
#'
#' @param patron Expresión regular opcional para borrar solo algunos archivos
#'   (por ejemplo `"PIB"`). Si es `NULL` se borra todo.
#' @return Invisiblemente, los archivos borrados.
#' @export
#' @examples
#' \dontrun{
#' spl_cache_limpiar()
#' spl_cache_limpiar("MIP")
#' }
spl_cache_limpiar <- function(patron = NULL) {
  archivos <- list.files(spl_cache_dir(), full.names = TRUE, recursive = TRUE)
  if (!is.null(patron)) archivos <- archivos[grepl(patron, basename(archivos))]
  if (length(archivos) == 0) {
    cli::cli_inform("La cach\u00e9 no tiene archivos que borrar.")
    return(invisible(character()))
  }
  unlink(archivos)
  cli::cli_inform("Se borraron {length(archivos)} archivo{?s} de la cach\u00e9.")
  invisible(archivos)
}

# Descarga un archivo a la caché (si no está ya) y devuelve su ruta local.
descargar <- function(url, archivo = basename(url), actualizar = FALSE) {
  ruta <- file.path(spl_cache_dir(), archivo)
  if (file.exists(ruta) && !actualizar) return(ruta)
  cli::cli_inform("Descargando {.url {url}}")
  tmp <- tempfile(fileext = paste0(".", tools::file_ext(archivo)))
  req <- httr2::request(url) |>
    httr2::req_user_agent("splcolombia (paquete R; https://github.com/SadanD284/spl_colombia)") |>
    httr2::req_timeout(900) |>
    httr2::req_retry(max_tries = 3)
  resp <- tryCatch(
    httr2::req_perform(req, path = tmp),
    error = function(e) {
      cli::cli_abort(c(
        "No se pudo descargar {.url {url}}.",
        "i" = "Revise su conexi\u00f3n a internet o si la fuente cambi\u00f3 de direcci\u00f3n (vea {.fn spl_fuentes}).",
        "x" = conditionMessage(e)
      ), call = NULL)
    }
  )
  tipo <- httr2::resp_content_type(resp)
  if (identical(tipo, "text/html") && tools::file_ext(archivo) %in% c("xlsx", "xls", "zip")) {
    cli::cli_abort(c(
      "La fuente devolvi\u00f3 una p\u00e1gina web en lugar del archivo {.file {archivo}}.",
      "i" = "Es posible que el DANE haya cambiado el nombre del archivo. Vea {.fn spl_fuentes}."
    ), call = NULL)
  }
  file.copy(tmp, ruta, overwrite = TRUE)
  unlink(tmp)
  ruta
}

# Consulta paginada a la API SODA de datos.gov.co. Devuelve un data.frame
# con todas las columnas como texto.
consultar_socrata <- function(id, ..., paso = 50000, max_filas = Inf) {
  url <- paste0("https://www.datos.gov.co/resource/", id, ".json")
  parametros <- list(...)
  partes <- list()
  offset <- 0
  repeat {
    req <- httr2::request(url) |>
      httr2::req_url_query(!!!parametros, `$limit` = paso, `$offset` = offset) |>
      httr2::req_user_agent("splcolombia (paquete R)") |>
      httr2::req_timeout(900) |>
      httr2::req_retry(max_tries = 3)
    resp <- tryCatch(
      httr2::req_perform(req),
      error = function(e) {
        cli::cli_abort(c(
          "Fall\u00f3 la consulta a datos.gov.co (conjunto {.val {id}}).",
          "x" = conditionMessage(e)
        ), call = NULL)
      }
    )
    lote <- jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE)
    if (length(lote) == 0 || NROW(lote) == 0) break
    partes[[length(partes) + 1]] <- as.data.frame(lote, stringsAsFactors = FALSE)
    offset <- offset + NROW(lote)
    if (NROW(lote) < paso || offset >= max_filas) break
  }
  if (length(partes) == 0) return(data.frame())
  dplyr::bind_rows(partes)
}

# Lee y guarda en caché (formato rds) el resultado de una función costosa.
con_cache <- function(nombre, actualizar, f) {
  ruta <- file.path(spl_cache_dir(), paste0(nombre, ".rds"))
  if (file.exists(ruta) && !actualizar) return(readRDS(ruta))
  res <- f()
  saveRDS(res, ruta)
  res
}
