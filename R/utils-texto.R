# Normaliza texto para comparar nombres: sin tildes, mayúsculas, sin
# puntuación y con espacios simples.
normalizar_texto <- function(x) {
  x <- stringi::stri_trans_general(as.character(x), "Latin-ASCII")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9 ]", " ", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# Alias de departamentos frecuentes en registros administrativos.
.alias_depto <- c(
  "BOGOTA" = "11", "BOGOTA D C" = "11", "BOGOTA DC" = "11", "DISTRITO CAPITAL" = "11",
  "SANTAFE DE BOGOTA" = "11", "SANTA FE DE BOGOTA" = "11", "BOGOTA DISTRITO CAPITAL" = "11",
  "VALLE" = "76", "GUAJIRA" = "44", "NORTE SANTANDER" = "54", "N SANTANDER" = "54",
  "SAN ANDRES" = "88", "SAN ANDRES Y PROVIDENCIA" = "88",
  "SAN ANDRES PROVIDENCIA Y SANTA CATALINA" = "88",
  "ARCHIPIELAGO DE SAN ANDRES" = "88", "SAN ANDRES ISLAS" = "88", "SAN ANDRES ISLA" = "88",
  "ARCHIPIELAGO DE SAN ANDRES PROVIDENCIA Y SANTA CATALINA" = "88",
  "ARCHIPIELAGO DE SAN ANDRES PROVIDENCIA Y" = "88"
)

#' Convertir nombres o códigos de departamento a código DIVIPOLA
#'
#' @param depto Vector con nombres ("Atlántico", "ATLANTICO", "Valle") o
#'   códigos ("08", "8") de departamento.
#' @param error Si es `TRUE` (por defecto) se detiene cuando algún valor no se
#'   reconoce; si es `FALSE` devuelve `NA` para esos valores.
#' @return Vector de códigos DIVIPOLA de 2 dígitos.
#' @export
#' @examples
#' spl_codigo_depto(c("Atlántico", "8", "Norte de Santander", "Bogotá"))
spl_codigo_depto <- function(depto, error = TRUE) {
  if (is.null(depto)) return(NULL)
  deptos <- spl_divipola("depto")
  x <- trimws(as.character(depto))
  res <- rep(NA_character_, length(x))
  es_num <- grepl("^[0-9]{1,2}$", x)
  res[es_num] <- sprintf("%02d", as.integer(x[es_num]))
  res[es_num & !res %in% deptos$cod_depto] <- NA_character_
  n <- normalizar_texto(x[!es_num])
  claves <- c(stats::setNames(deptos$cod_depto, normalizar_texto(deptos$depto)),
              stats::setNames(deptos$cod_depto, normalizar_texto(deptos$depto_oficial)),
              .alias_depto)
  res[!es_num] <- unname(claves[n])
  # Variantes largas del nombre del archipiélago
  res[!es_num][is.na(res[!es_num]) & grepl("SAN ANDRES", n)] <- "88"
  if (error && anyNA(res[!is.na(x)])) {
    malos <- unique(x[is.na(res) & !is.na(x)])
    cli::cli_abort("No se reconoce el departamento: {.val {malos}}.", call = NULL)
  }
  res
}
