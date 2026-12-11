#' PIB departamental por actividad económica
#'
#' Valor agregado de cada departamento en las 12 agrupaciones de actividades
#' (secciones CIIU Rev. 4 A.C.) de las cuentas departamentales del DANE,
#' base 2015, además del valor agregado total, los impuestos y el PIB.
#'
#' @param anio Año o años a devolver. `NULL` (por defecto) devuelve el último
#'   disponible; `"todos"` devuelve la serie completa (desde 2005).
#' @param precios `"corrientes"` (miles de millones de pesos corrientes) o
#'   `"constantes"` (series encadenadas de volumen, año de referencia 2015).
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param actualizar Si es `TRUE` vuelve a descargar el archivo del DANE.
#' @return Un `tibble` en formato largo con `cod_depto`, `depto`, `anio`,
#'   `estado` (`"pr"` preliminar, `"p"` provisional o `"definitivo"`),
#'   `cod_actividad` (A, B, C, D+E, ... y además `VA`, `IMP` y `PIB`),
#'   `actividad` y `valor` (miles de millones de pesos).
#' @export
#' @examples
#' \dontrun{
#' pib <- spl_datos_pib()
#' spl_datos_pib(depto = "Atlántico", anio = 2020:2025)
#' }
spl_datos_pib <- function(anio = NULL, precios = c("corrientes", "constantes"),
                          depto = NULL, actualizar = FALSE) {
  precios <- match.arg(precios)
  hoja <- if (precios == "corrientes") "Cuadro 1" else "Cuadro 2"
  datos <- con_cache(paste0("pib_depto_", precios), actualizar, function() {
    ruta <- descargar(url_fuente("pib_departamento"), actualizar = actualizar)
    leer_pib_departamento(ruta, hoja)
  })
  datos <- filtrar_anio(datos, anio)
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  datos
}

leer_pib_departamento <- function(ruta, hoja) {
  x <- leer_hoja(ruta, hoja)
  c1 <- x[[1]]
  titulos <- which(grepl(":\\s*valor agregado", c1, ignore.case = TRUE))
  bloques <- lapply(seq_along(titulos), function(k) {
    i <- titulos[k]
    nombre <- trimws(sub(":.*$", "", c1[i]))
    fin_bloque <- if (k < length(titulos)) titulos[k + 1] - 1 else nrow(x)
    enc <- i + which(grepl("^Clasificaci", c1[(i + 1):fin_bloque]))[1]
    fila_pib <- enc + which(grepl("^PIB", x[[3]][(enc + 1):fin_bloque]))[1]
    etiquetas <- unlist(x[enc, ])
    cols <- 4:length(etiquetas)
    cols <- cols[seq_len(which(is.na(a_anio(etiquetas[cols])))[1] - 1)]
    cuerpo <- x[(enc + 1):fila_pib, ]
    cod <- gsub("\\s+", "", cuerpo[[2]])
    act <- trimws(cuerpo[[3]])
    cod[is.na(cod) & grepl("^Valor agregado", act)] <- "VA"
    cod[is.na(cod) & grepl("^Impuestos", act)] <- "IMP"
    cod[is.na(cod) & grepl("^PIB", act)] <- "PIB"
    dplyr::bind_rows(lapply(cols, function(j) {
      tibble::tibble(depto_texto = nombre, anio = a_anio(etiquetas[j]),
                     estado = estado_cifra(etiquetas[j]),
                     cod_actividad = cod, actividad = act,
                     valor = a_numero(cuerpo[[j]]))
    }))
  })
  res <- dplyr::bind_rows(bloques) |>
    dplyr::filter(!is.na(.data$cod_actividad))
  res <- con_codigo_depto(res)
  res[, c("cod_depto", "depto", "anio", "estado", "cod_actividad", "actividad", "valor")]
}

estado_cifra <- function(etiqueta) {
  s <- gsub("[0-9\\s]", "", etiqueta, perl = TRUE)
  ifelse(s == "pr", "pr", ifelse(s == "p", "p", "definitivo"))
}
