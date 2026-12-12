#' Códigos DIVIPOLA de departamentos y municipios
#'
#' Tabla de la División Político-Administrativa de Colombia (DIVIPOLA) del
#' DANE, con códigos de 2 dígitos para departamentos y de 5 dígitos para
#' municipios. Estos códigos son la llave de todas las tablas del paquete.
#'
#' @format Un `tibble` con una fila por municipio (incluye áreas no
#'   municipalizadas) y las columnas:
#' \describe{
#'   \item{cod_depto}{Código DIVIPOLA del departamento (2 dígitos).}
#'   \item{depto}{Nombre del departamento.}
#'   \item{cod_mpio}{Código DIVIPOLA del municipio (5 dígitos).}
#'   \item{mpio}{Nombre del municipio.}
#'   \item{tipo}{Municipio, Isla o Área no municipalizada.}
#'   \item{lon, lat}{Coordenadas de la cabecera municipal.}
#'   \item{depto_oficial, mpio_oficial}{Nombres tal como aparecen en la DIVIPOLA.}
#' }
#' @source DANE, DIVIPOLA - Códigos municipios, datos.gov.co (conjunto
#'   gdxc-w37w). Script de construcción en `data-raw/divipola.R`.
"divipola"

#' Tabla DIVIPOLA de departamentos o municipios
#'
#' @param nivel `"mpio"` (una fila por municipio) o `"depto"` (una fila por
#'   departamento, con el número de municipios).
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @return Un `tibble`.
#' @export
#' @examples
#' spl_divipola("depto")
#' spl_divipola("mpio", depto = "Atlántico")
spl_divipola <- function(nivel = c("mpio", "depto"), depto = NULL) {
  nivel <- match.arg(nivel)
  d <- splcolombia::divipola
  if (!is.null(depto)) d <- d[d$cod_depto %in% spl_codigo_depto(depto), ]
  if (nivel == "mpio") return(d)
  d |>
    dplyr::group_by(.data$cod_depto, .data$depto, .data$depto_oficial) |>
    dplyr::summarise(n_mpios = dplyr::n(), .groups = "drop") |>
    dplyr::arrange(.data$cod_depto)
}
