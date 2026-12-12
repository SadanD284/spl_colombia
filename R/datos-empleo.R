#' Ocupados por departamento y rama (GEIH)
#'
#' Tabla incluida en el paquete con los ocupados de cada departamento por
#' división CIIU Rev. 4 A.C. (2 dígitos), estimados con los microdatos
#' anuales de la Gran Encuesta Integrada de Hogares del DANE. Se construye
#' con `data-raw/empleo_geih.R`.
#'
#' @format Un `tibble` con `cod_depto`, `division` (CIIU a 2 dígitos),
#'   `seccion`, `fuente_factor`, `ocupados`, `asalariados` (incluye
#'   jornaleros y empleo doméstico), `cuenta_propia`, `patrones`,
#'   `cotizan_pension` (cotizan o ya están pensionados), `rurales` (centros
#'   poblados y rural disperso), `n_muestra` (personas encuestadas) y `anio`.
#' @details Para 23 departamentos se usa el factor de expansión
#'   departamental anual (`FEX_DPTO`) y para Bogotá el factor mensual
#'   (`FEX_C18`) dividido entre 12. En Arauca, Casanare, Putumayo, San Andrés,
#'   Amazonas, Guainía, Guaviare, Vaupés y Vichada la encuesta mensual solo
#'   cubre parte del territorio, así que sus cifras subestiman el empleo
#'   (`fuente_factor = "FEX_C18/12"`); [spl_datos_empleo()] las excluye por
#'   defecto.
#' @source DANE, Gran Encuesta Integrada de Hogares 2025, módulo de ocupados,
#'   y Factores de expansión departamental 2025 (microdatos.dane.gov.co).
"empleo_geih"

.deptos_parciales <- c("81", "85", "86", "88", "91", "94", "95", "97", "99")

#' Empleo por departamento y rama de actividad
#'
#' Devuelve los ocupados de la GEIH por departamento y sección (o división)
#' CIIU, listos para [spl_lq()], [spl_slq()] o [spl_iept()].
#'
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param nivel `"seccion"` (21 secciones, por defecto) o `"division"`
#'   (CIIU a 2 dígitos).
#' @param incluir_parciales Si es `TRUE` incluye los nueve departamentos en
#'   los que la GEIH mensual no cubre todo el territorio (sus cifras
#'   subestiman el empleo).
#' @param n_min Tamaño de muestra mínimo: las celdas con menos personas
#'   encuestadas quedan marcadas en `precision_baja`.
#' @return Un `tibble` con `cod_depto`, `depto`, `anio`, la sección o
#'   división, `ocupados`, `asalariados`, `cuenta_propia`, `patrones`,
#'   `cotizan_pension`, `rurales`, `n_muestra` y `precision_baja`.
#' @export
#' @examples
#' emp <- spl_datos_empleo()
#' spl_slq(emp, ocupados, seccion, cod_depto)
spl_datos_empleo <- function(depto = NULL, nivel = c("seccion", "division"),
                             incluir_parciales = FALSE, n_min = 30) {
  nivel <- match.arg(nivel)
  x <- splcolombia::empleo_geih
  if (!incluir_parciales) x <- x[!x$cod_depto %in% .deptos_parciales, ]
  if (!is.null(depto)) x <- x[x$cod_depto %in% spl_codigo_depto(depto), ]
  grupo <- c("cod_depto", "anio", if (nivel == "seccion") "seccion" else c("division", "seccion"))
  x <- x |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grupo))) |>
    dplyr::summarise(dplyr::across(c("ocupados", "asalariados", "cuenta_propia", "patrones",
                                     "cotizan_pension", "rurales", "n_muestra"), sum),
                     .groups = "drop")
  x$precision_baja <- x$n_muestra < n_min
  x <- agregar_nombres_depto(x)
  x
}

agregar_nombres_depto <- function(df) {
  dv <- splcolombia::divipola
  df$depto <- dv$depto[match(df$cod_depto, dv$cod_depto)]
  df[, c("cod_depto", "depto", setdiff(names(df), c("cod_depto", "depto")))]
}
