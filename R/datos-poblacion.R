#' Población, ruralidad y densidad
#'
#' Proyecciones de población del DANE (Censo 2018, serie 2018-2042) por
#' municipio o departamento, con la población en cabeceras y en centros
#' poblados y rural disperso. Si el paquete `sf` está instalado, añade el
#' área oficial del Marco Geoestadístico Nacional y la densidad.
#'
#' @param nivel `"depto"` o `"mpio"`.
#' @param anio Año de la proyección (2018-2042). Por defecto, el año en curso.
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param con_area Si es `TRUE` (por defecto cuando `sf` está instalado)
#'   añade `area_km2` y `densidad` (habitantes por km\eqn{^2}).
#' @param actualizar Si es `TRUE` vuelve a descargar el archivo del DANE.
#' @return Un `tibble` con `pob_total`, `pob_cabecera`, `pob_rural`
#'   (centros poblados y rural disperso), `pct_rural` y, si se pide,
#'   `area_km2` y `densidad`.
#' @export
#' @examples
#' \dontrun{
#' spl_datos_poblacion("depto")
#' spl_datos_poblacion("mpio", depto = "Atlántico", anio = 2025)
#' }
spl_datos_poblacion <- function(nivel = c("depto", "mpio"), anio = NULL, depto = NULL,
                                con_area = requireNamespace("sf", quietly = TRUE),
                                actualizar = FALSE) {
  nivel <- match.arg(nivel)
  if (is.null(anio)) anio <- min(as.integer(format(Sys.Date(), "%Y")), 2042L)
  datos <- con_cache("poblacion_mpio", actualizar, function() {
    ruta <- descargar(url_fuente("poblacion_mpio"), actualizar = actualizar)
    leer_poblacion_mpio(ruta)
  })
  datos <- filtrar_anio(datos, anio)
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  if (nivel == "depto") {
    datos <- datos |>
      dplyr::group_by(.data$cod_depto, .data$depto, .data$anio) |>
      dplyr::summarise(dplyr::across(c("pob_total", "pob_cabecera", "pob_rural"), sum),
                       .groups = "drop")
  }
  datos$pct_rural <- 100 * datos$pob_rural / datos$pob_total
  if (con_area) {
    g <- sf::st_drop_geometry(spl_geometria(nivel))
    llave <- if (nivel == "mpio") "cod_mpio" else "cod_depto"
    datos$area_km2 <- g$area_km2[match(datos[[llave]], g[[llave]])]
    datos$densidad <- datos$pob_total / datos$area_km2
  }
  datos
}

leer_poblacion_mpio <- function(ruta) {
  hojas <- readxl::excel_sheets(ruta)
  x <- suppressMessages(readxl::read_excel(ruta, sheet = hojas[length(hojas)], skip = 5,
                                           col_types = "text"))
  names(x) <- c("cod_depto", "depto", "cod_mpio", "mpio", "anio", "area", "pob")
  x <- x[grepl("^[0-9]{5}$", x$cod_mpio), ]
  x$anio <- as.integer(x$anio)
  x$pob <- a_numero(x$pob)
  x$area <- ifelse(grepl("^Cabecera", x$area), "pob_cabecera",
                   ifelse(grepl("^Total", x$area), "pob_total", "pob_rural"))
  x |>
    dplyr::select("cod_depto", "cod_mpio", "anio", "area", "pob") |>
    tidyr::pivot_wider(names_from = "area", values_from = "pob") |>
    agregar_nombres_mpio() |>
    dplyr::select("cod_depto", "depto", "cod_mpio", "mpio", "anio",
                  "pob_total", "pob_cabecera", "pob_rural")
}
