#' Pobreza monetaria, desigualdad y pobreza multidimensional
#'
#' Reúne en una tabla por departamento la incidencia de la pobreza monetaria
#' y de la pobreza monetaria extrema, el coeficiente de Gini (Gran Encuesta
#' Integrada de Hogares) y el índice de pobreza multidimensional (IPM) total,
#' en cabeceras y en centros poblados y rural disperso.
#'
#' @param anio Año o años. `NULL` devuelve el último disponible; `"todos"`
#'   devuelve la serie completa.
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param actualizar Si es `TRUE` vuelve a descargar los archivos del DANE.
#' @return Un `tibble` con `cod_depto`, `depto`, `anio`, `pobreza_monetaria`
#'   (%), `pobreza_extrema` (%), `gini`, `ipm` (%), `ipm_cabecera` (%) e
#'   `ipm_rural` (%).
#' @details La pobreza monetaria y el Gini se publican para 23 departamentos
#'   y Bogotá: Arauca, Casanare, Putumayo, San Andrés, Amazonas, Guainía,
#'   Guaviare, Vaupés y Vichada aparecen con `NA` en esas columnas. El IPM
#'   cubre los 33 departamentos.
#' @export
#' @examples
#' \dontrun{
#' spl_datos_social()
#' }
spl_datos_social <- function(anio = NULL, depto = NULL, actualizar = FALSE) {
  datos <- con_cache("social", actualizar, function() {
    rp <- descargar(url_fuente("pobreza_monetaria"), actualizar = actualizar)
    ri <- descargar(url_fuente("ipm"), actualizar = actualizar)
    leer_social(rp, ri)
  })
  datos <- filtrar_anio(datos, anio)
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  datos
}

leer_social <- function(ruta_pm, ruta_ipm) {
  hojas <- readxl::excel_sheets(ruta_pm)
  hoja <- function(p) hojas[grepl(p, hojas)][1]
  pm <- leer_tabla_anios(ruta_pm, hoja("^Pobreza Monetaria")) |> dplyr::rename(pobreza_monetaria = "valor")
  pe <- leer_tabla_anios(ruta_pm, hoja("^Pobreza Extrema")) |> dplyr::rename(pobreza_extrema = "valor")
  gi <- leer_tabla_anios(ruta_pm, hoja("^Gini")) |> dplyr::rename(gini = "valor")
  monetaria <- pm |>
    dplyr::full_join(pe, by = c("depto_texto", "anio")) |>
    dplyr::full_join(gi, by = c("depto_texto", "anio")) |>
    con_codigo_depto()

  ipm <- leer_ipm(ruta_ipm)
  dv <- spl_divipola("depto")
  base <- tidyr::expand_grid(cod_depto = dv$cod_depto,
                             anio = sort(unique(c(monetaria$anio, ipm$anio))))
  base |>
    dplyr::left_join(dplyr::select(monetaria, -"depto"), by = c("cod_depto", "anio")) |>
    dplyr::left_join(dplyr::select(ipm, -"depto"), by = c("cod_depto", "anio")) |>
    dplyr::mutate(depto = dv$depto[match(.data$cod_depto, dv$cod_depto)], .after = "cod_depto")
}

leer_ipm <- function(ruta) {
  hojas <- readxl::excel_sheets(ruta)
  x <- leer_hoja(ruta, hojas[grepl("^IPM_Departamentos", hojas)][1])
  enc <- which(x[[1]] == "Departamento")[1]
  anios <- unlist(x[enc, ])
  # Los años están en la primera de tres columnas (total, cabeceras, rural)
  cols <- which(!is.na(a_anio(anios)))
  cuerpo <- x[(enc + 2):nrow(x), ]
  cuerpo <- cuerpo[!is.na(cuerpo[[1]]) & !is.na(a_numero(cuerpo[[2]])), ]
  dplyr::bind_rows(lapply(cols, function(j) {
    tibble::tibble(depto_texto = cuerpo[[1]], anio = a_anio(anios[j]),
                   ipm = a_numero(cuerpo[[j]]), ipm_cabecera = a_numero(cuerpo[[j + 1]]),
                   ipm_rural = a_numero(cuerpo[[j + 2]]))
  })) |>
    con_codigo_depto()
}
