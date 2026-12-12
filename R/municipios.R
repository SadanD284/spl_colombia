#' Secciones de la CIIU Rev. 4 A.C.
#' @noRd
.secciones_ciiu <- c(
  A = "Agricultura, ganader\u00eda, silvicultura y pesca",
  B = "Explotaci\u00f3n de minas y canteras",
  C = "Industrias manufactureras",
  D = "Electricidad, gas y vapor",
  E = "Agua, alcantarillado y residuos",
  F = "Construcci\u00f3n",
  G = "Comercio y reparaci\u00f3n de veh\u00edculos",
  H = "Transporte y almacenamiento",
  I = "Alojamiento y comida",
  J = "Informaci\u00f3n y comunicaciones",
  K = "Actividades financieras y de seguros",
  L = "Actividades inmobiliarias",
  M = "Actividades profesionales y t\u00e9cnicas",
  N = "Servicios administrativos y de apoyo",
  O = "Administraci\u00f3n p\u00fablica y defensa",
  P = "Educaci\u00f3n",
  Q = "Salud y asistencia social",
  R = "Actividades art\u00edsticas y recreativas",
  S = "Otras actividades de servicios",
  T = "Hogares como empleadores",
  U = "Organizaciones extraterritoriales"
)

#' Base municipal de un departamento
#'
#' Reúne en una sola tabla, para los municipios de un departamento, la
#' población, la ruralidad, el valor agregado municipal y las sociedades
#' reportantes a la Superintendencia de Sociedades, con los polígonos del
#' Marco Geoestadístico Nacional. Es la entrada de [spl_moran()],
#' [spl_lisa()], [spl_gi()] y [spl_identificar()].
#'
#' @param depto Nombre o código DIVIPOLA del departamento.
#' @param anio Año del valor agregado municipal y de la población. `NULL`
#'   usa el último año del valor agregado.
#' @param empresas Si es `TRUE` (por defecto) añade las sociedades de
#'   Supersociedades. La primera descarga de un año tarda unos minutos.
#' @param anio_empresas Año de los estados financieros (ver
#'   [spl_datos_supersoc()]).
#' @param solo_pymes Si es `TRUE` (por defecto) cuenta solo las sociedades
#'   que reportan con NIIF para pymes.
#' @param geometria Si es `TRUE` (por defecto, requiere `sf`) devuelve un
#'   objeto `sf` con los polígonos.
#' @return Una fila por municipio con `cod_mpio`, `mpio`, `pob_total`,
#'   `pct_rural`, `area_km2`, `densidad`, `va_total`, `va_primarias`,
#'   `va_secundarias`, `va_terciarias` (miles de millones de pesos),
#'   `peso_depto` (% del valor agregado del departamento), `va_pc`
#'   (millones de pesos por habitante), `pct_secundarias`,
#'   `pct_terciarias` y, si `empresas = TRUE`, `n_empresas`, `ingresos_empresas`
#'   (miles de millones de pesos) y `empresas_10mil` (sociedades por cada
#'   10.000 habitantes). Los municipios sin sociedades quedan con cero.
#' @details Las sociedades se ubican por su domicilio, que no siempre es el
#'   municipio donde producen, y Supersociedades solo cubre a las sociedades
#'   obligadas a reportar: los conteos subestiman el tejido empresarial de
#'   los municipios pequeños.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Norte de Santander")
#' spl_moran(m, va_pc)
#' }
spl_municipios <- function(depto, anio = NULL, empresas = TRUE, anio_empresas = NULL,
                           solo_pymes = TRUE, geometria = requireNamespace("sf", quietly = TRUE)) {
  cod <- spl_codigo_depto(depto)
  if (length(cod) != 1) cli::cli_abort("Indique un solo departamento.")
  vam <- spl_datos_vam(anio = anio, depto = cod)
  anio <- max(vam$anio)
  pob <- spl_datos_poblacion("mpio", anio = anio, depto = cod, con_area = FALSE)
  dv <- splcolombia::divipola
  base <- dv[dv$cod_depto == cod, c("cod_depto", "depto", "cod_mpio", "mpio")]
  base <- tibble::as_tibble(base)
  base$anio <- anio
  base$pob_total <- pob$pob_total[match(base$cod_mpio, pob$cod_mpio)]
  base$pct_rural <- pob$pct_rural[match(base$cod_mpio, pob$cod_mpio)]
  for (v in c("va_total", "va_primarias", "va_secundarias", "va_terciarias", "peso_depto")) {
    base[[v]] <- vam[[v]][match(base$cod_mpio, vam$cod_mpio)]
  }
  base$va_pc <- base$va_total * 1000 / base$pob_total
  base$pct_secundarias <- 100 * base$va_secundarias / base$va_total
  base$pct_terciarias <- 100 * base$va_terciarias / base$va_total
  if (empresas) {
    soc <- spl_datos_supersoc(anio = anio_empresas, depto = cod, solo_pymes = solo_pymes)
    soc <- soc[!is.na(soc$cod_mpio), ]
    base$n_empresas <- as.integer(table(factor(soc$cod_mpio, levels = base$cod_mpio)))
    ing <- tapply(soc$ingresos, factor(soc$cod_mpio, levels = base$cod_mpio), sum, na.rm = TRUE)
    base$ingresos_empresas <- ifelse(is.na(ing), 0, ing) / 1e9
    base$empresas_10mil <- base$n_empresas / base$pob_total * 1e4
    attr(base, "anio_empresas") <- unique(soc$anio)
  }
  if (geometria) {
    g <- spl_geometria("mpio", depto = cod)
    base$area_km2 <- g$area_km2[match(base$cod_mpio, g$cod_mpio)]
    base$densidad <- base$pob_total / base$area_km2
    base <- sf::st_sf(base, geometry = sf::st_geometry(g)[match(base$cod_mpio, g$cod_mpio)])
  }
  base
}

#' Sociedades por municipio y sección económica
#'
#' Cuenta las sociedades de Supersociedades de un departamento por municipio
#' y sección CIIU, completando con ceros las combinaciones sin empresas.
#'
#' @inheritParams spl_municipios
#' @param secciones Opcional. Letras de las secciones CIIU que se quieren
#'   conservar.
#' @return Un `tibble` con `cod_mpio`, `mpio`, `seccion`,
#'   `nombre_seccion`, `n_empresas` e `ingresos` (miles de millones de
#'   pesos).
#' @export
#' @examples
#' \dontrun{
#' spl_empresas_mpio("Santander", secciones = c("C", "G"))
#' }
spl_empresas_mpio <- function(depto, anio_empresas = NULL, solo_pymes = TRUE, secciones = NULL) {
  cod <- spl_codigo_depto(depto)
  soc <- spl_datos_supersoc(anio = anio_empresas, depto = cod, solo_pymes = solo_pymes)
  soc <- soc[!is.na(soc$cod_mpio) & !is.na(soc$seccion), ]
  dv <- splcolombia::divipola
  mp <- dv[dv$cod_depto == cod, ]
  todas <- tidyr::expand_grid(cod_mpio = mp$cod_mpio, seccion = sort(unique(soc$seccion)))
  agr <- soc |>
    dplyr::group_by(.data$cod_mpio, .data$seccion) |>
    dplyr::summarise(n_empresas = dplyr::n(), ingresos = sum(.data$ingresos, na.rm = TRUE) / 1e9,
                     .groups = "drop")
  res <- dplyr::left_join(todas, agr, by = c("cod_mpio", "seccion"))
  res$n_empresas[is.na(res$n_empresas)] <- 0L
  res$ingresos[is.na(res$ingresos)] <- 0
  res$mpio <- mp$mpio[match(res$cod_mpio, mp$cod_mpio)]
  res$nombre_seccion <- unname(.secciones_ciiu[res$seccion])
  if (!is.null(secciones)) res <- res[res$seccion %in% toupper(secciones), ]
  res[, c("cod_mpio", "mpio", "seccion", "nombre_seccion", "n_empresas", "ingresos")]
}
