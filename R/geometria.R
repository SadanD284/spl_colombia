#' Polígonos de departamentos o municipios (Marco Geoestadístico Nacional)
#'
#' Descarga del servicio geográfico del DANE (MGN 2025) los límites de los
#' municipios o departamentos, simplificados para mapas a escala
#' departamental, y los guarda en caché. Requiere el paquete `sf`.
#'
#' @param nivel `"mpio"` o `"depto"`.
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param tolerancia Tolerancia de simplificación en grados (por defecto
#'   0.002, unos 200 m). Valores menores dan más detalle y archivos más
#'   grandes.
#' @param actualizar Si es `TRUE` vuelve a descargar aunque exista la caché.
#' @return Un objeto `sf` (CRS 4326) con `cod_depto`, `depto`, el código y
#'   nombre del municipio (si `nivel = "mpio"`) y `area_km2` (área oficial
#'   del MGN).
#' @export
#' @examples
#' \dontrun{
#' atl <- spl_geometria("mpio", depto = "Atlántico")
#' plot(atl["area_km2"])
#' }
spl_geometria <- function(nivel = c("mpio", "depto"), depto = NULL,
                          tolerancia = 0.002, actualizar = FALSE) {
  nivel <- match.arg(nivel)
  rlang::check_installed("sf", reason = "para trabajar con geometr\u00edas.")
  capa <- if (nivel == "mpio") 317 else 319
  nombre <- sprintf("mgn2025_%s_%s.geojson", nivel, format(tolerancia, scientific = FALSE))
  ruta <- file.path(spl_cache_dir(), nombre)
  if (!file.exists(ruta) || actualizar) {
    campos <- if (nivel == "mpio") "DPTO_CCDGO,MPIO_CDPMP,MPIO_CNMBRE,MPIO_NAREA" else
      "DPTO_CCDGO,DPTO_CNMBRE,DPTO_NAREA"
    url <- paste0(url_fuente("mgn"), "/", capa, "/query")
    cli::cli_inform("Descargando geometr\u00edas ({nivel}) del Marco Geoestad\u00edstico Nacional del DANE.")
    req <- httr2::request(url) |>
      httr2::req_url_query(
        where = "DPTO_CCDGO >= '00'", outFields = campos, returnGeometry = "true",
        maxAllowableOffset = tolerancia, geometryPrecision = 5, outSR = 4326,
        f = "geojson"
      ) |>
      httr2::req_timeout(900) |>
      httr2::req_retry(max_tries = 3)
    resp <- httr2::req_perform(req)
    txt <- httr2::resp_body_string(resp)
    if (!startsWith(trimws(txt), "{")) {
      cli::cli_abort("El servicio del DANE no devolvi\u00f3 un GeoJSON v\u00e1lido.", call = NULL)
    }
    writeLines(txt, ruta, useBytes = TRUE)
  }
  g <- sf::st_read(ruta, quiet = TRUE)
  g <- sf::st_make_valid(g)
  dv <- splcolombia::divipola
  if (nivel == "mpio") {
    g <- data.frame(
      cod_depto = g$DPTO_CCDGO, cod_mpio = g$MPIO_CDPMP,
      area_km2 = as.numeric(g$MPIO_NAREA), geometry = sf::st_geometry(g)
    ) |> sf::st_as_sf()
    g$depto <- dv$depto[match(g$cod_depto, dv$cod_depto)]
    g$mpio <- dv$mpio[match(g$cod_mpio, dv$cod_mpio)]
    g <- g[, c("cod_depto", "depto", "cod_mpio", "mpio", "area_km2")]
    g <- g[order(g$cod_mpio), ]
  } else {
    g <- data.frame(
      cod_depto = g$DPTO_CCDGO, area_km2 = as.numeric(g$DPTO_NAREA),
      geometry = sf::st_geometry(g)
    ) |> sf::st_as_sf()
    g$depto <- dv$depto[match(g$cod_depto, dv$cod_depto)]
    g <- g[, c("cod_depto", "depto", "area_km2")]
    g <- g[order(g$cod_depto), ]
  }
  if (!is.null(depto)) g <- g[g$cod_depto %in% spl_codigo_depto(depto), ]
  rownames(g) <- NULL
  g
}
