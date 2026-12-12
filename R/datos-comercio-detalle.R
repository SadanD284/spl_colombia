#' Comercio exterior por departamento y producto (microdatos DANE)
#'
#' Exportaciones (FOB) e importaciones (CIF) en dólares por departamento y
#' partida del Sistema Armonizado (4 dígitos), a partir de los microdatos
#' anuales del DANE. Se construye con `data-raw/comercio_dane.R`.
#'
#' @format Un `tibble` con `flujo` (`"x"` exportaciones, `"m"`
#'   importaciones), `cod_depto`, `hs4`, `valor_usd`, `kg` y `anio`.
#' @details Exportaciones según el departamento de origen del producto;
#'   importaciones según el departamento de destino. Las exportaciones sin
#'   departamento de origen identificado (sobre todo petróleo y derivados,
#'   alrededor de 10 mil millones de dólares en 2025) no se incluyen.
#' @source DANE, Estadísticas de Exportaciones (EXPO) e Importaciones (IMPO)
#'   2025, microdatos.dane.gov.co.
"comercio_producto"

#' Comercio exterior por departamento y país (microdatos DANE)
#'
#' @format Un `tibble` con `flujo`, `cod_depto`, `pais` (código ISO de tres
#'   letras; país de destino para exportaciones y de origen para
#'   importaciones; `"ZZZ"` sin identificar), `valor_usd` y `anio`.
#' @inherit comercio_producto details source
"comercio_pais"

# Secciones del Sistema Armonizado por capítulo
.secciones_sa <- data.frame(
  desde = c(1, 6, 15, 16, 25, 28, 39, 41, 44, 47, 50, 64, 68, 71, 72, 84, 86, 90, 93, 94, 97),
  hasta = c(5, 14, 15, 24, 27, 38, 40, 43, 46, 49, 63, 67, 70, 71, 83, 85, 89, 92, 93, 96, 99),
  seccion_sa = as.character(as.roman(1:21)),
  nombre_seccion_sa = c(
    "Animales vivos y productos del reino animal", "Productos del reino vegetal",
    "Grasas y aceites", "Alimentos, bebidas y tabaco", "Productos minerales",
    "Productos qu\u00edmicos", "Pl\u00e1stico y caucho", "Pieles y cueros",
    "Madera y corcho", "Pasta de madera y papel", "Textiles y confecciones", "Calzado y sombreros",
    "Manufacturas de piedra, cer\u00e1mica y vidrio", "Piedras y metales preciosos",
    "Metales comunes y sus manufacturas", "M\u00e1quinas y aparatos el\u00e9ctricos",
    "Material de transporte", "Instrumentos de \u00f3ptica, medida y m\u00e9dicos", "Armas",
    "Mercanc\u00edas diversas (muebles, juguetes)", "Objetos de arte"
  ),
  stringsAsFactors = FALSE
)

#' Comercio exterior de un departamento por producto o país
#'
#' @param flujo `"x"` (exportaciones) o `"m"` (importaciones).
#' @param por `"producto"` o `"pais"`.
#' @param depto Opcional. Nombres o códigos de departamento.
#' @param nivel Para productos: `"hs4"` (partida), `"capitulo"` (2 dígitos)
#'   o `"seccion"` (21 secciones del Sistema Armonizado).
#' @return Un `tibble` con el departamento, el producto o país, `valor_usd`
#'   y `part_depto` (participación en el comercio del departamento). Listo
#'   para [spl_vcr()] o [spl_hhi()].
#' @export
#' @examples
#' x <- spl_datos_comercio_detalle("x", "producto", depto = "Caldas", nivel = "seccion")
#' head(x)
#' # Ventaja comparativa revelada por sección del SA
#' todas <- spl_datos_comercio_detalle("x", "producto", nivel = "seccion")
#' head(spl_vcr(todas, valor_usd, seccion_sa, cod_depto))
spl_datos_comercio_detalle <- function(flujo = c("x", "m"), por = c("producto", "pais"), depto = NULL,
                                       nivel = c("hs4", "capitulo", "seccion")) {
  flujo <- match.arg(flujo)
  por <- match.arg(por)
  nivel <- match.arg(nivel)
  if (por == "pais") {
    d <- splcolombia::comercio_pais
    d <- d[d$flujo == flujo, ]
    clave <- "pais"
  } else {
    d <- splcolombia::comercio_producto
    d <- d[d$flujo == flujo, ]
    d$capitulo <- substr(d$hs4, 1, 2)
    cap <- as.integer(d$capitulo)
    k <- findInterval(cap, .secciones_sa$desde)
    k[k == 0] <- NA
    d$seccion_sa <- .secciones_sa$seccion_sa[k]
    d$nombre_seccion_sa <- .secciones_sa$nombre_seccion_sa[k]
    clave <- switch(nivel, hs4 = c("hs4", "capitulo", "seccion_sa"), capitulo = c("capitulo", "seccion_sa"),
                    seccion = c("seccion_sa", "nombre_seccion_sa"))
  }
  d <- d |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c("cod_depto", "anio", clave)))) |>
    dplyr::summarise(valor_usd = sum(.data$valor_usd, na.rm = TRUE), .groups = "drop") |>
    dplyr::group_by(.data$cod_depto) |>
    dplyr::mutate(part_depto = .data$valor_usd / sum(.data$valor_usd)) |>
    dplyr::ungroup()
  if (!is.null(depto)) d <- d[d$cod_depto %in% spl_codigo_depto(depto), ]
  d <- agregar_nombres_depto(d)
  d[order(d$cod_depto, -d$valor_usd), ]
}
