#' Valor agregado municipal
#'
#' Valor agregado de cada municipio por grandes actividades económicas
#' (primarias, secundarias y terciarias), en miles de millones de pesos
#' corrientes, según las cuentas departamentales del DANE (base 2015).
#'
#' @param anio Año (de 2011 en adelante). `NULL` devuelve el último publicado.
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param actualizar Si es `TRUE` vuelve a descargar el archivo del DANE.
#' @return Un `tibble` con `cod_depto`, `depto`, `cod_mpio`, `mpio`, `anio`,
#'   `va_primarias`, `va_secundarias`, `va_terciarias`, `va_total` y
#'   `peso_depto` (participación porcentual del municipio en el valor
#'   agregado de su departamento).
#' @details Actividades primarias: agricultura, ganadería, silvicultura,
#'   pesca y minería. Secundarias: industria manufacturera y construcción.
#'   Terciarias: el resto (servicios públicos, comercio, transporte, etc.),
#'   según la clasificación del DANE.
#' @export
#' @examples
#' \dontrun{
#' spl_datos_vam(depto = "Norte de Santander")
#' }
spl_datos_vam <- function(anio = NULL, depto = NULL, actualizar = FALSE) {
  datos <- con_cache("vam", actualizar, function() {
    ruta <- descargar(url_fuente("vam"), actualizar = actualizar)
    leer_vam(ruta)
  })
  datos <- filtrar_anio(datos, anio)
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  datos
}

leer_vam <- function(ruta) {
  # El índice del archivo dice qué año contiene cada cuadro ("Cuadro 15 | Año 2024p")
  ind <- leer_hoja(ruta, 1)
  filas <- which(grepl("^Cuadro [0-9]+$", trimws(ind[[1]])) & grepl("A\u00f1o", ind[[2]]))
  hojas <- trimws(ind[[1]][filas])
  anios <- a_anio(ind[[2]][filas])
  dplyr::bind_rows(lapply(seq_along(hojas), function(k) {
    x <- leer_hoja(ruta, hojas[k])
    enc <- which(grepl("^C\u00f3digo Municipio", x[[1]]))[1]
    if (is.na(enc)) return(NULL)
    cuerpo <- x[(enc + 1):nrow(x), ]
    cuerpo <- cuerpo[grepl("^[0-9]{5}$", cuerpo[[1]]), ]
    tibble::tibble(
      cod_depto = cuerpo[[3]], cod_mpio = cuerpo[[1]], anio = anios[k],
      va_primarias = a_numero(cuerpo[[5]]), va_secundarias = a_numero(cuerpo[[6]]),
      va_terciarias = a_numero(cuerpo[[7]]), va_total = a_numero(cuerpo[[8]]),
      peso_depto = a_numero(cuerpo[[9]])
    )
  })) |>
    agregar_nombres_mpio()
}

agregar_nombres_mpio <- function(df) {
  dv <- splcolombia::divipola
  df$depto <- dv$depto[match(df$cod_depto, dv$cod_depto)]
  df$mpio <- dv$mpio[match(df$cod_mpio, dv$cod_mpio)]
  primero <- c("cod_depto", "depto", "cod_mpio", "mpio")
  df[, c(primero, setdiff(names(df), primero))]
}
