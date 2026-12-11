#' Exportaciones e importaciones por departamento
#'
#' Valor de las exportaciones según departamento de origen (excluye petróleo
#' y sus derivados) o de las importaciones según departamento de destino,
#' tomado de los anexos estadísticos mensuales del DANE (año corrido del
#' último mes publicado y mismo periodo del año anterior).
#'
#' @param flujo `"x"` (exportaciones, miles de dólares FOB) o `"m"`
#'   (importaciones, miles de dólares CIF).
#' @param por Desagregación. Por ahora solo `"total"` (total por
#'   departamento). La desagregación por producto y por país socio, que
#'   requiere los microdatos de comercio exterior, se añadirá más adelante.
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param actualizar Si es `TRUE` vuelve a descargar el archivo del DANE.
#' @return Un `tibble` con `cod_depto`, `depto`, `flujo`, `periodo` (texto
#'   del periodo acumulado, por ejemplo `"Enero - octubre"`), `anio`,
#'   `valor_miles_usd` y `participacion` (% del total nacional en el año más
#'   reciente).
#' @export
#' @examples
#' \dontrun{
#' spl_datos_comercio("x")
#' spl_datos_comercio("m", depto = c("Atlántico", "Bolívar"))
#' }
spl_datos_comercio <- function(flujo = c("x", "m"), por = "total", depto = NULL,
                               actualizar = FALSE) {
  flujo <- match.arg(flujo)
  por <- match.arg(por, "total")
  clave <- if (flujo == "x") "exportaciones" else "importaciones"
  hoja <- if (flujo == "x") "Cuadro 11" else "Cuadro A11"
  datos <- con_cache(paste0("comercio_", flujo), actualizar, function() {
    ruta <- descargar(url_fuente(clave), actualizar = actualizar)
    leer_comercio_depto(ruta, hoja, flujo)
  })
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  datos
}

leer_comercio_depto <- function(ruta, hoja, flujo) {
  x <- leer_hoja(ruta, hoja)
  # Fila con los años ("2025p", "2026p") y fila con el periodo ("Enero - octubre")
  f_anio <- which(apply(x, 1, function(f) sum(grepl("^(19|20)[0-9]{2}p?$", f)) >= 2))[1]
  c_anio <- which(grepl("^(19|20)[0-9]{2}p?$", unlist(x[f_anio, ])))[1:2]
  periodo <- NA_character_
  for (i in (f_anio - 1):f_anio) {
    v <- unlist(x[i, ])
    p <- v[grepl("^Enero", v)]
    if (length(p)) periodo <- p[1]
  }
  ini <- which(x[[1]] == "Total")[1]
  cuerpo <- x[(ini + 1):nrow(x), ]
  cuerpo <- cuerpo[!is.na(cuerpo[[1]]) & !is.na(a_numero(cuerpo[[c_anio[1]]])), ]
  total <- a_numero(x[[c_anio[2]]][ini])
  res <- dplyr::bind_rows(lapply(c_anio, function(j) {
    tibble::tibble(depto_texto = cuerpo[[1]], flujo = flujo, periodo = periodo,
                   anio = a_anio(x[[j]][f_anio]), valor_miles_usd = a_numero(cuerpo[[j]]))
  }))
  res$valor_miles_usd[res$valor_miles_usd < 1e-6] <- 0
  res <- con_codigo_depto(res)
  ultimo <- max(res$anio)
  res$participacion <- ifelse(res$anio == ultimo, 100 * res$valor_miles_usd / total, NA_real_)
  res[order(res$cod_depto, res$anio),
      c("cod_depto", "depto", "flujo", "periodo", "anio", "valor_miles_usd", "participacion")]
}
