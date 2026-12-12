#' Mapa municipal de una variable
#'
#' Mapa coroplético de los municipios de un departamento.
#'
#' @param x Objeto `sf` de municipios, por ejemplo de [spl_municipios()].
#' @param valor Columna numérica a mapear.
#' @param centro Si se da un valor (por ejemplo, 1 para un cociente), usa
#'   una escala divergente centrada en él; si no, una secuencial.
#' @param titulo,leyenda Textos del título y de la leyenda.
#' @param etiquetas Número de municipios con mayor valor que se rotulan
#'   (0 para ninguno).
#' @param fuente Texto de la fuente.
#' @return Un gráfico `ggplot2`.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Cesar")
#' spl_mapa_mpio(m, va_pc, titulo = "Valor agregado por habitante")
#' }
spl_mapa_mpio <- function(x, valor, centro = NULL, titulo = NULL, leyenda = NULL,
                          etiquetas = 5, fuente = "Fuente: DANE y Supersociedades.") {
  rlang::check_installed("sf", reason = "para hacer mapas.")
  v <- col_nombre(rlang::enquo(valor))
  verificar_columnas(x, v)
  x$valor_mapa <- x[[v]]
  p <- ggplot2::ggplot(x) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$valor_mapa), colour = .colores$borde, linewidth = 0.2)
  escala <- if (is.null(centro)) {
    ggplot2::scale_fill_gradient(low = .colores$seq_bajo, high = .colores$seq_alto,
                                 na.value = "#d9d9d9", name = leyenda %||% v)
  } else {
    ggplot2::scale_fill_gradient2(low = .colores$div_bajo, mid = .colores$div_medio,
                                  high = .colores$div_alto, midpoint = centro,
                                  na.value = "#d9d9d9", name = leyenda %||% v)
  }
  p <- p + escala
  if (etiquetas > 0 && "mpio" %in% names(x)) {
    top <- x[order(-x$valor_mapa), ][seq_len(min(etiquetas, sum(!is.na(x$valor_mapa)))), ]
    p <- p + rotulos_mpio(top)
  }
  p + ggplot2::labs(title = titulo, caption = fuente) + tema_mapa()
}

#' Mapa de agrupamientos LISA o de puntos calientes Gi*
#'
#' Dibuja la clasificación que dejan [spl_lisa()] o [spl_gi()] con los
#' colores convencionales: rojo para alto-alto y puntos calientes, azul
#' para bajo-bajo y puntos fríos, tonos claros para los valores atípicos y
#' gris para los no significativos. Rotula los municipios significativos.
#'
#' @param x Salida de [spl_lisa()] o [spl_gi()].
#' @param tipo `"lisa"` o `"gi"`. Por defecto el que tenga `x`.
#' @param titulo Título. Por defecto indica la variable y el método.
#' @param etiquetas Si es `TRUE` rotula los municipios significativos.
#' @param fuente Texto de la fuente.
#' @return Un gráfico `ggplot2`.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_lisa(spl_municipios("Atlántico"), empresas_10mil)
#' spl_mapa_clusters(m)
#' }
spl_mapa_clusters <- function(x, tipo = NULL, titulo = NULL, etiquetas = TRUE,
                              fuente = "Fuente: DANE y Supersociedades.") {
  rlang::check_installed("sf", reason = "para hacer mapas.")
  if (is.null(tipo)) tipo <- if ("lisa_cluster" %in% names(x)) "lisa" else "gi"
  tipo <- match.arg(tipo, c("lisa", "gi"))
  col <- if (tipo == "lisa") "lisa_cluster" else "gi_clase"
  if (!col %in% names(x)) {
    cli::cli_abort("{.arg x} no tiene la columna {.field {col}}: use antes {.fn {if (tipo == 'lisa') 'spl_lisa' else 'spl_gi'}}.")
  }
  colores <- if (tipo == "lisa") {
    c("Alto-Alto" = "#ec4647", "Bajo-Bajo" = "#257de0", "Alto-Bajo" = "#f6a5a6",
      "Bajo-Alto" = "#9fc8f3", "No significativo" = "#e6e6e6")
  } else {
    c("Punto caliente" = "#ec4647", "Punto fr\u00edo" = "#257de0", "No significativo" = "#e6e6e6")
  }
  info <- attr(x, tipo)
  if (is.null(titulo) && !is.null(info)) {
    metodo <- if (tipo == "lisa") "Agrupamientos LISA" else "Puntos calientes Gi*"
    titulo <- paste0(metodo, ": ", info$variable)
  }
  sub <- if (!is.null(info)) {
    aj <- if (identical(info$ajuste, "none")) "sin ajuste por pruebas m\u00faltiples" else
      paste("ajuste", toupper(info$ajuste))
    sprintf("Significancia %s%% (%s), vecindad %s", format(100 * info$alfa), aj, info$pesos)
  }
  x$clase_mapa <- x[[col]]
  p <- ggplot2::ggplot(x) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$clase_mapa), colour = .colores$borde, linewidth = 0.2) +
    ggplot2::scale_fill_manual(values = colores, drop = FALSE, na.value = "#ffffff",
                               name = NULL, na.translate = FALSE)
  sig <- x[!is.na(x$clase_mapa) & x$clase_mapa != "No significativo", ]
  if (etiquetas && nrow(sig) > 0 && "mpio" %in% names(x)) p <- p + rotulos_mpio(sig)
  p + ggplot2::labs(title = titulo, subtitle = sub, caption = fuente) + tema_mapa()
}

rotulos_mpio <- function(x) {
  pts <- sf::st_transform(suppressWarnings(sf::st_point_on_surface(sf::st_transform(sf::st_geometry(x), 9377))),
                          sf::st_crs(x))
  xy <- sf::st_coordinates(pts)
  df <- data.frame(lon = xy[, 1], lat = xy[, 2], etiqueta = abreviar(x$mpio, 18))
  ggplot2::geom_text(data = df, ggplot2::aes(x = .data$lon, y = .data$lat, label = .data$etiqueta),
                     inherit.aes = FALSE, size = 2.6, colour = .colores$texto, check_overlap = TRUE)
}

tema_mapa <- function() {
  ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.subtitle = ggplot2::element_text(colour = .colores$texto2),
                   plot.caption = ggplot2::element_text(colour = .colores$texto2, hjust = 0),
                   legend.position = "right")
}
