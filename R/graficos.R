# Colores de la paleta del paquete (paleta validada para daltonismo).
.colores <- list(
  depto = "#257de0", nacional = "#f47230",
  seq_bajo = "#cce3fd", seq_alto = "#0e3d7e",
  div_bajo = "#257de0", div_medio = "#efefef", div_alto = "#ec4647",
  texto = "#191919", texto2 = "#666666", borde = "#ffffff"
)

tema_spl <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = .colores$texto),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = .colores$texto2),
      plot.caption = ggplot2::element_text(colour = .colores$texto2, hjust = 0),
      axis.text = ggplot2::element_text(colour = .colores$texto2),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "#e6e6e6", linewidth = 0.3),
      legend.position = "top", legend.justification = "left"
    )
}

#' Gráfico de la estructura productiva de un departamento
#'
#' Compara la participación de cada agrupación de actividades en el valor
#' agregado del departamento con su participación en el total nacional, y
#' anota el cociente de localización (LQ). Las actividades se ordenan de
#' mayor a menor LQ.
#'
#' @param x Un perfil creado con [spl_perfil()] o el nombre o código de un
#'   departamento.
#' @return Un gráfico `ggplot2`.
#' @export
#' @examples
#' \dontrun{
#' spl_grafico_estructura("Atlántico")
#' }
spl_grafico_estructura <- function(x) {
  if (!inherits(x, "spl_perfil")) x <- spl_perfil(x, empresas = FALSE)
  if (is.null(x$pib)) cli::cli_abort("El perfil no tiene datos de PIB.", call = NULL)
  d <- x$pib
  d$etiqueta <- paste0(d$cod_actividad, "  ", abreviar(d$actividad, 38))
  orden <- d$etiqueta[order(d$lq)]
  largo <- rbind(
    data.frame(etiqueta = d$etiqueta, serie = x$depto, part = 100 * d$part_depto),
    data.frame(etiqueta = d$etiqueta, serie = "Colombia", part = 100 * d$part_nacional)
  )
  largo$etiqueta <- factor(largo$etiqueta, levels = orden)
  largo$serie <- factor(largo$serie, levels = c(x$depto, "Colombia"))
  lq <- data.frame(etiqueta = factor(d$etiqueta, levels = orden), lq = d$lq,
                   x = max(largo$part) * 1.08)
  colores <- stats::setNames(c(.colores$depto, .colores$nacional), c(x$depto, "Colombia"))
  ggplot2::ggplot(largo, ggplot2::aes(x = .data$part, y = .data$etiqueta, fill = .data$serie)) +
    ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.75), width = 0.7,
                      colour = .colores$borde, linewidth = 0.4) +
    ggplot2::geom_text(data = lq, ggplot2::aes(x = .data$x, y = .data$etiqueta,
                                               label = paste0("LQ ", formatC(.data$lq, format = "f", digits = 2, decimal.mark = ","))),
                       inherit.aes = FALSE, hjust = 0, size = 3.2,
                       fontface = ifelse(lq$lq > 1, "bold", "plain"), colour = .colores$texto) +
    ggplot2::scale_fill_manual(values = colores, name = NULL) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.2)),
                                labels = function(v) paste0(v, "%")) +
    ggplot2::labs(
      title = paste("Estructura productiva de", x$depto),
      subtitle = paste0("Participaci\u00f3n en el valor agregado, ", x$pib$anio[1],
                        ".\nOrdenado por cociente de localizaci\u00f3n (LQ)."),
      x = NULL, y = NULL,
      caption = "Fuente: DANE, cuentas departamentales (base 2015). LQ > 1 en negrita."
    ) +
    tema_spl()
}

abreviar <- function(x, n) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)

#' Mapa departamental de un indicador
#'
#' Colorea los departamentos según un indicador. Con `centro` (por ejemplo,
#' 1 para el LQ o 0 para el SLQ) usa una escala divergente: azul por debajo
#' del centro, gris en el centro y rojo por encima.
#'
#' @param datos Tabla con una fila por departamento y la columna `cod_depto`.
#' @param valor Columna con el indicador (sin comillas o como texto).
#' @param centro Opcional. Valor de referencia para una escala divergente.
#' @param destacar Opcional. Departamento a resaltar con borde grueso.
#' @param titulo,leyenda Título del mapa y de la leyenda.
#' @param fuente Texto de la fuente.
#' @return Un gráfico `ggplot2`. Requiere el paquete `sf`.
#' @export
#' @examples
#' \dontrun{
#' pib <- spl_datos_pib()
#' sect <- pib[!pib$cod_actividad %in% c("VA", "IMP", "PIB"), ]
#' lq <- spl_lq(sect, valor, cod_actividad, cod_depto)
#' spl_mapa_depto(lq[lq$cod_actividad == "C", ], lq, centro = 1,
#'                titulo = "Especialización en industria manufacturera")
#' }
spl_mapa_depto <- function(datos, valor, centro = NULL, destacar = NULL,
                           titulo = NULL, leyenda = NULL, fuente = "Fuente: DANE.") {
  v <- col_nombre(rlang::enquo(valor))
  verificar_columnas(datos, c("cod_depto", v))
  if (anyDuplicated(datos$cod_depto)) {
    cli::cli_abort("{.arg datos} debe tener una sola fila por departamento.", call = NULL)
  }
  g <- spl_geometria("depto")
  g$valor <- datos[[v]][match(g$cod_depto, datos$cod_depto)]
  p <- ggplot2::ggplot(g) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$valor), colour = .colores$borde, linewidth = 0.25)
  if (!is.null(destacar)) {
    cod <- spl_codigo_depto(destacar)
    p <- p + ggplot2::geom_sf(data = g[g$cod_depto %in% cod, ], fill = NA,
                              colour = .colores$texto, linewidth = 0.9)
  }
  escala <- if (is.null(centro)) {
    ggplot2::scale_fill_gradient(low = .colores$seq_bajo, high = .colores$seq_alto,
                                 na.value = "#d9d9d9", name = leyenda %||% v)
  } else {
    ggplot2::scale_fill_gradient2(low = .colores$div_bajo, mid = .colores$div_medio,
                                  high = .colores$div_alto, midpoint = centro,
                                  na.value = "#d9d9d9", name = leyenda %||% v)
  }
  p + escala +
    ggplot2::labs(title = titulo, caption = fuente) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.caption = ggplot2::element_text(colour = .colores$texto2, hjust = 0),
                   legend.position = "right")
}
