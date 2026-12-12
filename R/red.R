#' Red de articulación potencial entre actividades
#'
#' Convierte la matriz regional en una red: hay un enlace de la actividad
#' proveedora \eqn{i} a la compradora \eqn{j} cuando el coeficiente regional
#' \eqn{r_{ij}} (insumos de \eqn{i} comprados en el departamento por peso
#' producido en \eqn{j}) supera un umbral.
#'
#' @param x Salida de [spl_mip_regional()].
#' @param umbral Coeficiente regional mínimo para que haya enlace (por
#'   defecto 0,01: al menos un centavo de insumos de \eqn{i} por cada peso
#'   producido en \eqn{j}).
#' @param va_min Valor agregado regional mínimo (miles de millones de pesos)
#'   para incluir una actividad en la red. Por defecto, 1.
#' @param diagonal Si es `TRUE` incluye las compras de una actividad a sí
#'   misma.
#' @return Un objeto de clase `spl_red` con `nodos` (actividades, con su
#'   valor agregado, LQ y tipo de encadenamiento) y `enlaces` (`de`, `a`,
#'   `coeficiente` y `flujo`, el valor estimado de las compras en miles de
#'   millones de pesos).
#' @export
#' @examples
#' \dontrun{
#' r <- spl_mip_regional("Caldas")
#' red <- spl_red_actividades(r)
#' spl_grafico_red(red)
#' }
spl_red_actividades <- function(x, umbral = 0.01, va_min = 1, diagonal = FALSE) {
  if (!inherits(x, "spl_mip_regional")) cli::cli_abort("{.arg x} debe venir de {.fn spl_mip_regional}.")
  p <- x$produccion
  e <- x$encadenamientos
  nodos <- tibble::tibble(
    cod_mip68 = p$cod_mip68, actividad = p$actividad, va_regional = p$va_regional,
    lq = p$lq, tipo = e$tipo[match(p$cod_mip68, e$cod_mip68)],
    multiplicador = e$multiplicador[match(p$cod_mip68, e$cod_mip68)]
  )
  nodos <- nodos[nodos$va_regional >= va_min, ]
  A <- x$A[nodos$cod_mip68, nodos$cod_mip68, drop = FALSE]
  idx <- which(A >= umbral, arr.ind = TRUE)
  enlaces <- tibble::tibble(
    de = rownames(A)[idx[, 1]], a = colnames(A)[idx[, 2]], coeficiente = A[idx]
  )
  if (!diagonal) enlaces <- enlaces[enlaces$de != enlaces$a, ]
  xr <- p$produccion_regional[match(enlaces$a, p$cod_mip68)]
  enlaces$flujo <- enlaces$coeficiente * xr
  enlaces$actividad_de <- nodos$actividad[match(enlaces$de, nodos$cod_mip68)]
  enlaces$actividad_a <- nodos$actividad[match(enlaces$a, nodos$cod_mip68)]
  enlaces <- enlaces[order(-enlaces$flujo), ]
  nodos$grado_salida <- as.integer(table(factor(enlaces$de, levels = nodos$cod_mip68)))
  nodos$grado_entrada <- as.integer(table(factor(enlaces$a, levels = nodos$cod_mip68)))
  structure(list(depto = x$depto, nodos = nodos, enlaces = enlaces, umbral = umbral),
            class = "spl_red")
}

#' @export
print.spl_red <- function(x, ...) {
  cli::cli_text("{.strong Red de articulaci\u00f3n potencial: {x$depto}}")
  cli::cli_text("{nrow(x$nodos)} actividades y {nrow(x$enlaces)} enlaces (coeficiente regional \u2265 {x$umbral}).")
  e <- utils::head(x$enlaces, 5)
  for (i in seq_len(nrow(e))) {
    cli::cli_li("{abreviar(e$actividad_de[i], 40)} \u2192 {abreviar(e$actividad_a[i], 40)}: {fmt_num(e$flujo[i], 1)} mil millones")
  }
  invisible(x)
}

#' Gráfico de la red de articulación
#'
#' Dibuja las actividades con más flujo de la red: el tamaño del nodo es el
#' valor agregado regional, el color el tipo de encadenamiento y el grosor
#' de la flecha el flujo estimado de compras.
#'
#' @param red Salida de [spl_red_actividades()].
#' @param n Número máximo de enlaces que se dibujan (los de mayor flujo).
#' @param titulo Título del gráfico.
#' @return Un gráfico `ggplot2`. La disposición usa `igraph` si está
#'   instalado (Fruchterman-Reingold); si no, un círculo.
#' @export
spl_grafico_red <- function(red, n = 40, titulo = NULL) {
  if (!inherits(red, "spl_red")) cli::cli_abort("{.arg red} debe venir de {.fn spl_red_actividades}.")
  e <- utils::head(red$enlaces, n)
  if (!nrow(e)) cli::cli_abort("La red no tiene enlaces; baje el {.arg umbral}.")
  v <- red$nodos[red$nodos$cod_mip68 %in% c(e$de, e$a), ]
  if (requireNamespace("igraph", quietly = TRUE)) {
    g <- igraph::graph_from_data_frame(e[, c("de", "a", "flujo")], vertices = v$cod_mip68)
    set.seed(42)
    pos <- igraph::layout_with_fr(g, weights = log1p(e$flujo))
  } else {
    ang <- seq(0, 2 * pi, length.out = nrow(v) + 1)[-1]
    pos <- cbind(cos(ang), sin(ang))
  }
  v$px <- pos[, 1]
  v$py <- pos[, 2]
  e$x <- v$px[match(e$de, v$cod_mip68)]
  e$y <- v$py[match(e$de, v$cod_mip68)]
  e$xend <- v$px[match(e$a, v$cod_mip68)]
  e$yend <- v$py[match(e$a, v$cod_mip68)]
  colores <- c(Clave = "#ec4647", Impulsor = "#f47230", Base = "#257de0", Independiente = "#9e9e9e")
  v$etiqueta <- abreviar(v$actividad, 28)
  ggplot2::ggplot() +
    ggplot2::geom_curve(data = e, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend,
                                               yend = .data$yend, linewidth = .data$flujo),
                        colour = "#b3b3b3", alpha = 0.7, curvature = 0.15,
                        arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")) +
    ggplot2::geom_point(data = v, ggplot2::aes(x = .data$px, y = .data$py, size = .data$va_regional,
                                               fill = .data$tipo),
                        shape = 21, colour = "#ffffff", stroke = 0.6) +
    ggplot2::geom_text(data = v, ggplot2::aes(x = .data$px, y = .data$py, label = .data$etiqueta),
                       size = 2.4, vjust = -1.3, colour = .colores$texto, check_overlap = TRUE) +
    ggplot2::scale_linewidth(range = c(0.2, 2.2), name = "Flujo (mil millones)") +
    ggplot2::scale_size(range = c(2, 10), name = "Valor agregado") +
    ggplot2::scale_fill_manual(values = colores, name = "Encadenamiento", drop = FALSE) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(size = 4)),
                    size = ggplot2::guide_legend(override.aes = list(fill = "#9e9e9e"))) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.18)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.08)) +
    ggplot2::labs(title = titulo %||% paste("Red de articulaci\u00f3n potencial:", red$depto),
                  subtitle = sprintf("%d enlaces de mayor flujo estimado", nrow(e)),
                  caption = "Fuente: DANE (MIP 2021, PIB departamental) y Supersociedades; regionalizaci\u00f3n FLQ.") +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.subtitle = ggplot2::element_text(colour = .colores$texto2),
                   plot.caption = ggplot2::element_text(colour = .colores$texto2, hjust = 0),
                   legend.position = "right")
}

#' Red potencial de proveedores entre las empresas del departamento
#'
#' Cruza las sociedades de Supersociedades del departamento con la matriz
#' regional: la empresa \eqn{a} es proveedora potencial de la empresa
#' \eqn{b} si el coeficiente regional entre sus actividades MIP supera el
#' umbral. Los vínculos se resumen por pares de municipios para el mapa.
#'
#' @param x Salida de [spl_mip_regional()].
#' @param umbral Coeficiente regional mínimo entre actividades.
#' @param anio_empresas,solo_pymes Ver [spl_datos_supersoc()].
#' @param nivel `"municipio"` (por defecto: vínculos sumados por par de
#'   municipios) o `"empresa"` (un vínculo por par de empresas; puede ser una
#'   tabla muy grande).
#' @return Para `nivel = "municipio"`, un `tibble` con `mpio_de`, `mpio_a`
#'   (códigos y nombres), `vinculos` (pares de empresas) e `intensidad` (suma
#'   de coeficientes). Para `nivel = "empresa"`, una fila por par con NIT,
#'   razón social, actividad y municipio de cada empresa y el coeficiente.
#' @details Es una red **potencial**: dice qué empresas podrían comprarse
#'   entre sí según la estructura técnica de la economía, no qué compras
#'   ocurren. Conviene contrastarla con los flujos de carga del RNDC y con
#'   trabajo de campo.
#' @export
#' @examples
#' \dontrun{
#' r <- spl_mip_regional("Caldas")
#' v <- spl_red_empresas(r)
#' spl_mapa_red(v)
#' }
spl_red_empresas <- function(x, umbral = 0.01, anio_empresas = NULL, solo_pymes = TRUE,
                             nivel = c("municipio", "empresa")) {
  nivel <- match.arg(nivel)
  if (!inherits(x, "spl_mip_regional")) cli::cli_abort("{.arg x} debe venir de {.fn spl_mip_regional}.")
  soc <- spl_datos_supersoc(anio = anio_empresas, depto = x$cod_depto, solo_pymes = solo_pymes)
  soc <- soc[!is.na(soc$cod_mip68) & !is.na(soc$cod_mpio), ]
  idx <- which(x$A >= umbral, arr.ind = TRUE)
  pares <- tibble::tibble(act_de = rownames(x$A)[idx[, 1]], act_a = colnames(x$A)[idx[, 2]],
                          coeficiente = x$A[idx])
  pares <- pares[pares$act_de != pares$act_a, ]
  if (nivel == "municipio") {
    cnt <- dplyr::count(soc, .data$cod_mpio, .data$cod_mip68, name = "n")
    de <- dplyr::inner_join(pares, cnt, by = c("act_de" = "cod_mip68"), relationship = "many-to-many")
    names(de)[names(de) == "cod_mpio"] <- "mpio_de"
    names(de)[names(de) == "n"] <- "n_de"
    ab <- dplyr::inner_join(de, cnt, by = c("act_a" = "cod_mip68"), relationship = "many-to-many")
    names(ab)[names(ab) == "cod_mpio"] <- "mpio_a"
    res <- ab |>
      dplyr::group_by(.data$mpio_de, .data$mpio_a) |>
      dplyr::summarise(vinculos = sum(.data$n_de * .data$n),
                       intensidad = sum(.data$coeficiente * .data$n_de * .data$n),
                       .groups = "drop") |>
      dplyr::arrange(dplyr::desc(.data$vinculos))
    dv <- splcolombia::divipola
    res$nombre_de <- dv$mpio[match(res$mpio_de, dv$cod_mpio)]
    res$nombre_a <- dv$mpio[match(res$mpio_a, dv$cod_mpio)]
    attr(res, "depto") <- x$cod_depto
    return(res)
  }
  e <- soc[, c("nit", "razon_social", "cod_mip68", "cod_mpio", "mpio")]
  n_est <- sum(vapply(seq_len(nrow(pares)), function(k) {
    sum(e$cod_mip68 == pares$act_de[k]) * sum(e$cod_mip68 == pares$act_a[k])
  }, numeric(1)))
  if (n_est > 2e6) {
    cli::cli_abort("Saldr\u00edan {fmt_num(n_est)} pares de empresas. Suba el {.arg umbral} o use {.code nivel = \"municipio\"}.")
  }
  de <- dplyr::inner_join(pares, e, by = c("act_de" = "cod_mip68"), relationship = "many-to-many")
  res <- dplyr::inner_join(de, e, by = c("act_a" = "cod_mip68"), suffix = c("_de", "_a"),
                           relationship = "many-to-many")
  res[res$nit_de != res$nit_a, ]
}

#' Mapa de la red potencial de proveedores entre municipios
#'
#' @param v Salida de [spl_red_empresas()] con `nivel = "municipio"`.
#' @param n Número de pares de municipios (los de más vínculos) que se
#'   dibujan.
#' @param titulo Título del mapa.
#' @return Un gráfico `ggplot2`: arcos entre los puntos interiores de los
#'   municipios (grosor según vínculos) y círculos para los vínculos dentro
#'   de un mismo municipio.
#' @export
spl_mapa_red <- function(v, n = 50, titulo = NULL) {
  rlang::check_installed("sf", reason = "para hacer mapas.")
  cod <- attr(v, "depto")
  if (is.null(cod)) cli::cli_abort("{.arg v} debe venir de {.fn spl_red_empresas} con {.code nivel = \"municipio\"}.")
  g <- spl_geometria("mpio", depto = cod)
  pts <- sf::st_transform(suppressWarnings(sf::st_point_on_surface(sf::st_transform(sf::st_geometry(g), 9377))), 4326)
  xy <- sf::st_coordinates(pts)
  cen <- data.frame(cod_mpio = g$cod_mpio, lon = xy[, 1], lat = xy[, 2], mpio = g$mpio)
  inter <- utils::head(v[v$mpio_de != v$mpio_a, ], n)
  intra <- v[v$mpio_de == v$mpio_a, ]
  inter$x <- cen$lon[match(inter$mpio_de, cen$cod_mpio)]
  inter$y <- cen$lat[match(inter$mpio_de, cen$cod_mpio)]
  inter$xend <- cen$lon[match(inter$mpio_a, cen$cod_mpio)]
  inter$yend <- cen$lat[match(inter$mpio_a, cen$cod_mpio)]
  intra$x <- cen$lon[match(intra$mpio_de, cen$cod_mpio)]
  intra$y <- cen$lat[match(intra$mpio_de, cen$cod_mpio)]
  intra$mpio <- cen$mpio[match(intra$mpio_de, cen$cod_mpio)]
  top <- utils::head(intra[order(-intra$vinculos), ], 8)
  ggplot2::ggplot() +
    ggplot2::geom_sf(data = g, fill = "#f2f2f2", colour = "#ffffff", linewidth = 0.2) +
    ggplot2::geom_curve(data = inter, ggplot2::aes(x = .data$x, y = .data$y, xend = .data$xend,
                                                   yend = .data$yend, linewidth = .data$vinculos),
                        colour = .colores$depto, alpha = 0.55, curvature = 0.2) +
    ggplot2::geom_point(data = intra, ggplot2::aes(x = .data$x, y = .data$y, size = .data$vinculos),
                        colour = .colores$nacional, alpha = 0.8) +
    ggplot2::geom_text(data = top, ggplot2::aes(x = .data$x, y = .data$y, label = .data$mpio),
                       size = 2.6, vjust = -1.2, colour = .colores$texto, check_overlap = TRUE) +
    ggplot2::scale_linewidth(range = c(0.2, 2.5), name = "V\u00ednculos entre municipios") +
    ggplot2::scale_size(range = c(1, 9), name = "V\u00ednculos dentro del municipio") +
    ggplot2::labs(title = titulo %||% "Red potencial de proveedores entre sociedades",
                  subtitle = "Pares de empresas cuyas actividades tienen un coeficiente regional sobre el umbral",
                  caption = "Fuente: Supersociedades y DANE (MIP 2021); domicilio de las sociedades.") +
    tema_mapa()
}
