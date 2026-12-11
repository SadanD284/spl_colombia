# Convierte un argumento de columna (nombre sin comillas o texto) a texto.
col_nombre <- function(quo) {
  if (rlang::quo_is_null(quo)) return(NULL)
  expr <- rlang::quo_get_expr(quo)
  if (is.character(expr)) return(expr)
  rlang::as_name(quo)
}

verificar_columnas <- function(datos, cols) {
  falta <- setdiff(cols, names(datos))
  if (length(falta)) cli::cli_abort("No existe{?n} la{?s} columna{?s} {.field {falta}} en {.arg datos}.", call = NULL)
}

#' Cociente de localización (LQ) y LQ simétrico
#'
#' Calcula el cociente de localización de cada sector en cada territorio,
#' \deqn{LQ_{ij} = \frac{e_{ij}/e_{i\cdot}}{e_{\cdot j}/e_{\cdot\cdot}}}{LQ_ij = (e_ij / e_i.) / (e_.j / e..)}
#' donde \eqn{e_{ij}}{e_ij} es la variable (valor agregado, empleo, número de
#' empresas) del sector \eqn{j}{j} en el territorio \eqn{i}{i}, y el LQ
#' simétrico \eqn{SLQ = (LQ - 1)/(LQ + 1)}{SLQ = (LQ - 1)/(LQ + 1)}, que va
#' de -1 a 1 y es positivo cuando hay especialización.
#'
#' La referencia (el denominador) es la suma de todos los territorios que
#' vienen en `datos`; para comparar con el total nacional, pase la tabla de
#' todos los departamentos y filtre después.
#'
#' @param datos Tabla en formato largo, una fila por territorio y sector.
#' @param valor,sector,territorio Columnas (sin comillas o como texto) con el
#'   valor, el sector y el territorio.
#' @param ic Si es `TRUE` añade un intervalo de confianza para el LQ
#'   (Moineddin, Beyene y Boyle, 2003), que supone que `valor` es un conteo
#'   (empresas, ocupados). No tiene sentido para valores monetarios.
#' @param nivel Nivel de confianza del intervalo.
#' @return Un `tibble` con el territorio, el sector, `valor`,
#'   `part_territorio` (peso del sector en el territorio), `part_referencia`
#'   (peso del sector en la referencia), `lq`, `slq` y, si `ic = TRUE`,
#'   `lq_inf`, `lq_sup` y `clasificacion` (`"especializado"`,
#'   `"no especializado"` o `"no significativo"`).
#' @references Moineddin, R., Beyene, J. y Boyle, E. (2003). On the location
#'   quotient confidence interval. *Geographical Analysis*, 35(3), 249-256.
#'
#'   Dalum, B., Laursen, K. y Villumsen, G. (1998). Structural change in OECD
#'   export specialisation patterns. *International Review of Applied
#'   Economics*, 12(3), 423-443.
#' @export
#' @examples
#' d <- data.frame(
#'   depto = rep(c("A", "B", "C"), each = 2),
#'   sector = rep(c("agro", "industria"), 3),
#'   empresas = c(30, 70, 10, 90, 50, 50)
#' )
#' spl_lq(d, empresas, sector, depto, ic = TRUE)
spl_lq <- function(datos, valor, sector, territorio, ic = FALSE, nivel = 0.95) {
  v <- col_nombre(rlang::enquo(valor))
  s <- col_nombre(rlang::enquo(sector))
  t <- col_nombre(rlang::enquo(territorio))
  lq_interno(datos, v, s, t, ic = ic, nivel = nivel)
}

lq_interno <- function(datos, v, s, t, ic = FALSE, nivel = 0.95) {
  verificar_columnas(datos, c(v, s, t))
  d <- datos |>
    dplyr::group_by(.data[[t]], .data[[s]]) |>
    dplyr::summarise(valor = sum(.data[[v]], na.rm = TRUE), .groups = "drop")
  if (any(d$valor < 0)) cli::cli_warn("Hay valores negativos; el LQ puede no ser interpretable.")
  d <- d |>
    dplyr::group_by(.data[[t]]) |>
    dplyr::mutate(e_i = sum(.data$valor)) |>
    dplyr::group_by(.data[[s]]) |>
    dplyr::mutate(e_j = sum(.data$valor)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      e = sum(.data$valor),
      part_territorio = .data$valor / .data$e_i,
      part_referencia = .data$e_j / .data$e,
      lq = .data$part_territorio / .data$part_referencia,
      slq = (.data$lq - 1) / (.data$lq + 1)
    )
  if (ic) {
    if (any(abs(d$valor - round(d$valor)) > 1e-8)) {
      cli::cli_warn("El intervalo de confianza supone conteos (empresas, ocupados); {.arg valor} tiene decimales.")
    }
    z <- stats::qnorm(1 - (1 - nivel) / 2)
    se <- with(d, sqrt(1 / valor - 1 / e_i + 1 / e_j - 1 / e))
    se[d$valor <= 0] <- NA_real_
    d$lq_inf <- d$lq * exp(-z * se)
    d$lq_sup <- d$lq * exp(z * se)
    d$clasificacion <- ifelse(is.na(se), "no significativo",
                              ifelse(d$lq_inf > 1, "especializado",
                                     ifelse(d$lq_sup < 1, "no especializado", "no significativo")))
  }
  names(d)[names(d) == "valor"] <- v
  d |>
    dplyr::select(-"e_i", -"e_j", -"e") |>
    dplyr::arrange(.data[[t]], dplyr::desc(.data$lq))
}

#' LQ simétrico (SLQ)
#'
#' Atajo de [spl_lq()] que devuelve solo el SLQ = (LQ - 1)/(LQ + 1).
#' @inheritParams spl_lq
#' @return Un `tibble` con el territorio, el sector, `lq` y `slq`.
#' @export
#' @examples
#' d <- data.frame(depto = rep(c("A", "B"), each = 2),
#'                 sector = rep(c("agro", "industria"), 2), va = c(3, 7, 1, 9))
#' spl_slq(d, va, sector, depto)
spl_slq <- function(datos, valor, sector, territorio) {
  v <- col_nombre(rlang::enquo(valor))
  s <- col_nombre(rlang::enquo(sector))
  t <- col_nombre(rlang::enquo(territorio))
  lq_interno(datos, v, s, t)[, c(t, s, "lq", "slq")]
}

#' Índice de disimilitud estructural de Krugman
#'
#' Mide qué tan distinta es la estructura productiva de cada territorio de la
#' de referencia: \eqn{K_i = \sum_j |s_{ij} - s_{rj}|}{K_i = sum_j |s_ij - s_rj|},
#' donde \eqn{s}{s} son participaciones sectoriales. Va de 0 (estructura
#' idéntica) a 2 (completamente distinta).
#'
#' @inheritParams spl_lq
#' @param referencia `"resto"` (por defecto) compara cada territorio con la
#'   suma de los demás; `"total"` lo compara con la suma de todos, incluido él
#'   mismo.
#' @return Un `tibble` con el territorio y `krugman`.
#' @references Krugman, P. (1991). *Geography and Trade*. MIT Press.
#' @export
#' @examples
#' d <- data.frame(depto = rep(c("A", "B", "C"), each = 2),
#'                 sector = rep(c("agro", "industria"), 3), va = c(3, 7, 1, 9, 5, 5))
#' spl_krugman(d, va, sector, depto)
spl_krugman <- function(datos, valor, sector, territorio, referencia = c("resto", "total")) {
  referencia <- match.arg(referencia)
  v <- col_nombre(rlang::enquo(valor))
  s <- col_nombre(rlang::enquo(sector))
  t <- col_nombre(rlang::enquo(territorio))
  verificar_columnas(datos, c(v, s, t))
  d <- datos |>
    dplyr::group_by(.data[[t]], .data[[s]]) |>
    dplyr::summarise(x = sum(.data[[v]], na.rm = TRUE), .groups = "drop") |>
    tidyr::complete(!!rlang::sym(t), !!rlang::sym(s), fill = list(x = 0))
  tot_j <- tapply(d$x, d[[s]], sum)
  tot <- sum(d$x)
  d |>
    dplyr::group_by(.data[[t]]) |>
    dplyr::mutate(
      s_i = .data$x / sum(.data$x),
      ref_j = as.numeric(tot_j[as.character(.data[[s]])]) - if (referencia == "resto") .data$x else 0,
      ref = tot - if (referencia == "resto") sum(.data$x) else 0,
      s_r = .data$ref_j / .data$ref
    ) |>
    dplyr::summarise(krugman = sum(abs(.data$s_i - .data$s_r)), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(.data$krugman))
}

#' Índice de concentración de Herfindahl-Hirschman (HHI)
#'
#' Para cada grupo (por ejemplo, un departamento) calcula
#' \eqn{HHI = \sum_k s_k^2}{HHI = sum s_k^2}, donde \eqn{s_k}{s_k} es la
#' participación de cada unidad (sector, municipio, producto, país socio) en
#' el total del grupo.
#'
#' @param datos Tabla en formato largo.
#' @param valor Columna con el valor.
#' @param unidad Columna con las unidades cuya concentración se mide.
#' @param por Columna opcional con los grupos (territorios). Sin ella se
#'   calcula un único índice.
#' @return Un `tibble` con `n` (unidades con valor positivo), `hhi` (0 a 1),
#'   `hhi_norm` (normalizado, 0 a 1, \eqn{(HHI - 1/n)/(1 - 1/n)}{(HHI - 1/n)/(1 - 1/n)}),
#'   `n_equivalente` (\eqn{1/HHI}{1/HHI}) y `part_max` (participación de la
#'   unidad más grande).
#' @export
#' @examples
#' d <- data.frame(depto = rep(c("A", "B"), each = 3),
#'                 mpio = paste0("m", 1:6), va = c(80, 10, 10, 30, 30, 40))
#' spl_hhi(d, va, mpio, por = depto)
spl_hhi <- function(datos, valor, unidad, por = NULL) {
  v <- col_nombre(rlang::enquo(valor))
  u <- col_nombre(rlang::enquo(unidad))
  p <- col_nombre(rlang::enquo(por))
  verificar_columnas(datos, c(v, u, p))
  d <- datos |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(p, u)))) |>
    dplyr::summarise(x = sum(.data[[v]], na.rm = TRUE), .groups = "drop") |>
    dplyr::filter(.data$x > 0)
  if (!is.null(p)) d <- dplyr::group_by(d, .data[[p]])
  d |>
    dplyr::mutate(s = .data$x / sum(.data$x)) |>
    dplyr::summarise(
      n = dplyr::n(),
      hhi = sum(.data$s^2),
      hhi_norm = ifelse(.data$n > 1, (.data$hhi - 1 / .data$n) / (1 - 1 / .data$n), 1),
      n_equivalente = 1 / .data$hhi,
      part_max = max(.data$s),
      .groups = "drop"
    )
}

#' Ventaja comparativa revelada (índice de Balassa)
#'
#' \eqn{VCR_{ik} = (X_{ik}/X_{i\cdot}) / (X_{\cdot k}/X_{\cdot\cdot})}{VCR_ik = (X_ik / X_i.) / (X_.k / X..)},
#' con exportaciones \eqn{X}{X} del territorio \eqn{i}{i} en el producto
#' \eqn{k}{k}. Es el mismo cálculo del LQ aplicado al comercio; se incluye
#' también la versión simétrica.
#'
#' @param datos Tabla en formato largo de exportaciones.
#' @param valor,producto,territorio Columnas con el valor exportado, el
#'   producto y el territorio exportador.
#' @return Un `tibble` con el territorio, el producto, el valor, `vcr`,
#'   `vcr_sim` y `ventaja` (lógico, `vcr > 1`).
#' @references Balassa, B. (1965). Trade liberalisation and revealed
#'   comparative advantage. *The Manchester School*, 33(2), 99-123.
#' @export
#' @examples
#' x <- data.frame(depto = rep(c("A", "B"), each = 2),
#'                 producto = rep(c("cafe", "flores"), 2), fob = c(90, 10, 20, 80))
#' spl_vcr(x, fob, producto, depto)
spl_vcr <- function(datos, valor, producto, territorio) {
  v <- col_nombre(rlang::enquo(valor))
  k <- col_nombre(rlang::enquo(producto))
  t <- col_nombre(rlang::enquo(territorio))
  r <- lq_interno(datos, v, k, t)
  r <- r[, c(t, k, v, "lq", "slq")]
  names(r)[names(r) == "lq"] <- "vcr"
  names(r)[names(r) == "slq"] <- "vcr_sim"
  r$ventaja <- r$vcr > 1
  r
}

#' Posición de cada territorio en un indicador
#'
#' Ordena los territorios según un indicador, por separado para cada sector
#' si se indica.
#'
#' @param datos Tabla con el indicador.
#' @param valor Columna del indicador.
#' @param territorio Columna del territorio.
#' @param sector Columna opcional para calcular la posición dentro de cada
#'   sector.
#' @param descendente Si es `TRUE` (por defecto) la posición 1 es el valor
#'   más alto.
#' @param destacar Opcional. Territorios a devolver (los demás se usan para
#'   calcular la posición pero no se devuelven).
#' @return `datos` con `posicion`, `n` (territorios comparados) y `percentil`.
#' @export
#' @examples
#' d <- data.frame(depto = c("A", "B", "C"), pib_pc = c(30, 50, 10))
#' spl_ranking(d, pib_pc, depto)
spl_ranking <- function(datos, valor, territorio, sector = NULL, descendente = TRUE,
                        destacar = NULL) {
  v <- col_nombre(rlang::enquo(valor))
  t <- col_nombre(rlang::enquo(territorio))
  s <- col_nombre(rlang::enquo(sector))
  verificar_columnas(datos, c(v, t, s))
  d <- if (is.null(s)) dplyr::ungroup(datos) else dplyr::group_by(datos, .data[[s]])
  d <- d |>
    dplyr::mutate(
      posicion = rank(if (descendente) -.data[[v]] else .data[[v]], ties.method = "min",
                      na.last = "keep"),
      n = sum(!is.na(.data[[v]])),
      percentil = 100 * (1 - (.data$posicion - 1) / .data$n)
    ) |>
    dplyr::ungroup()
  if (!is.null(destacar)) d <- d[d[[t]] %in% destacar, ]
  d
}
