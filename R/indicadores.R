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

#' Cociente de localización (LQ)
#'
#' Calcula el cociente de localización de cada sector en cada territorio,
#' \deqn{LQ_{ij} = \frac{e_{ij}/e_{i\cdot}}{e_{\cdot j}/e_{\cdot\cdot}}}{LQ_ij = (e_ij / e_i.) / (e_.j / e..)}
#' donde \eqn{e_{ij}}{e_ij} es la variable (valor agregado, empleo, número de
#' empresas) del sector \eqn{j}{j} en el territorio \eqn{i}{i}. También
#' devuelve el LQ simétrico, \eqn{(LQ - 1)/(LQ + 1)}{(LQ - 1)/(LQ + 1)}, que va
#' de -1 a 1. Para el LQ estandarizado (SLQ) de O'Donoghue y Gleave use
#' [spl_slq()].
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
#'   (peso del sector en la referencia), `lq`, `lq_sim` y, si `ic = TRUE`,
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
      lq_sim = (.data$lq - 1) / (.data$lq + 1)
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

#' Cociente de localización estandarizado (SLQ)
#'
#' SLQ de O'Donoghue y Gleave (2004), tal como lo aplican Lazzeretti, Boix y
#' Capone (2008): para cada sector se calcula el LQ de todos los
#' territorios, se toma su logaritmo para corregir la asimetría y se
#' estandariza entre territorios,
#' \deqn{SLQ_{ij} = \frac{\log LQ_{ij} - \overline{\log LQ_{\cdot j}}}{sd(\log LQ_{\cdot j})}}{SLQ_ij = (log LQ_ij - mean(log LQ_.j)) / sd(log LQ_.j)}
#' El territorio es especializado de forma significativa si el SLQ supera el
#' valor crítico de la normal (1,96 al 5 \%; 1,65 a una cola si queda algo de
#' asimetría) y si el sector alcanza un tamaño mínimo absoluto en el
#' territorio (los autores exigen 250 empleos), para evitar los valores
#' explosivos de los territorios pequeños.
#'
#' @inheritParams spl_lq
#' @param log Si es `TRUE` (por defecto) estandariza \eqn{\log(LQ)}{log(LQ)};
#'   si es `FALSE`, el LQ sin transformar.
#' @param umbral Valor crítico del SLQ (1,96 por defecto; 1,65 a una cola).
#' @param minimo Tamaño mínimo de `valor` en el territorio y sector para
#'   considerar la especialización (por ejemplo 250 empleos). Por defecto 0.
#' @return Un `tibble` con el territorio, el sector, `valor`, `lq`, `slq`,
#'   `especializado` (lógico: `slq > umbral` y `valor >= minimo`) y
#'   `p_normalidad` (valor p de Shapiro-Wilk de la variable estandarizada en
#'   cada sector; si es bajo, la normalidad que supone el método no se
#'   cumple y conviene preferir el LQ con un umbral de tamaño). Los
#'   territorios con LQ = 0 quedan con `slq = NA` (no tienen logaritmo).
#' @references O'Donoghue, D. y Gleave, B. (2004). A note on methods for
#'   measuring industrial agglomeration. *Regional Studies*, 38(4), 419-427.
#'
#'   Lazzeretti, L., Boix, R. y Capone, F. (2008). Do creative industries
#'   cluster? Mapping creative local production systems in Italy and Spain.
#'   *Industry and Innovation*, 15(5), 549-567.
#' @export
#' @examples
#' set.seed(1)
#' d <- expand.grid(depto = sprintf("%02d", 1:30), sector = c("agro", "industria"))
#' d$empleo <- rpois(nrow(d), 500)
#' d$empleo[d$depto == "05" & d$sector == "industria"] <- 1500
#' r <- spl_slq(d, empleo, sector, depto, minimo = 250)
#' r[r$especializado, ]
spl_slq <- function(datos, valor, sector, territorio, log = TRUE, umbral = 1.96,
                    minimo = 0) {
  v <- col_nombre(rlang::enquo(valor))
  s <- col_nombre(rlang::enquo(sector))
  t <- col_nombre(rlang::enquo(territorio))
  r <- lq_interno(datos, v, s, t)
  r$x <- if (log) ifelse(r$lq > 0, base::log(r$lq), NA_real_) else r$lq
  r <- r |>
    dplyr::group_by(.data[[s]]) |>
    dplyr::mutate(
      slq = (.data$x - mean(.data$x, na.rm = TRUE)) / stats::sd(.data$x, na.rm = TRUE),
      p_normalidad = p_shapiro(.data$x)
    ) |>
    dplyr::ungroup()
  r$especializado <- !is.na(r$slq) & r$slq > umbral & r[[v]] >= minimo
  pocos <- unique(r[[s]][stats::ave(!is.na(r$x), r[[s]], FUN = sum) < 8])
  if (length(pocos)) {
    cli::cli_warn("Menos de 8 territorios con LQ > 0 en {length(pocos)} sector{?es}: el SLQ es poco confiable con tan pocos datos.")
  }
  r[, c(t, s, v, "lq", "slq", "especializado", "p_normalidad")]
}

p_shapiro <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 3 || length(x) > 5000 || stats::sd(x) == 0) return(NA_real_)
  stats::shapiro.test(x)$p.value
}

#' Índice de especialización productiva territorial (IEPT)
#'
#' Índice usado para identificar sistemas productivos locales municipales en
#' Andalucía: relaciona el empleo del territorio en una actividad con su
#' población, frente a la misma relación en el conjunto de referencia,
#' \deqn{IEPT_{ij} = \frac{e_{ij} / P_i}{e_{\cdot j} / P}}{IEPT_ij = (e_ij / P_i) / (e_.j / P)}
#' A diferencia del LQ, el denominador es la población y no el empleo total.
#' Un territorio es candidato a SPL en la actividad si el IEPT supera el
#' umbral (1,5 en el estudio andaluz) y cumple los mínimos de población,
#' empleo y establecimientos.
#'
#' @param datos Tabla en formato largo, una fila por territorio y actividad.
#' @param empleo,sector,territorio Columnas con el empleo (u ocupados), la
#'   actividad y el territorio.
#' @param poblacion Columna con la población del territorio (repetida en cada
#'   fila del territorio).
#' @param establecimientos Columna opcional con el número de
#'   establecimientos del territorio en la actividad.
#' @param umbral Umbral del IEPT (1,5 por defecto).
#' @param pob_min Población mínima del territorio (1.000 por defecto).
#' @param empleo_min Empleo mínimo en la actividad (0 por defecto).
#' @param estab_min Establecimientos mínimos en la actividad (0 por defecto).
#' @return Un `tibble` con el territorio, la actividad, el empleo, la
#'   población, `iept` y `candidato` (lógico: cumple todos los criterios).
#' @details El estudio andaluz advierte que la selección es sensible a los
#'   umbrales y que, en ramas agregadas, un IEPT alto puede reflejar varias
#'   industrias distintas o municipios integrados en áreas urbanas; conviene
#'   revisar la lista de candidatos.
#' @references *Sistemas Productivos Locales y desarrollo local de
#'   Andalucía* (ver `referencias/` en el repositorio del paquete).
#' @export
#' @examples
#' d <- data.frame(
#'   mpio = rep(c("m1", "m2", "m3"), each = 2),
#'   actividad = rep(c("calzado", "muebles"), 3),
#'   ocupados = c(400, 20, 30, 300, 50, 60),
#'   pob = rep(c(8000, 12000, 50000), each = 2)
#' )
#' spl_iept(d, ocupados, actividad, mpio, poblacion = pob)
spl_iept <- function(datos, empleo, sector, territorio, poblacion, establecimientos = NULL,
                     umbral = 1.5, pob_min = 1000, empleo_min = 0, estab_min = 0) {
  e <- col_nombre(rlang::enquo(empleo))
  s <- col_nombre(rlang::enquo(sector))
  t <- col_nombre(rlang::enquo(territorio))
  p <- col_nombre(rlang::enquo(poblacion))
  b <- col_nombre(rlang::enquo(establecimientos))
  verificar_columnas(datos, c(e, s, t, p, b))
  pob <- datos |>
    dplyr::group_by(.data[[t]]) |>
    dplyr::summarise(.n_pob = dplyr::n_distinct(.data[[p]]), .pob = dplyr::first(.data[[p]]),
                     .groups = "drop")
  if (any(pob$.n_pob > 1)) {
    cli::cli_abort("La poblaci\u00f3n debe ser la misma en todas las filas de un territorio.", call = NULL)
  }
  d <- datos |>
    dplyr::group_by(.data[[t]], .data[[s]]) |>
    dplyr::summarise(empleo = sum(.data[[e]], na.rm = TRUE),
                     estab = if (is.null(b)) NA_real_ else sum(.data[[b]], na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::left_join(pob[, c(t, ".pob")], by = t) |>
    dplyr::group_by(.data[[s]]) |>
    dplyr::mutate(e_j = sum(.data$empleo)) |>
    dplyr::ungroup()
  P <- sum(pob$.pob, na.rm = TRUE)
  d$iept <- (d$empleo / d$.pob) / (d$e_j / P)
  d$candidato <- !is.na(d$iept) & d$iept > umbral & d$.pob >= pob_min &
    d$empleo >= empleo_min & (is.null(b) | (!is.na(d$estab) & d$estab >= estab_min))
  names(d)[names(d) == "empleo"] <- e
  names(d)[names(d) == ".pob"] <- p
  cols <- c(t, s, e, p, if (!is.null(b)) "estab", "iept", "candidato")
  out <- d[, cols]
  if (!is.null(b)) names(out)[names(out) == "estab"] <- b
  out[order(out[[s]], -out$iept), ]
}

#' Coeficiente de Gini del tamaño de las empresas
#'
#' Calcula el coeficiente de Gini con la fórmula de Brown a partir de la
#' curva de Lorenz,
#' \deqn{G = 1 - \sum_k (X_k - X_{k-1})(Y_k + Y_{k-1})}{G = 1 - sum_k (X_k - X_(k-1)) (Y_k + Y_(k-1))}
#' donde \eqn{X}{X} es la proporción acumulada de empresas y \eqn{Y}{Y} la
#' de empleo (o ingresos). Dentro de un SPL, valores cercanos a 0 indican
#' empresas de tamaño similar (relaciones horizontales, cercanas al distrito
#' marshalliano) y valores lejanos de 0 indican una estructura jerárquica.
#'
#' @param datos Tabla con una fila por empresa, o por tramo de tamaño si se
#'   indica `frecuencia`.
#' @param valor Columna con el tamaño (empleo, ingresos) de la empresa o el
#'   total del tramo.
#' @param por Columna opcional con los grupos (territorios o SPL).
#' @param frecuencia Columna opcional con el número de empresas de cada
#'   tramo (datos agrupados). En ese caso `valor` es el total del tramo.
#' @return Un `tibble` con `n_empresas` y `gini` por grupo.
#' @references Brown, M. (1994). Using Gini-style indices to evaluate the
#'   spatial patterns of health practitioners. *Social Science & Medicine*,
#'   38(9), 1243-1256.
#' @export
#' @examples
#' d <- data.frame(spl = rep(c("A", "B"), each = 4),
#'                 empleo = c(10, 12, 11, 9, 2, 3, 5, 200))
#' spl_gini(d, empleo, por = spl)
spl_gini <- function(datos, valor, por = NULL, frecuencia = NULL) {
  v <- col_nombre(rlang::enquo(valor))
  g <- col_nombre(rlang::enquo(por))
  f <- col_nombre(rlang::enquo(frecuencia))
  verificar_columnas(datos, c(v, g, f))
  d <- datos[!is.na(datos[[v]]) & datos[[v]] >= 0, , drop = FALSE]
  d$.n <- if (is.null(f)) 1 else d[[f]]
  if (!is.null(g)) d <- dplyr::group_by(d, .data[[g]])
  d |>
    dplyr::summarise(
      n_empresas = sum(.data$.n),
      gini = gini_brown(.data[[v]], .data$.n),
      .groups = "drop"
    )
}

gini_brown <- function(total, n) {
  media <- total / n
  o <- order(media)
  X <- c(0, cumsum(n[o]) / sum(n))
  Y <- c(0, cumsum(total[o]) / sum(total))
  if (sum(total) == 0) return(NA_real_)
  1 - sum(diff(X) * (Y[-1] + Y[-length(Y)]))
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
  r <- r[, c(t, k, v, "lq", "lq_sim")]
  names(r)[names(r) == "lq"] <- "vcr"
  names(r)[names(r) == "lq_sim"] <- "vcr_sim"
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

#' Índices de aglomeración de Ellison-Glaeser y Maurel-Sédillot
#'
#' Miden si las empresas de cada sector están más concentradas en el
#' territorio de lo que se esperaría si se ubicaran al azar, descontando la
#' concentración que se debe solo a que el sector tiene pocas empresas
#' grandes (Herfindahl de tamaños).
#'
#' @param datos Tabla con **una fila por empresa o establecimiento**.
#' @param tamano Tamaño de cada empresa: empleo (lo ideal) o, en su
#'   defecto, ingresos o activos.
#' @param sector Columna del sector.
#' @param territorio Columna del territorio (departamento o municipio).
#' @param referencia Opcional. Tabla con el peso de cada territorio en la
#'   actividad total (columnas: el mismo nombre de `territorio` y `peso`,
#'   por ejemplo el empleo total o la población). Si no se da, se usa la
#'   suma de `tamano` de todas las empresas de `datos`.
#' @param minimo Número mínimo de empresas del sector para calcularlo.
#' @return Un `tibble` por sector con `n_empresas`, `G` (concentración
#'   geográfica bruta), `H` (Herfindahl de tamaños), `gamma_eg`, `gamma_ms`
#'   y `aglomeracion` según los umbrales de Ellison y Glaeser (baja si
#'   \eqn{\gamma < 0,02}, moderada entre 0,02 y 0,05, alta si es mayor).
#' @details Con \eqn{s_i} la participación del territorio \eqn{i} en el
#'   tamaño del sector, \eqn{x_i} su participación en la referencia y
#'   \eqn{H = \sum_k z_k^2} (participación de cada empresa en el sector):
#'   \deqn{G = \sum_i (s_i - x_i)^2,\quad \gamma_{EG} = \frac{G - (1 - \sum_i x_i^2) H}{(1 - \sum_i x_i^2)(1 - H)}}
#'   \deqn{\gamma_{MS} = \frac{(\sum_i s_i^2 - \sum_i x_i^2)/(1 - \sum_i x_i^2) - H}{1 - H}}
#'   Valores cercanos a cero indican una ubicación como la del azar;
#'   negativos, dispersión. Con ingresos en lugar de empleo, `H` tiende a
#'   ser mayor y los índices menores.
#' @references Ellison, G. y Glaeser, E. (1997). Geographic concentration in
#'   U.S. manufacturing industries: A dartboard approach. *Journal of
#'   Political Economy*, 105(5), 889-927. Maurel, F. y Sédillot, B. (1999).
#'   A measure of the geographic concentration in French manufacturing
#'   industries. *Regional Science and Urban Economics*, 29(5), 575-604.
#' @export
#' @examples
#' set.seed(1)
#' emp <- data.frame(sector = rep(c("a", "b"), each = 60),
#'                   mpio = c(sample(1:3, 60, TRUE), sample(1:20, 60, TRUE)),
#'                   empleo = rpois(120, 20) + 1)
#' spl_ellison_glaeser(emp, empleo, sector, mpio)
spl_ellison_glaeser <- function(datos, tamano, sector, territorio, referencia = NULL, minimo = 5) {
  v <- col_nombre(rlang::enquo(tamano))
  s <- col_nombre(rlang::enquo(sector))
  t <- col_nombre(rlang::enquo(territorio))
  verificar_columnas(datos, c(v, s, t))
  d <- datos[!is.na(datos[[v]]) & datos[[v]] > 0 & !is.na(datos[[s]]) & !is.na(datos[[t]]), ]
  if (is.null(referencia)) {
    ref <- tapply(d[[v]], d[[t]], sum)
  } else {
    verificar_columnas(referencia, c(t, "peso"))
    ref <- stats::setNames(referencia$peso, referencia[[t]])
    faltan <- setdiff(unique(as.character(d[[t]])), names(ref))
    if (length(faltan)) cli::cli_abort("Faltan en {.arg referencia} {length(faltan)} territorio{?s}.")
  }
  x <- ref / sum(ref)
  sx2 <- sum(x^2)
  res <- lapply(split(d, d[[s]]), function(g) {
    n <- nrow(g)
    if (n < minimo) return(NULL)
    z <- g[[v]] / sum(g[[v]])
    H <- sum(z^2)
    si <- tapply(g[[v]], factor(g[[t]], levels = names(x)), sum)
    si[is.na(si)] <- 0
    si <- si / sum(si)
    G <- sum((si - x)^2)
    tibble::tibble(
      n_empresas = n, G = G, H = H,
      gamma_eg = (G - (1 - sx2) * H) / ((1 - sx2) * (1 - H)),
      gamma_ms = ((sum(si^2) - sx2) / (1 - sx2) - H) / (1 - H)
    )
  })
  out <- dplyr::bind_rows(res, .id = s)
  if (!nrow(out)) return(out)
  out$aglomeracion <- ifelse(out$gamma_eg > 0.05, "alta",
                      ifelse(out$gamma_eg >= 0.02, "moderada", "baja"))
  out[order(-out$gamma_eg), ]
}
