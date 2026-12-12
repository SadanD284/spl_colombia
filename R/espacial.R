#' Matriz de pesos espaciales entre municipios
#'
#' Construye la matriz de vecindad entre los municipios de un objeto `sf`
#' (normalmente la salida de [spl_municipios()]) y la convierte en una lista
#' de pesos de `spdep`.
#'
#' @param x Objeto `sf` con polígonos de municipios.
#' @param tipo Criterio de vecindad: `"reina"` (comparten al menos un punto
#'   del borde), `"torre"` (comparten un tramo de borde), `"knn"` (los `k`
#'   municipios más cercanos) o `"distancia"` (todos los que están a menos
#'   de `distancia` km). Las distancias se miden entre puntos interiores de
#'   cada municipio, en la proyección oficial Origen Nacional (EPSG:9377).
#' @param k Número de vecinos cuando `tipo = "knn"`.
#' @param distancia Distancia máxima en km cuando `tipo = "distancia"`. Si
#'   es `NULL` se usa la menor distancia que deja a todos los municipios con
#'   al menos un vecino.
#' @param estilo Estilo de la matriz de `spdep`: `"W"` (filas que suman 1,
#'   por defecto), `"B"` (binaria) u otro de [spdep::nb2listw()].
#' @return Un objeto `listw` con los atributos `tipo` e `islas` (municipios
#'   que no tenían vecinos y se unieron a su vecino más cercano).
#' @details Con contigüidad, un municipio sin vecinos (una isla, como
#'   Providencia, o un polígono separado por la simplificación) se une al
#'   municipio más cercano y se avisa. Así ningún municipio queda fuera del
#'   cálculo.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Atlántico")
#' w <- spl_pesos(m, "reina")
#' summary(w$neighbours)
#' }
spl_pesos <- function(x, tipo = c("reina", "torre", "knn", "distancia"), k = 4,
                      distancia = NULL, estilo = "W") {
  tipo <- match.arg(tipo)
  rlang::check_installed(c("sf", "spdep"), reason = "para el an\u00e1lisis espacial.")
  if (!inherits(x, "sf")) {
    cli::cli_abort("{.arg x} debe ser un objeto {.cls sf} con los pol\u00edgonos de los municipios.")
  }
  n <- nrow(x)
  if (n < 2) cli::cli_abort("Se necesitan al menos dos municipios para definir vecinos.")
  ids <- if ("cod_mpio" %in% names(x)) x$cod_mpio else as.character(seq_len(n))
  # Origen Nacional CTM12 (EPSG:9377): coordenadas planas en metros; evita
  # los errores de geometr\u00eda esf\u00e9rica de pol\u00edgonos simplificados
  xp <- sf::st_make_valid(sf::st_transform(sf::st_geometry(x), 9377))
  pts <- sf::st_coordinates(suppressWarnings(sf::st_point_on_surface(xp))) / 1000
  islas <- character(0)
  if (tipo %in% c("reina", "torre")) {
    nb <- spdep::poly2nb(xp, queen = tipo == "reina", row.names = ids)
    sin <- which(spdep::card(nb) == 0)
    if (length(sin) > 0) {
      cerca <- spdep::knearneigh(pts, k = 1)$nn[, 1]
      for (i in sin) {
        j <- cerca[i]
        nb[[i]] <- sort(unique(c(nb[[i]][nb[[i]] > 0], j)))
        nb[[j]] <- sort(unique(c(nb[[j]][nb[[j]] > 0], i)))
      }
      islas <- ids[sin]
      nombres <- if ("mpio" %in% names(x)) x$mpio[sin] else islas
      cli::cli_warn(c(
        "{length(sin)} municipio{?s} sin vecinos por contig\u00fcidad: {nombres}.",
        "i" = "{cli::qty(length(sin))}Se {?uni\u00f3/unieron} a su municipio m\u00e1s cercano."
      ))
    }
  } else if (tipo == "knn") {
    if (k >= n) cli::cli_abort("{.arg k} debe ser menor que el n\u00famero de municipios ({n}).")
    nb <- spdep::knn2nb(spdep::knearneigh(pts, k = k), row.names = ids)
  } else {
    if (is.null(distancia)) {
      d1 <- unlist(spdep::nbdists(spdep::knn2nb(spdep::knearneigh(pts, 1)),
                                  pts))
      distancia <- ceiling(max(d1))
      cli::cli_inform("Distancia m\u00e1xima: {distancia} km (todos los municipios tienen al menos un vecino).")
    }
    nb <- spdep::dnearneigh(pts, 0, distancia, row.names = ids)
    if (any(spdep::card(nb) == 0)) {
      cli::cli_abort(c(
        "Con {distancia} km hay municipios sin vecinos.",
        "i" = "Aumente {.arg distancia} o deje {.code distancia = NULL}."
      ))
    }
  }
  w <- spdep::nb2listw(nb, style = estilo)
  attr(w, "tipo") <- tipo
  attr(w, "islas") <- islas
  w
}

# Verifica que el número de municipios permite un análisis espacial
verificar_n_espacial <- function(n, minimo = 8) {
  if (n < minimo) {
    cli::cli_abort(c(
      "Solo hay {n} municipio{?s} con datos: no tiene sentido un an\u00e1lisis de autocorrelaci\u00f3n espacial.",
      "i" = "Se necesitan al menos {minimo}. En departamentos como San Andr\u00e9s use solo los indicadores departamentales."
    ), call = NULL)
  }
  if (n < 30) {
    cli::cli_warn(c(
      "Hay {n} municipios: los resultados de autocorrelaci\u00f3n espacial son poco estables con menos de 30.",
      "i" = "Interprete con cautela y compare distintos tipos de matriz de pesos."
    ), call = NULL)
  }
  invisible(TRUE)
}

# Prepara variable y pesos, quitando filas sin dato
preparar_espacial <- function(x, variables, w, ...) {
  rlang::check_installed(c("sf", "spdep"), reason = "para el an\u00e1lisis espacial.")
  if (!inherits(x, "sf")) {
    cli::cli_abort("{.arg x} debe ser un objeto {.cls sf}, por ejemplo la salida de {.fn spl_municipios}.", call = NULL)
  }
  verificar_columnas(x, variables)
  for (v in variables) {
    if (!is.numeric(x[[v]])) cli::cli_abort("La columna {.field {v}} debe ser num\u00e9rica.", call = NULL)
  }
  completos <- stats::complete.cases(sf::st_drop_geometry(x)[, variables, drop = FALSE])
  if (!all(completos)) {
    cli::cli_inform("Se excluyen {sum(!completos)} municipio{?s} sin dato en {.field {variables}}.")
  }
  xc <- x[completos, ]
  verificar_n_espacial(nrow(xc))
  if (is.null(w)) w <- "reina"
  if (is.character(w)) {
    w <- spl_pesos(xc, tipo = w, ...)
  } else if (!inherits(w, "listw")) {
    cli::cli_abort("{.arg w} debe ser un tipo de vecindad (por ejemplo {.val reina}) o un objeto {.cls listw}.", call = NULL)
  } else if (length(w$neighbours) != nrow(xc)) {
    cli::cli_abort("La matriz {.arg w} tiene {length(w$neighbours)} unidades y hay {nrow(xc)} municipios con datos.", call = NULL)
  }
  for (v in variables) {
    if (stats::var(xc[[v]]) == 0) {
      cli::cli_abort("La columna {.field {v}} no var\u00eda entre municipios.", call = NULL)
    }
  }
  list(x = xc, w = w, completos = completos)
}

#' I de Moran global
#'
#' Prueba si los municipios con valores altos (o bajos) de una variable
#' tienden a estar juntos dentro del departamento.
#'
#' @param x Objeto `sf` de municipios, por ejemplo de [spl_municipios()].
#' @param variable Columna numérica (nombre sin comillas o texto).
#' @param w Matriz de pesos: un objeto `listw` (de [spl_pesos()]) o el tipo
#'   de vecindad (`"reina"`, `"torre"`, `"knn"`, `"distancia"`).
#' @param nsim Número de permutaciones para el valor p.
#' @param ... Otros argumentos para [spl_pesos()] (por ejemplo `k`).
#' @return Un `tibble` de una fila con `variable`, `n`, `pesos`, `moran_i`,
#'   `esperado` (\eqn{-1/(n-1)}), `z` (bajo aleatorización), `p_normal`,
#'   `p_permutacion` y una `lectura` en palabras.
#' @details Los dos valores p son a dos colas. El de permutación no depende
#'   del supuesto de normalidad y es el que se usa para la lectura.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Antioquia")
#' spl_moran(m, va_pc)
#' }
spl_moran <- function(x, variable, w = "reina", nsim = 999, ...) {
  v <- col_nombre(rlang::enquo(variable))
  p <- preparar_espacial(x, v, w, ...)
  y <- p$x[[v]]
  prueba <- spdep::moran.test(y, p$w, randomisation = TRUE, alternative = "two.sided")
  perm <- spdep::moran.mc(y, p$w, nsim = nsim, alternative = "two.sided")
  i <- unname(prueba$estimate[1])
  pp <- perm$p.value
  lectura <- if (pp >= 0.05) {
    "Sin patr\u00f3n espacial significativo"
  } else if (i > 0) {
    "Agrupamiento: valores parecidos tienden a estar juntos"
  } else {
    "Dispersi\u00f3n: valores distintos tienden a estar juntos"
  }
  tibble::tibble(
    variable = v, n = length(y), pesos = attr(p$w, "tipo") %||% "listw",
    moran_i = i, esperado = unname(prueba$estimate[2]),
    z = unname(prueba$statistic), p_normal = prueba$p.value,
    p_permutacion = pp, lectura = lectura
  )
}

#' Indicadores locales de asociación espacial (LISA)
#'
#' Calcula el I de Moran local de cada municipio y lo clasifica en
#' agrupamientos alto-alto, bajo-bajo y valores atípicos alto-bajo y
#' bajo-alto, con valores p por permutación corregidos por pruebas
#' múltiples.
#'
#' @inheritParams spl_moran
#' @param alfa Nivel de significancia.
#' @param ajuste Corrección por pruebas múltiples, pasada a
#'   [stats::p.adjust()]: `"none"` (por defecto, como en GeoDa), `"fdr"`
#'   (Benjamini-Hochberg) o `"bonferroni"`. Con la corrección conviene subir
#'   `nsim` (por ejemplo a 9999), porque con 999 permutaciones el menor valor
#'   p posible es 0,002.
#' @return El mismo `sf` con las columnas `lisa_i`, `lisa_z`, `lisa_p`,
#'   `lisa_p_ajustado`, `lisa_rezago` (promedio de los vecinos) y
#'   `lisa_cluster` (factor con `"Alto-Alto"`, `"Bajo-Bajo"`, `"Alto-Bajo"`,
#'   `"Bajo-Alto"` y `"No significativo"`). Los municipios sin dato quedan
#'   con `NA`.
#' @details Los cuadrantes comparan el valor del municipio y el promedio de
#'   sus vecinos con la media del departamento. Sin corrección, con un 5 %
#'   de significancia cabe esperar que alrededor de 1 de cada 20 municipios
#'   salga significativo por azar; la corrección FDR controla ese problema,
#'   pero con pocos municipios puede dejarlos todos como no significativos:
#'   es una señal de que la evidencia es débil, no un error.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Antioquia")
#' m <- spl_lisa(m, va_pc)
#' spl_mapa_clusters(m)
#' }
spl_lisa <- function(x, variable, w = "reina", nsim = 999, alfa = 0.05,
                     ajuste = "none", ...) {
  v <- col_nombre(rlang::enquo(variable))
  p <- preparar_espacial(x, v, w, ...)
  y <- p$x[[v]]
  lm <- spdep::localmoran_perm(y, p$w, nsim = nsim, alternative = "two.sided")
  pv <- lm[, "Pr(z != E(Ii)) Sim"]
  pa <- stats::p.adjust(pv, method = ajuste)
  rezago <- spdep::lag.listw(p$w, y)
  cuad <- ifelse(y >= mean(y),
                 ifelse(rezago >= mean(y), "Alto-Alto", "Alto-Bajo"),
                 ifelse(rezago >= mean(y), "Bajo-Alto", "Bajo-Bajo"))
  cuad[pa >= alfa] <- "No significativo"
  niveles <- c("Alto-Alto", "Bajo-Bajo", "Alto-Bajo", "Bajo-Alto", "No significativo")
  llenar <- function(val) {
    out <- rep(NA, nrow(x))
    out[p$completos] <- val
    out
  }
  x$lisa_i <- llenar(lm[, "Ii"])
  x$lisa_z <- llenar(lm[, "Z.Ii"])
  x$lisa_p <- llenar(pv)
  x$lisa_p_ajustado <- llenar(pa)
  x$lisa_rezago <- llenar(rezago)
  x$lisa_cluster <- factor(llenar(cuad), levels = niveles)
  attr(x, "lisa") <- list(variable = v, alfa = alfa, ajuste = ajuste,
                          pesos = attr(p$w, "tipo") %||% "listw")
  x
}

#' Puntos calientes y fríos (Gi* de Getis-Ord)
#'
#' Identifica municipios rodeados de valores altos (puntos calientes) o
#' bajos (puntos fríos), incluyendo al propio municipio en su vecindario.
#'
#' @inheritParams spl_lisa
#' @return El mismo `sf` con `gi_z` (estadístico Gi* estandarizado),
#'   `gi_p`, `gi_p_ajustado` y `gi_clase` (factor con `"Punto caliente"`,
#'   `"Punto frío"` y `"No significativo"`).
#' @details A diferencia del LISA, el Gi* no distingue valores atípicos:
#'   solo dice dónde se concentran los valores altos o bajos. Es útil para
#'   delimitar zonas de concentración de empresas de un sector.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Antioquia")
#' m <- spl_gi(m, empresas_10mil)
#' spl_mapa_clusters(m, "gi")
#' }
spl_gi <- function(x, variable, w = "reina", nsim = 999, alfa = 0.05,
                   ajuste = "none", ...) {
  v <- col_nombre(rlang::enquo(variable))
  p <- preparar_espacial(x, v, w, ...)
  y <- p$x[[v]]
  wb <- spdep::nb2listw(spdep::include.self(p$w$neighbours), style = "B")
  g <- spdep::localG_perm(y, wb, nsim = nsim, alternative = "two.sided")
  z <- as.numeric(g)
  pv <- attr(g, "internals")[, "Pr(z != E(Gi)) Sim"]
  pa <- stats::p.adjust(pv, method = ajuste)
  clase <- ifelse(pa < alfa, ifelse(z > 0, "Punto caliente", "Punto fr\u00edo"), "No significativo")
  llenar <- function(val) {
    out <- rep(NA, nrow(x))
    out[p$completos] <- val
    out
  }
  x$gi_z <- llenar(z)
  x$gi_p <- llenar(pv)
  x$gi_p_ajustado <- llenar(pa)
  x$gi_clase <- factor(llenar(clase),
                       levels = c("Punto caliente", "Punto fr\u00edo", "No significativo"))
  attr(x, "gi") <- list(variable = v, alfa = alfa, ajuste = ajuste,
                        pesos = attr(p$w, "tipo") %||% "listw")
  x
}

#' I de Moran bivariado
#'
#' Mide si los valores de una variable en un municipio se asocian con los
#' valores de otra variable en sus vecinos (por ejemplo, empresas de un
#' sector y valor agregado de los municipios vecinos).
#'
#' @inheritParams spl_moran
#' @param variable1,variable2 Columnas numéricas: la del municipio y la de
#'   sus vecinos.
#' @return Un `tibble` de una fila con `variable1`, `variable2`, `n`,
#'   `moran_bv`, `p_permutacion` (dos colas) y `lectura`.
#' @details Ambas variables se estandarizan. El valor p se obtiene
#'   permutando la ubicación de los municipios (Anselin, Syabri y Smirnov,
#'   2002).
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Valle del Cauca")
#' spl_moran_bi(m, empresas_10mil, va_pc)
#' }
spl_moran_bi <- function(x, variable1, variable2, w = "reina", nsim = 999, ...) {
  v1 <- col_nombre(rlang::enquo(variable1))
  v2 <- col_nombre(rlang::enquo(variable2))
  p <- preparar_espacial(x, c(v1, v2), w, ...)
  a <- as.numeric(scale(p$x[[v1]]))
  b <- as.numeric(scale(p$x[[v2]]))
  w <- p$w
  i0 <- sum(a * spdep::lag.listw(w, b)) / length(a)
  sims <- vapply(seq_len(nsim), function(s) {
    bp <- b[sample.int(length(b))]
    sum(a * spdep::lag.listw(w, bp)) / length(a)
  }, numeric(1))
  pp <- (sum(abs(sims) >= abs(i0)) + 1) / (nsim + 1)
  lectura <- if (pp >= 0.05) {
    "Sin asociaci\u00f3n espacial significativa"
  } else if (i0 > 0) {
    "Asociaci\u00f3n positiva: valores altos de la primera variable junto a valores altos de la segunda en los vecinos"
  } else {
    "Asociaci\u00f3n negativa: valores altos de la primera variable junto a valores bajos de la segunda en los vecinos"
  }
  tibble::tibble(variable1 = v1, variable2 = v2, n = length(a), moran_bv = i0,
                 p_permutacion = pp, lectura = lectura)
}

#' Tasas suavizadas por Bayes empírico
#'
#' En municipios pequeños una tasa (empresas por cada 10.000 habitantes,
#' por ejemplo) es muy inestable: una sola empresa puede cambiarla mucho.
#' El suavizado bayesiano empírico acerca esas tasas a la media del
#' departamento (global) o de los vecinos (local) en proporción a su
#' inestabilidad.
#'
#' @param x Tabla o `sf` de municipios.
#' @param casos Columna con los casos (por ejemplo, número de empresas).
#' @param poblacion Columna con la población expuesta.
#' @param metodo `"global"` (hacia la media del departamento, Marshall,
#'   1991) o `"local"` (hacia la media de los vecinos; requiere `sf`).
#' @param por Escala de la tasa (por defecto, por cada 10.000 habitantes).
#' @param w Para `metodo = "local"`: matriz de pesos o tipo de vecindad.
#' @param nombre Prefijo de las columnas nuevas.
#' @return El mismo objeto con `<nombre>_cruda` y `<nombre>_suavizada`.
#' @export
#' @examples
#' \dontrun{
#' m <- spl_municipios("Boyacá")
#' m <- spl_tasa_suavizada(m, n_empresas, pob_total)
#' }
spl_tasa_suavizada <- function(x, casos, poblacion, metodo = c("global", "local"),
                               por = 10000, w = "reina", nombre = "tasa") {
  metodo <- match.arg(metodo)
  rlang::check_installed("spdep", reason = "para el suavizado bayesiano.")
  ca <- col_nombre(rlang::enquo(casos))
  po <- col_nombre(rlang::enquo(poblacion))
  verificar_columnas(x, c(ca, po))
  ok <- !is.na(x[[ca]]) & !is.na(x[[po]]) & x[[po]] > 0
  cruda <- suave <- rep(NA_real_, nrow(x))
  cruda[ok] <- x[[ca]][ok] / x[[po]][ok] * por
  if (metodo == "global") {
    eb <- spdep::EBest(x[[ca]][ok], x[[po]][ok])
    suave[ok] <- eb$estmm * por
  } else {
    if (!inherits(x, "sf")) cli::cli_abort("El suavizado local necesita un objeto {.cls sf}.")
    xs <- x[ok, ]
    if (is.character(w)) w <- spl_pesos(xs, tipo = w)
    eb <- spdep::EBlocal(xs[[ca]], xs[[po]], w$neighbours)
    suave[ok] <- eb$est * por
  }
  x[[paste0(nombre, "_cruda")]] <- cruda
  x[[paste0(nombre, "_suavizada")]] <- suave
  x
}
