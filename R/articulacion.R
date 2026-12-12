# Correspondencia (hecha a mano) entre las 68 actividades de la MIP y las
# divisiones CPC de productos de la MUPNI: el producto principal de cada
# actividad. Sirve para actualizar la parte importada de los insumos.
.mip_cpc <- list(
  "A0101" = "01", "003" = "01", "A0102" = "02", "A02" = "03", "A03" = "04",
  "17" = "11", "018" = "12+13", "021-022" = "86", "019" = "14", "020" = c("15", "16"),
  "023-024-025" = "21", "026" = "21", "027" = "22", "028-032-035" = "23", "029" = "23",
  "030-031" = "23", "033" = "23", "034" = c("21", "23"), "036" = c("24", "25"),
  "037" = c("26", "27"), "038" = "28", "039" = "29", "040" = "31", "041-042" = "32",
  "043-044" = "33", "045-046" = "34", "047" = "35", "048" = "36", "049" = "37",
  "050-051" = c("41", "42"), "052" = c("45", "46", "47", "48"), "053-057" = c("43", "44", "87"),
  "054" = "49", "055" = "38", "056" = "38", "058-059-060" = c("17", "69"), "061" = c("17", "69"),
  "062" = c("18", "69"), "063" = "94", "064" = c("39", "94"), "066" = "94", "065" = c("39", "89"),
  "067" = "53", "068" = "53", "069" = "54", "070" = "61+62", "071" = "87",
  "072-074" = "64+65+66", "073" = "64+65+66", "075" = "64+65+66", "076" = "67", "077" = "68",
  "078" = "63", "079-080" = "63", "081-082-084" = c("89", "84"), "083" = "84",
  "085-086" = "71", "087" = "71", "088" = "71", "089" = "72", "090-093" = c("81", "82", "83"),
  "094-097" = c("73", "85"), "098-099" = "91", "100-101" = "92", "102-103" = "93",
  "104-106" = "96", "107-108" = c("95", "97"), "109" = "98"
)

#' Participación importada de los insumos por actividad
#'
#' Actualiza, para cada actividad de la MIP 2021, la parte de su producción
#' usada como insumo que se importa del exterior, con el cambio que muestra
#' la MUPNI entre el año de la MIP y su año más reciente.
#'
#' @param anio_mupni Año de la MUPNI al que se actualiza. Por defecto, el
#'   último publicado.
#' @return Un `tibble` con `cod_mip68`, `actividad`, `cpc` (divisiones de
#'   productos de la MUPNI asociadas), `importado_mip` (participación
#'   importada en el uso intermedio, MIP 2021), `cambio_mupni` (cociente
#'   entre la participación importada de esas divisiones en la MUPNI del año
#'   pedido y en la del año de la MIP) e `importado_actualizado`
#'   (`importado_mip * cambio_mupni`, acotado entre 0 y 0,95).
#' @details Se usa el cambio y no el nivel de la MUPNI para conservar el
#'   detalle de la MIP: varias actividades (por ejemplo, café y otros
#'   cultivos) comparten una misma división de productos en la MUPNI. La
#'   correspondencia entre actividades y divisiones CPC se hizo a mano a
#'   partir del producto principal de cada actividad (ver `.mip_cpc` en el
#'   código fuente).
#' @export
spl_participacion_importada <- function(anio_mupni = NULL) {
  nac <- spl_datos_mip("nacional", "actividad")
  imp <- spl_datos_mip("importada", "actividad")
  cod <- colnames(nac$Z)
  un_mip <- rowSums(nac$Z[cod, ])
  ui_mip <- rowSums(imp$Z[cod, ])
  m_mip <- ifelse(un_mip + ui_mip > 0, ui_mip / (un_mip + ui_mip), 0)
  part <- function(anio) {
    mn <- spl_datos_mupni("nacional", anio = anio)
    mi <- spl_datos_mupni("importado", anio = anio)
    list(un = rowSums(mn$Z), ui = rowSums(mi$Z[rownames(mn$Z), ]), anio = mn$meta$anio)
  }
  fin <- part(anio_mupni)
  ini <- part(nac$meta$anio)
  share <- function(pp, p) {
    if (is.null(p) || !all(p %in% names(pp$un))) return(NA_real_)
    tot <- sum(pp$un[p]) + sum(pp$ui[p])
    if (tot <= 0) NA_real_ else sum(pp$ui[p]) / tot
  }
  cambio <- vapply(cod, function(k) {
    a <- share(ini, .mip_cpc[[k]])
    b <- share(fin, .mip_cpc[[k]])
    if (is.na(a) || is.na(b) || a <= 0) 1 else b / a
  }, numeric(1))
  tibble::tibble(
    cod_mip68 = cod, actividad = nac$columnas$nombre[match(cod, nac$columnas$codigo)],
    cpc = vapply(cod, function(k) paste(.mip_cpc[[k]], collapse = ", "), character(1)),
    importado_mip = unname(m_mip), cambio_mupni = unname(cambio),
    importado_actualizado = pmin(pmax(unname(m_mip * cambio), 0), 0.95),
    anio_mupni = fin$anio
  )
}

# Datos nacionales de la MIP por actividad: coeficientes técnicos de origen
# nacional, producción y valor agregado
mip_base <- function(importaciones = "mip") {
  nac <- spl_datos_mip("nacional", "actividad")
  tot <- spl_datos_mip("total", "actividad")
  ex <- tot$filas_extra
  x <- ex$valor[ex$concepto == "Producci\u00f3n total"]
  names(x) <- ex$columna[ex$concepto == "Producci\u00f3n total"]
  va <- ex$valor[ex$concepto == "Valor Agregado"]
  names(va) <- ex$columna[ex$concepto == "Valor Agregado"]
  cod <- colnames(nac$Z)
  x <- x[cod]
  va <- va[cod]
  A <- sweep(nac$Z[cod, cod], 2, x, "/")
  A[!is.finite(A)] <- 0
  if (importaciones == "mupni") {
    # Estructura t\u00e9cnica total de 2021 con la participaci\u00f3n importada de la MUPNI
    imp <- spl_datos_mip("importada", "actividad")
    At <- sweep(nac$Z[cod, cod] + imp$Z[cod, cod], 2, x, "/")
    At[!is.finite(At)] <- 0
    pm <- spl_participacion_importada()
    m <- pm$importado_actualizado[match(cod, pm$cod_mip68)]
    A <- At * (1 - m)
  }
  nombres <- nac$columnas$nombre[match(cod, nac$columnas$codigo)]
  list(A = A, x = x, va = va, codigos = cod, nombres = nombres, anio = nac$meta$anio,
       importaciones = importaciones)
}

#' Producción regional estimada por actividad de la MIP
#'
#' Reparte el valor agregado y la producción nacional de cada una de las 68
#' actividades de la matriz insumo-producto entre el departamento y el resto
#' del país. El punto de partida es la participación del departamento en el
#' PIB de la agrupación (12 grandes ramas de las cuentas departamentales) a
#' la que pertenece cada actividad; si `peso_empresas > 0`, dentro de cada
#' agrupación ese reparto se ajusta con la participación del departamento en
#' los ingresos de las sociedades de Supersociedades de cada actividad.
#'
#' @param depto Nombre o código del departamento.
#' @param peso_empresas Entre 0 y 1. Peso de la información de empresas al
#'   repartir cada agrupación entre sus actividades (0: todas las
#'   actividades de la agrupación con la misma participación; 1: solo según
#'   los ingresos de las sociedades). Por defecto 0,5.
#' @param anio_empresas Año de los estados financieros (ver
#'   [spl_datos_supersoc()]).
#' @return Un `tibble` con `cod_mip68`, `actividad`, `cod_pib12`,
#'   `va_nacional`, `va_regional`, `produccion_nacional`,
#'   `produccion_regional` (miles de millones de pesos, a precios de la MIP),
#'   `part_depto` (participación de la actividad en el valor agregado del
#'   departamento) y `lq`.
#' @details La matriz es de 2021 y el PIB departamental del último año
#'   publicado; solo se usan participaciones, no niveles, así que la
#'   diferencia de años afecta poco. La relación entre producción y valor
#'   agregado de cada actividad se supone igual a la nacional.
#' @export
#' @examples
#' \dontrun{
#' spl_produccion_regional("Caldas")
#' }
spl_produccion_regional <- function(depto, peso_empresas = 0.5, anio_empresas = NULL) {
  cod <- spl_codigo_depto(depto)
  if (length(cod) != 1) cli::cli_abort("Indique un solo departamento.")
  if (peso_empresas < 0 || peso_empresas > 1) cli::cli_abort("{.arg peso_empresas} debe estar entre 0 y 1.")
  b <- mip_base()
  cm <- unique(splcolombia::ciiu_mip[, c("cod_mip68", "cod_pib12")])
  grupo <- cm$cod_pib12[match(b$codigos, cm$cod_mip68)]
  pib <- spl_datos_pib()
  pib <- pib[!pib$cod_actividad %in% c("VA", "IMP", "PIB"), ]
  grupo_pib <- grupo_a_pib(grupo, unique(pib$cod_actividad))
  tot_g <- tapply(pib$valor, pib$cod_actividad, sum)
  dep_g <- tapply(pib$valor[pib$cod_depto == cod], pib$cod_actividad[pib$cod_depto == cod], sum)
  share_g <- as.numeric((dep_g / tot_g)[grupo_pib])
  share_g[is.na(share_g)] <- 0
  s <- share_g
  if (peso_empresas > 0) {
    soc <- spl_datos_supersoc(anio = anio_empresas, solo_pymes = FALSE)
    soc <- soc[!is.na(soc$cod_mip68) & !is.na(soc$ingresos) & soc$ingresos > 0, ]
    ing_n <- as.numeric(tapply(soc$ingresos, soc$cod_mip68, sum)[b$codigos])
    ing_r <- as.numeric(tapply(soc$ingresos[soc$cod_depto %in% cod], soc$cod_mip68[soc$cod_depto %in% cod], sum)[b$codigos])
    ing_r[is.na(ing_r)] <- 0
    s_emp <- ifelse(is.na(ing_n) | ing_n == 0, share_g, ing_r / ing_n)
    mezcla <- (1 - peso_empresas) * share_g + peso_empresas * s_emp
    # Reescalar para que cada agrupación sume lo mismo que en el PIB
    for (g in unique(grupo_pib)) {
      i <- which(grupo_pib == g)
      objetivo <- sum(b$va[i] * share_g[i])
      actual <- sum(b$va[i] * mezcla[i])
      if (actual > 0) mezcla[i] <- mezcla[i] * objetivo / actual
    }
    s <- pmin(mezcla, 1)
  }
  va_r <- b$va * s
  tibble::tibble(
    cod_mip68 = b$codigos, actividad = b$nombres, cod_pib12 = grupo_pib,
    va_nacional = unname(b$va), va_regional = unname(va_r),
    produccion_nacional = unname(b$x), produccion_regional = unname(b$x * s),
    part_depto = unname(va_r / sum(va_r)),
    lq = unname((va_r / sum(va_r)) / (b$va / sum(b$va)))
  )
}

#' Matriz insumo-producto regional (FLQ)
#'
#' Regionaliza los coeficientes técnicos de origen nacional de la MIP del
#' DANE para un departamento con cocientes de localización, y calcula la
#' inversa de Leontief, los multiplicadores y los encadenamientos.
#'
#' @param depto Nombre o código del departamento.
#' @param metodo `"flq"` (Flegg, por defecto), `"lq_simple"` (cociente de
#'   localización simple) o `"cilq"` (entre industrias). Se llama
#'   `lq_simple` para no confundirlo con el SLQ estandarizado de
#'   [spl_slq()].
#' @param delta Parámetro \eqn{\delta} del FLQ (entre 0 y 1). Por defecto
#'   0,3, el valor más usado en la literatura empírica.
#' @param importaciones Cómo separar los insumos importados del exterior:
#'   `"mupni"` (por defecto) toma la estructura técnica total de la MIP 2021 y
#'   le quita la participación importada de cada actividad actualizada con
#'   el cambio que muestra la MUPNI (ver [spl_participacion_importada()]);
#'   `"mip"` usa la parte nacional de la MIP 2021 tal cual.
#' @param produccion Opcional. Salida de [spl_produccion_regional()]; si no
#'   se da, se calcula con sus valores por defecto.
#' @param ... Otros argumentos para [spl_produccion_regional()].
#' @return Un objeto de clase `spl_mip_regional`: una lista con `A`
#'   (coeficientes regionales), `L` (inversa de Leontief), `produccion`,
#'   `encadenamientos` (ver [spl_encadenamientos()]), `lambda`, `metodo` y
#'   `delta`.
#' @details Con \eqn{LQ_i} el cociente de localización simple de la
#'   actividad \eqn{i} (valor agregado regional frente al nacional):
#'   \itemize{
#'     \item \eqn{CILQ_{ij} = LQ_i / LQ_j} y \eqn{CILQ_{ii} = LQ_i}.
#'     \item \eqn{FLQ_{ij} = \lambda \cdot CILQ_{ij}}, con
#'       \eqn{\lambda = [\log_2(1 + VA_r / VA_n)]^\delta} (Flegg y Webber,
#'       1997, 2000).
#'     \item \eqn{r_{ij} = a_{ij} \cdot \min(Q_{ij}, 1)}, donde \eqn{Q} es
#'       el cociente elegido.
#'   }
#'   Los coeficientes \eqn{a_{ij}} son los de origen nacional (sin
#'   insumos importados del exterior). Lo que el FLQ quita a cada
#'   coeficiente se interpreta como compras a otros departamentos.
#' @references Flegg, A. T. y Webber, C. D. (1997). On the appropriate use
#'   of location quotients in generating regional input-output tables:
#'   Reply. *Regional Studies*, 31(8), 795-805.
#' @export
#' @examples
#' \dontrun{
#' r <- spl_mip_regional("Caldas")
#' r
#' spl_encadenamientos(r)
#' }
spl_mip_regional <- function(depto, metodo = c("flq", "lq_simple", "cilq"), delta = 0.3,
                             importaciones = c("mupni", "mip"), produccion = NULL, ...) {
  metodo <- match.arg(metodo)
  importaciones <- match.arg(importaciones)
  if (delta < 0 || delta >= 1) cli::cli_abort("{.arg delta} debe estar en [0, 1).")
  cod <- spl_codigo_depto(depto)
  if (is.null(produccion)) produccion <- spl_produccion_regional(cod, ...)
  b <- mip_base(importaciones)
  produccion <- produccion[match(b$codigos, produccion$cod_mip68), ]
  reg <- regionalizar(b$A, produccion$lq, sum(produccion$va_regional) / sum(produccion$va_nacional),
                      metodo, delta)
  A <- reg$A
  lambda <- reg$lambda
  L <- leontief(A)
  res <- list(
    depto = splcolombia::divipola$depto[match(cod, splcolombia::divipola$cod_depto)],
    cod_depto = cod, A = A, L = L, produccion = produccion,
    nombres = b$nombres, lambda = if (metodo == "flq") lambda else NA_real_,
    metodo = metodo, delta = delta, anio_mip = b$anio, importaciones = importaciones
  )
  res$encadenamientos <- encadenamientos_interno(L, b$codigos, b$nombres, produccion$va_regional,
                                                 L_nac = leontief(b$A))
  class(res) <- "spl_mip_regional"
  res
}

# Coeficientes regionales a partir de los nacionales y los LQ de cada actividad
regionalizar <- function(A, lq, tamano, metodo = "flq", delta = 0.3) {
  lq[!is.finite(lq)] <- 0
  n <- length(lq)
  cilq <- outer(lq, lq, "/")
  cilq[!is.finite(cilq)] <- 0
  diag(cilq) <- lq
  lambda <- log2(1 + tamano)^delta
  q <- switch(metodo,
              flq = lambda * cilq,
              lq_simple = matrix(lq, n, n),
              cilq = cilq)
  Ar <- A * pmin(q, 1)
  dimnames(Ar) <- dimnames(A)
  list(A = Ar, lambda = lambda)
}

leontief <- function(A) {
  L <- solve(diag(nrow(A)) - A)
  dimnames(L) <- dimnames(A)
  L
}

encadenamientos_interno <- function(L, cod, nombres, va = NULL, L_nac = NULL) {
  n <- nrow(L)
  media <- sum(L) / n^2
  atras <- colSums(L) / n / media
  adelante <- rowSums(L) / n / media
  tipo <- ifelse(atras > 1 & adelante > 1, "Clave",
          ifelse(atras > 1, "Impulsor",
          ifelse(adelante > 1, "Base", "Independiente")))
  out <- tibble::tibble(cod_mip68 = cod, actividad = nombres,
                        multiplicador = unname(colSums(L)),
                        encadenamiento_atras = unname(atras),
                        encadenamiento_adelante = unname(adelante),
                        tipo = tipo)
  if (!is.null(L_nac)) {
    out$multiplicador_nacional <- unname(colSums(L_nac))
    out$retencion <- (out$multiplicador - 1) / (out$multiplicador_nacional - 1)
  }
  if (!is.null(va)) out$va_regional <- va
  out
}

#' Multiplicadores y encadenamientos
#'
#' Multiplicadores de producción y encadenamientos hacia atrás y hacia
#' adelante de Rasmussen-Hirschman, con la clasificación de las actividades
#' en clave, impulsoras, base e independientes.
#'
#' @param x Salida de [spl_mip_regional()] o de [spl_datos_mip()] (en este
#'   caso se usan los coeficientes nacionales de la matriz dada).
#' @return Un `tibble` con `cod_mip68`, `actividad`, `multiplicador`,
#'   `encadenamiento_atras`, `encadenamiento_adelante`, `tipo` y, para la
#'   matriz regional, `multiplicador_nacional`, `retencion` (parte del
#'   efecto multiplicador nacional que queda en el departamento) y
#'   `va_regional`.
#' @details Encadenamiento hacia atrás de \eqn{j}: promedio de la columna
#'   \eqn{j} de la inversa de Leontief dividido por el promedio de toda la
#'   matriz; hacia adelante, lo mismo con la fila. *Clave*: ambos mayores
#'   que 1; *Impulsor*: solo hacia atrás (compra mucho a otras
#'   actividades); *Base*: solo hacia adelante (le venden a muchas); *Independiente*:
#'   ninguno.
#' @export
spl_encadenamientos <- function(x) {
  if (inherits(x, "spl_mip_regional")) return(x$encadenamientos)
  if (inherits(x, "spl_mip")) {
    if (!identical(x$meta$enfoque, "actividad")) {
      cli::cli_abort("Use la matriz con {.code enfoque = \"actividad\"}.")
    }
    b <- mip_base()
    A <- sweep(x$Z[b$codigos, b$codigos], 2, b$x, "/")
    A[!is.finite(A)] <- 0
    return(encadenamientos_interno(leontief(A), b$codigos, b$nombres))
  }
  cli::cli_abort("{.arg x} debe venir de {.fn spl_mip_regional} o {.fn spl_datos_mip}.")
}

#' @export
print.spl_mip_regional <- function(x, ...) {
  cli::cli_h1("MIP regional de {x$depto} ({toupper(x$metodo)}{if (x$metodo == 'flq') paste0(', \u03b4 = ', x$delta) else ''})")
  p <- x$produccion
  cli::cli_text("Valor agregado estimado: {fmt_num(sum(p$va_regional))} miles de millones ({fmt_num(100 * sum(p$va_regional) / sum(p$va_nacional), 1)}% del pa\u00eds, MIP {x$anio_mip}).")
  if (!is.na(x$lambda)) cli::cli_text("\u03bb = {fmt_num(x$lambda, 3)}")
  e <- x$encadenamientos
  e <- e[order(-e$va_regional), ]
  for (t in c("Clave", "Impulsor")) {
    s <- utils::head(e[e$tipo == t, ], 6)
    if (!nrow(s)) next
    cli::cli_h2(if (t == "Clave") "Actividades clave (mayor valor agregado)" else "Actividades impulsoras (mayor valor agregado)")
    for (i in seq_len(nrow(s))) {
      cli::cli_li("{abreviar(s$actividad[i], 60)}: multiplicador {fmt_num(s$multiplicador[i], 2)}, retenci\u00f3n {fmt_num(100 * s$retencion[i])}%")
    }
  }
  invisible(x)
}

# Asigna a cada actividad la agrupación del PIB departamental. La
# correspondencia ya trae grupos como "D+E"; si trae una letra suelta se busca
# el grupo del PIB que la contiene.
grupo_a_pib <- function(grupo, codigos) {
  partes <- strsplit(codigos, "+", fixed = TRUE)
  vapply(grupo, function(g) {
    if (is.na(g)) return(NA_character_)
    if (g %in% codigos) return(g)
    k <- which(vapply(partes, function(p) g %in% p, logical(1)))
    if (length(k)) codigos[k[1]] else NA_character_
  }, character(1), USE.NAMES = FALSE)
}
