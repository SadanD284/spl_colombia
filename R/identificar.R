#' Identificar zonas candidatas a sistema productivo local
#'
#' Combina la especialización del departamento en cada sección CIIU con la
#' concentración espacial de sus empresas dentro del departamento:
#'
#' 1. **Especialización departamental**: LQ de las sociedades de la sección
#'    en el departamento frente al país, con intervalo de confianza
#'    (Moineddin et al., 2003).
#' 2. **Concentración municipal**: para cada sección, tasa de sociedades por
#'    cada 10.000 habitantes en cada municipio, suavizada por Bayes empírico,
#'    y puntos calientes Gi* entre los municipios del departamento.
#'
#' Una sección es un **SPL potencial** cuando el departamento está
#' especializado y hay al menos un municipio en punto caliente con el número
#' mínimo de empresas. Es una herramienta de exploración para delimitar
#' dónde mirar con trabajo de campo, no una delimitación definitiva.
#'
#' @param depto Nombre o código del departamento.
#' @param municipios Opcional. Salida de [spl_municipios()] para el mismo
#'   departamento (evita volver a armarla).
#' @param anio_empresas,solo_pymes Ver [spl_datos_supersoc()].
#' @param empresas_min Mínimo de sociedades de la sección en un municipio
#'   para contarlo como núcleo del SPL.
#' @param empresas_seccion_min Mínimo de sociedades de la sección en el
#'   departamento para analizarla.
#' @param w Matriz de pesos o tipo de vecindad (ver [spl_pesos()]).
#' @param alfa,ajuste Significancia y corrección por pruebas múltiples del
#'   Gi* (ver [spl_gi()]).
#' @param nsim Permutaciones del Gi*.
#' @return Un objeto de clase `spl_identificacion`, una lista con:
#'   * `resumen`: una fila por sección con `empresas`, `lq`, `lq_inf`,
#'     `lq_sup`, `especializacion` (del departamento), `n_calientes`,
#'     `nucleos` (municipios en punto caliente con al menos `empresas_min`
#'     sociedades), `gamma_eg` y `gamma_ms` (aglomeración de la sección
#'     entre municipios según [spl_ellison_glaeser()], con los ingresos como
#'     tamaño y la población como referencia) y `tipo` (`"SPL potencial"`, `"Aglomeración local"`,
#'     `"Especialización dispersa"` o `"Sin señal"`).
#'   * `detalle`: una fila por municipio y sección con `n_empresas`,
#'     `tasa_cruda`, `tasa_suavizada`, `gi_z`, `gi_p_ajustado` y `gi_clase`.
#'   * `municipios`: la base municipal usada (objeto `sf`).
#' @details Tipos: *Aglomeración local* indica que las empresas de la
#'   sección se concentran en una zona del departamento aunque este no esté
#'   especializado frente al país; *Especialización dispersa*, que el
#'   departamento está especializado pero sus empresas no forman un
#'   agrupamiento espacial. Las secciones con pocas empresas no se analizan.
#' @export
#' @examples
#' \dontrun{
#' id <- spl_identificar("Santander")
#' id
#' spl_mapa_identificacion(id, "C")
#' }
spl_identificar <- function(depto, municipios = NULL, anio_empresas = NULL, solo_pymes = TRUE,
                            empresas_min = 5, empresas_seccion_min = 30, w = "reina",
                            alfa = 0.05, ajuste = "none", nsim = 999) {
  cod <- spl_codigo_depto(depto)
  if (length(cod) != 1) cli::cli_abort("Indique un solo departamento.")
  if (is.null(municipios)) {
    municipios <- spl_municipios(cod, anio_empresas = anio_empresas, solo_pymes = solo_pymes)
  }
  if (!inherits(municipios, "sf")) cli::cli_abort("{.arg municipios} debe ser un objeto {.cls sf}.")
  municipios <- municipios[!is.na(municipios$pob_total), ]
  verificar_n_espacial(nrow(municipios))
  if (is.character(w)) w <- suppressWarnings(spl_pesos(municipios, tipo = w))

  # 1. Especialización del departamento por sección (LQ con IC frente al país)
  soc <- spl_datos_supersoc(anio = anio_empresas, solo_pymes = solo_pymes)
  soc <- soc[!is.na(soc$cod_depto) & !is.na(soc$seccion), ]
  soc$n <- 1
  lq <- lq_interno(soc, "n", "seccion", "cod_depto", ic = TRUE)
  lq <- lq[lq$cod_depto == cod, c("seccion", "n", "lq", "lq_inf", "lq_sup", "clasificacion")]
  names(lq)[names(lq) == "n"] <- "empresas"
  names(lq)[names(lq) == "clasificacion"] <- "especializacion"

  # 2. Puntos calientes por sección
  emp <- spl_empresas_mpio(cod, anio_empresas = anio_empresas, solo_pymes = solo_pymes)
  analizar <- lq$seccion[lq$empresas >= empresas_seccion_min]
  detalle <- lapply(analizar, function(s) {
    e <- emp[emp$seccion == s, ]
    m <- municipios
    m$n_empresas <- e$n_empresas[match(m$cod_mpio, e$cod_mpio)]
    m$n_empresas[is.na(m$n_empresas)] <- 0
    m <- spl_tasa_suavizada(m, "n_empresas", "pob_total")
    # Si el suavizado global lleva todas las tasas a la media (varianza a
    # priori estimada en cero), se usa la tasa cruda
    variable <- if (stats::var(m$tasa_suavizada) > 1e-12) "tasa_suavizada" else "tasa_cruda"
    if (stats::var(m[[variable]]) == 0) return(NULL)
    m <- suppressWarnings(suppressMessages(
      spl_gi(m, !!variable, w = w, nsim = nsim, alfa = alfa, ajuste = ajuste)
    ))
    tibble::tibble(seccion = s, cod_mpio = m$cod_mpio, mpio = m$mpio,
                   n_empresas = m$n_empresas, tasa_cruda = m$tasa_cruda,
                   tasa_suavizada = m$tasa_suavizada,
                   tasa_usada = sub("tasa_", "", variable), gi_z = m$gi_z,
                   gi_p_ajustado = m$gi_p_ajustado, gi_clase = m$gi_clase)
  })
  detalle <- dplyr::bind_rows(detalle)

  # 3. Aglomeraci\u00f3n entre municipios (Ellison-Glaeser con ingresos y poblaci\u00f3n)
  soc_d <- soc[soc$cod_depto == cod & !is.na(soc$cod_mpio), ]
  refp <- data.frame(cod_mpio = municipios$cod_mpio, peso = municipios$pob_total)
  soc_d <- soc_d[soc_d$cod_mpio %in% refp$cod_mpio, ]
  eg <- spl_ellison_glaeser(soc_d, "ingresos", "seccion", "cod_mpio", referencia = refp, minimo = 10)

  resumen <- lq
  if (nrow(eg)) {
    resumen$gamma_eg <- eg$gamma_eg[match(resumen$seccion, eg$seccion)]
    resumen$gamma_ms <- eg$gamma_ms[match(resumen$seccion, eg$seccion)]
  } else {
    resumen$gamma_eg <- resumen$gamma_ms <- NA_real_
  }
  resumen$nombre_seccion <- unname(.secciones_ciiu[resumen$seccion])
  resumen$analizada <- resumen$seccion %in% unique(detalle$seccion)
  cal <- detalle[detalle$gi_clase %in% "Punto caliente", ]
  resumen$n_calientes <- as.integer(table(factor(cal$seccion, levels = resumen$seccion)))
  nuc <- cal[cal$n_empresas >= empresas_min, ]
  nuc <- nuc[order(nuc$seccion, -nuc$n_empresas), ]
  resumen$nucleos <- vapply(resumen$seccion, function(s) {
    paste(nuc$mpio[nuc$seccion == s], collapse = ", ")
  }, character(1))
  esp <- resumen$especializacion == "especializado"
  hay <- nzchar(resumen$nucleos)
  resumen$tipo <- ifelse(!resumen$analizada, "No analizada (pocas empresas)",
                  ifelse(esp & hay, "SPL potencial",
                  ifelse(hay, "Aglomeraci\u00f3n local",
                  ifelse(esp, "Especializaci\u00f3n dispersa", "Sin se\u00f1al"))))
  orden <- c("SPL potencial", "Aglomeraci\u00f3n local", "Especializaci\u00f3n dispersa",
             "Sin se\u00f1al", "No analizada (pocas empresas)")
  resumen <- resumen[order(match(resumen$tipo, orden), -resumen$lq), ]
  resumen <- resumen[, c("seccion", "nombre_seccion", "empresas", "lq", "lq_inf", "lq_sup",
                         "especializacion", "n_calientes", "nucleos", "gamma_eg", "gamma_ms", "tipo")]
  structure(
    list(depto = splcolombia::divipola$depto[match(cod, splcolombia::divipola$cod_depto)],
         cod_depto = cod, resumen = resumen, detalle = detalle, municipios = municipios,
         parametros = list(empresas_min = empresas_min, empresas_seccion_min = empresas_seccion_min,
                           alfa = alfa, ajuste = ajuste, pesos = attr(w, "tipo") %||% "listw")),
    class = "spl_identificacion"
  )
}

#' @export
print.spl_identificacion <- function(x, ...) {
  cli::cli_h1("Identificaci\u00f3n de SPL: {x$depto}")
  r <- x$resumen
  for (t in c("SPL potencial", "Aglomeraci\u00f3n local", "Especializaci\u00f3n dispersa")) {
    s <- r[r$tipo == t, ]
    if (nrow(s) == 0) next
    cli::cli_h2(t)
    for (i in seq_len(nrow(s))) {
      nucleo <- if (nzchar(s$nucleos[i])) paste0(" \u2014 n\u00facleo: ", s$nucleos[i]) else ""
      cli::cli_text("{s$seccion[i]} {s$nombre_seccion[i]}: {s$empresas[i]} sociedades, LQ {format(round(s$lq[i], 2), decimal.mark = ',')}{nucleo}")
    }
  }
  cli::cli_text("")
  cli::cli_alert_info("Herramienta exploratoria: confirme con datos de empleo y trabajo de campo.")
  invisible(x)
}

#' Mapa de una sección en la identificación de SPL
#'
#' @param x Salida de [spl_identificar()].
#' @param seccion Letra de la sección CIIU.
#' @param ... Otros argumentos para [spl_mapa_clusters()].
#' @return Un gráfico `ggplot2` con los puntos calientes y fríos de la
#'   tasa de sociedades de la sección.
#' @export
spl_mapa_identificacion <- function(x, seccion, ...) {
  if (!inherits(x, "spl_identificacion")) cli::cli_abort("{.arg x} debe venir de {.fn spl_identificar}.")
  s <- toupper(seccion)
  d <- x$detalle[x$detalle$seccion == s, ]
  if (nrow(d) == 0) cli::cli_abort("La secci\u00f3n {.val {s}} no se analiz\u00f3 en {x$depto}.")
  m <- x$municipios
  m$gi_clase <- d$gi_clase[match(m$cod_mpio, d$cod_mpio)]
  attr(m, "gi") <- list(variable = "sociedades por 10.000 hab. (suavizada)",
                        alfa = x$parametros$alfa, ajuste = x$parametros$ajuste,
                        pesos = x$parametros$pesos)
  spl_mapa_clusters(m, "gi", titulo = paste0(s, " ", .secciones_ciiu[s], ": puntos calientes"), ...)
}
