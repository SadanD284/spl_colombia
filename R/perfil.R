#' Perfil económico de un departamento
#'
#' Reúne en un solo objeto la información de la fase 1 y los indicadores de
#' especialización del departamento frente al resto del país: población y
#' ruralidad, estructura del PIB con LQ y SLQ, disimilitud (Krugman) y
#' concentración (HHI) de la estructura productiva, empleo por sección (GEIH)
#' con LQ, SLQ e IEPT, tejido empresarial de
#' Supersociedades y del RUES con LQ e intervalo de confianza, comercio
#' exterior, indicadores sociales, capital humano (Saber 11 y educación
#' superior) y concentración del valor agregado entre municipios.
#'
#' Si una fuente falla (por ejemplo, sin conexión), el bloque queda vacío con
#' el mensaje de error y el resto del perfil se arma igual.
#'
#' @param depto Nombre o código del departamento.
#' @param empresas Si es `TRUE` (por defecto) incluye el bloque de
#'   Supersociedades, cuya primera descarga tarda unos minutos.
#' @param solo_pymes Si es `TRUE` (por defecto) el bloque de empresas usa solo
#'   sociedades NIIF pymes.
#' @param rues Si es `TRUE` (por defecto, igual que `empresas`) incluye el
#'   bloque del RUES: matrículas activas por sección CIIU con LQ e intervalo
#'   de confianza (ver [spl_datos_rues()]).
#' @return Un objeto de clase `spl_perfil` (una lista de `tibble`). `print()`
#'   muestra un resumen.
#' @export
#' @examples
#' \dontrun{
#' p <- spl_perfil("Atlántico")
#' p
#' p$pib
#' }
spl_perfil <- function(depto, empresas = TRUE, solo_pymes = TRUE, rues = empresas) {
  cod <- spl_codigo_depto(depto)
  if (length(cod) != 1) cli::cli_abort("Indique un solo departamento.", call = NULL)
  dv <- spl_divipola("depto")
  nombre <- dv$depto[dv$cod_depto == cod]
  errores <- list()
  bloque <- function(nombre_bloque, expr) {
    tryCatch(expr, error = function(e) {
      errores[[nombre_bloque]] <<- conditionMessage(e)
      NULL
    })
  }

  # Población y territorio (todos los departamentos para comparar)
  pob <- bloque("poblacion", spl_datos_poblacion("depto"))

  # PIB y especialización
  pib_todos <- bloque("pib", spl_datos_pib())
  pib <- NULL
  resumen_pib <- NULL
  estructura <- NULL
  if (!is.null(pib_todos)) {
    sect <- pib_todos[!pib_todos$cod_actividad %in% c("VA", "IMP", "PIB"), ]
    lq <- lq_interno(sect, "valor", "cod_actividad", "cod_depto")
    slq <- suppressWarnings(spl_slq(sect, "valor", "cod_actividad", "cod_depto"))
    pib <- sect[sect$cod_depto == cod, c("anio", "cod_actividad", "actividad", "valor")] |>
      dplyr::left_join(lq[lq$cod_depto == cod, c("cod_actividad", "part_territorio", "part_referencia", "lq")],
                       by = "cod_actividad") |>
      dplyr::left_join(slq[slq$cod_depto == cod, c("cod_actividad", "slq", "especializado")],
                       by = "cod_actividad") |>
      dplyr::rename(part_depto = "part_territorio", part_nacional = "part_referencia") |>
      dplyr::arrange(dplyr::desc(.data$lq))
    tot <- pib_todos[pib_todos$cod_actividad == "PIB", c("cod_depto", "anio", "valor")]
    tot$part_nacional <- 100 * tot$valor / sum(tot$valor)
    if (!is.null(pob)) {
      pob_pib <- tryCatch(spl_datos_poblacion("depto", anio = tot$anio[1], con_area = FALSE),
                          error = function(e) NULL)
      if (!is.null(pob_pib)) {
        tot$pib_pc_millones <- 1000 * tot$valor / pob_pib$pob_total[match(tot$cod_depto, pob_pib$cod_depto)]
      }
    }
    resumen_pib <- tot
    estructura <- dplyr::full_join(
      spl_krugman(sect, "valor", "cod_actividad", "cod_depto"),
      spl_hhi(sect, "valor", "cod_actividad", por = "cod_depto"),
      by = "cod_depto"
    )
  }

  # Empresas (conteos: LQ con intervalo de confianza)
  emp <- NULL
  if (empresas) {
    soc <- bloque("empresas", spl_datos_supersoc(solo_pymes = solo_pymes))
    if (!is.null(soc)) {
      soc <- soc[!is.na(soc$cod_depto) & !is.na(soc$seccion), ]
      soc$n <- 1
      lq_emp <- lq_interno(soc, "n", "seccion", "cod_depto", ic = TRUE)
      emp <- lq_emp[lq_emp$cod_depto == cod, ] |>
        dplyr::rename(empresas = "n", part_depto = "part_territorio", part_nacional = "part_referencia") |>
        dplyr::select(-"cod_depto")
      emp$ingresos <- as.numeric(tapply(soc$ingresos[soc$cod_depto == cod],
                                        soc$seccion[soc$cod_depto == cod], sum, na.rm = TRUE)[emp$seccion])
    }
  }

  # Empleo (GEIH): LQ, SLQ e IEPT por secci\u00f3n frente a los dem\u00e1s departamentos
  empleo <- bloque("empleo", {
    em <- spl_datos_empleo()
    em <- em[!is.na(em$seccion), ]
    if (!cod %in% em$cod_depto) NULL else {
      lq_e <- lq_interno(em, "ocupados", "seccion", "cod_depto")
      slq_e <- suppressWarnings(spl_slq(em, "ocupados", "seccion", "cod_depto", minimo = 250))
      pob_e <- spl_datos_poblacion("depto", anio = em$anio[1], con_area = FALSE)
      em$pob <- pob_e$pob_total[match(em$cod_depto, pob_e$cod_depto)]
      ie <- spl_iept(em, "ocupados", "seccion", "cod_depto", "pob")
      out <- lq_e[lq_e$cod_depto == cod, c("seccion", "ocupados", "part_territorio", "part_referencia", "lq")] |>
        dplyr::rename(part_depto = "part_territorio", part_nacional = "part_referencia") |>
        dplyr::left_join(slq_e[slq_e$cod_depto == cod, c("seccion", "slq", "especializado")], by = "seccion") |>
        dplyr::left_join(ie[ie$cod_depto == cod, c("seccion", "iept", "candidato")], by = "seccion")
      dd <- em[em$cod_depto == cod, ]
      out$pct_cuenta_propia <- 100 * dd$cuenta_propia[match(out$seccion, dd$seccion)] / out$ocupados
      out$pct_cotiza <- 100 * dd$cotizan_pension[match(out$seccion, dd$seccion)] / out$ocupados
      out$precision_baja <- dd$precision_baja[match(out$seccion, dd$seccion)]
      out$nombre_seccion <- unname(.secciones_ciiu[out$seccion])
      out[order(-out$lq), ]
    }
  })

  # RUES (matr\u00edculas activas y renovadas, todas las formas jur\u00eddicas)
  reg <- NULL
  if (rues) {
    r <- bloque("rues", spl_datos_rues())
    if (!is.null(r)) {
      r <- r[!is.na(r$seccion), ]
      lq_r <- lq_interno(r, "matriculas", "seccion", "cod_depto", ic = TRUE)
      reg <- lq_r[lq_r$cod_depto == cod, ] |>
        dplyr::rename(part_depto = "part_territorio", part_nacional = "part_referencia") |>
        dplyr::select(-"cod_depto")
      tipos <- r[r$cod_depto == cod, ] |>
        dplyr::count(.data$tipo, wt = .data$matriculas, name = "matriculas")
      attr(reg, "tipos") <- tipos
    }
  }

  comercio <- bloque("comercio", dplyr::bind_rows(spl_datos_comercio("x"), spl_datos_comercio("m")))
  # Comercio por secci\u00f3n del SA (con VCR) y por pa\u00eds (microdatos)
  comercio_det <- bloque("comercio_detalle", {
    xs <- spl_datos_comercio_detalle("x", "producto", nivel = "seccion")
    v <- spl_vcr(xs, "valor_usd", "seccion_sa", "cod_depto")
    xs <- xs[xs$cod_depto == cod, ]
    xs$vcr <- v$vcr[v$cod_depto == cod][match(xs$seccion_sa, v$seccion_sa[v$cod_depto == cod])]
    list(exportaciones = xs,
         destinos = spl_datos_comercio_detalle("x", "pais", depto = cod),
         origenes = spl_datos_comercio_detalle("m", "pais", depto = cod))
  })
  social <- bloque("social", spl_datos_social())
  capital <- bloque("capital_humano", spl_datos_capital_humano())
  vam <- bloque("municipios", spl_datos_vam(depto = cod))
  municipios <- NULL
  if (!is.null(vam)) {
    h <- spl_hhi(vam, "va_total", "cod_mpio")
    top <- vam[order(-vam$va_total), ]
    municipios <- tibble::tibble(
      anio = vam$anio[1], n_mpios = nrow(vam), hhi = h$hhi, n_equivalente = h$n_equivalente,
      mpio_principal = top$mpio[1], part_principal = 100 * top$va_total[1] / sum(vam$va_total),
      part_top3 = 100 * sum(utils::head(top$va_total, 3)) / sum(vam$va_total)
    )
  }

  ranking <- function(df, col, ...) {
    if (is.null(df) || !col %in% names(df)) return(NULL)
    r <- spl_ranking(df, !!col, "cod_depto", ...)
    r[r$cod_depto == cod, c(col, "posicion", "n")]
  }

  perfil <- list(
    depto = nombre, cod_depto = cod,
    poblacion = if (!is.null(pob)) pob[pob$cod_depto == cod, ] else NULL,
    pib_total = if (!is.null(resumen_pib)) resumen_pib[resumen_pib$cod_depto == cod, ] else NULL,
    pib = pib,
    estructura = if (!is.null(estructura)) estructura[estructura$cod_depto == cod, ] else NULL,
    empresas = emp,
    rues = reg,
    empleo = empleo,
    comercio = if (!is.null(comercio)) comercio[comercio$cod_depto == cod, ] else NULL,
    comercio_detalle = comercio_det,
    social = if (!is.null(social)) social[social$cod_depto == cod, ] else NULL,
    capital_humano = if (!is.null(capital)) capital[capital$cod_depto == cod, ] else NULL,
    municipios = municipios,
    rankings = list(
      pob_total = ranking(pob, "pob_total"),
      densidad = ranking(pob, "densidad"),
      pib = ranking(resumen_pib, "valor"),
      pib_pc = ranking(resumen_pib, "pib_pc_millones"),
      krugman = ranking(estructura, "krugman"),
      ipm = ranking(social, "ipm", descendente = FALSE),
      saber11 = ranking(capital, "saber11_global"),
      superior = ranking(capital, "matriculados_1000hab")
    ),
    errores = errores
  )
  class(perfil) <- "spl_perfil"
  perfil
}

lista_es <- function(x) {
  if (length(x) == 0) return("ninguna")
  if (length(x) == 1) return(x)
  paste(paste(x[-length(x)], collapse = ", "), "y", x[length(x)])
}

fmt_num <- function(x, d = 0) {
  ifelse(is.na(x), "s.d.", formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ","))
}

texto_rank <- function(r) {
  if (is.null(r) || !nrow(r) || is.na(r$posicion)) return("")
  sprintf(" (puesto %d de %d)", as.integer(r$posicion), as.integer(r$n))
}

#' @export
print.spl_perfil <- function(x, ...) {
  cli::cli_h1("Perfil de {x$depto} ({x$cod_depto})")
  if (!is.null(x$poblacion) && nrow(x$poblacion)) {
    p <- x$poblacion
    cli::cli_text("{.strong Poblaci\u00f3n {p$anio}:} {fmt_num(p$pob_total)} habitantes{texto_rank(x$rankings$pob_total)}; {fmt_num(p$pct_rural, 1)}% en centros poblados y rural disperso.")
    if (!is.null(p$densidad)) cli::cli_text("{.strong Densidad:} {fmt_num(p$densidad, 1)} hab/km\u00b2{texto_rank(x$rankings$densidad)}.")
  }
  if (!is.null(x$pib_total) && nrow(x$pib_total)) {
    t <- x$pib_total
    cli::cli_text("{.strong PIB {t$anio}:} {fmt_num(t$valor)} miles de millones de pesos, {fmt_num(t$part_nacional, 1)}% del pa\u00eds{texto_rank(x$rankings$pib)}.")
    if (!is.null(t$pib_pc_millones)) cli::cli_text("{.strong PIB por habitante:} {fmt_num(t$pib_pc_millones, 1)} millones de pesos{texto_rank(x$rankings$pib_pc)}.")
  }
  if (!is.null(x$pib)) {
    cli::cli_h2("Especializaci\u00f3n productiva (valor agregado)")
    esp <- x$pib[x$pib$lq > 1, ]
    for (i in seq_len(nrow(esp))) {
      cli::cli_li("{esp$cod_actividad[i]} {substr(esp$actividad[i], 1, 60)}: LQ {fmt_num(esp$lq[i], 2)}, SLQ {fmt_num(esp$slq[i], 2)}{if (isTRUE(esp$especializado[i])) ' (significativo)' else ''}, {fmt_num(100 * esp$part_depto[i], 1)}% del VA")
    }
    if (!is.null(x$estructura) && nrow(x$estructura)) {
      cli::cli_text("Krugman frente al resto del pa\u00eds: {fmt_num(x$estructura$krugman, 3)}{texto_rank(x$rankings$krugman)}; HHI sectorial: {fmt_num(x$estructura$hhi, 3)}.")
    }
  }
  if (!is.null(x$empleo) && nrow(x$empleo)) {
    cli::cli_h2("Empleo por secci\u00f3n (GEIH)")
    e <- x$empleo
    cli::cli_text("{fmt_num(sum(e$ocupados))} ocupados. Secciones con SLQ significativo: {lista_es(e$seccion[e$especializado %in% TRUE])}; con IEPT > 1,5: {lista_es(e$seccion[e$candidato %in% TRUE])}.")
  }
  if (!is.null(x$empresas)) {
    cli::cli_h2("Tejido empresarial (Supersociedades)")
    e <- x$empresas
    cli::cli_text("{fmt_num(sum(e$empresas))} sociedades. Secciones CIIU con especializaci\u00f3n significativa: {lista_es(e$seccion[e$clasificacion == 'especializado'])}.")
  }
  if (!is.null(x$rues)) {
    cli::cli_h2("Registro mercantil (RUES)")
    r <- x$rues
    tp <- attr(r, "tipos")
    det <- if (!is.null(tp)) paste0(" (", paste(sprintf("%s: %s", tp$tipo, fmt_num(tp$matriculas)), collapse = "; "), ")") else ""
    cli::cli_text("{fmt_num(sum(r$matriculas))} matr\u00edculas activas con actividad conocida{det}. Secciones con especializaci\u00f3n significativa: {lista_es(r$seccion[r$clasificacion == 'especializado'])}.")
  }
  if (!is.null(x$comercio) && nrow(x$comercio)) {
    cli::cli_h2("Comercio exterior")
    for (f in c("x", "m")) {
      c1 <- x$comercio[x$comercio$flujo == f & !is.na(x$comercio$participacion), ]
      if (nrow(c1)) cli::cli_li("{if (f == 'x') 'Exportaciones (sin petr\u00f3leo)' else 'Importaciones'} {c1$periodo} {c1$anio}: {fmt_num(c1$valor_miles_usd / 1000, 1)} millones USD ({fmt_num(c1$participacion, 2)}% del pa\u00eds)")
    }
  }
  if (!is.null(x$comercio_detalle) && nrow(x$comercio_detalle$exportaciones)) {
    cd <- x$comercio_detalle
    ex <- utils::head(cd$exportaciones, 3)
    cli::cli_text("Exportaciones {ex$anio[1]} por secci\u00f3n del SA: {paste(sprintf('%s (%s%%, VCR %s)', ex$nombre_seccion_sa, fmt_num(100 * ex$part_depto), fmt_num(ex$vcr, 2)), collapse = '; ')}.")
    cli::cli_text("Principales destinos: {paste(sprintf('%s %s%%', utils::head(cd$destinos$pais, 4), fmt_num(100 * utils::head(cd$destinos$part_depto, 4))), collapse = ', ')}.")
  }
  if (!is.null(x$social) && nrow(x$social)) {
    s <- x$social
    cli::cli_h2("Condiciones sociales {s$anio}")
    cli::cli_text("Pobreza monetaria: {fmt_num(s$pobreza_monetaria, 1)}%; pobreza extrema: {fmt_num(s$pobreza_extrema, 1)}%; Gini: {fmt_num(s$gini, 3)}; IPM: {fmt_num(s$ipm, 1)}%{texto_rank(x$rankings$ipm)} (cabecera {fmt_num(s$ipm_cabecera, 1)}%, rural {fmt_num(s$ipm_rural, 1)}%).")
  }
  if (!is.null(x$capital_humano) && nrow(x$capital_humano)) {
    h <- x$capital_humano
    cli::cli_h2("Capital humano")
    cli::cli_text("Saber 11 ({h$saber11_periodo}): puntaje global promedio {fmt_num(h$saber11_global, 1)}{texto_rank(x$rankings$saber11)}. Educaci\u00f3n superior ({h$superior_anio}): {fmt_num(h$matriculados)} matriculados, {fmt_num(h$matriculados_1000hab, 1)} por cada 1.000 habitantes{texto_rank(x$rankings$superior)}; {fmt_num(h$pct_ingenieria_ciencias, 1)}% en ingenier\u00eda y ciencias, {fmt_num(h$pct_agro, 1)}% en agronom\u00eda y veterinaria.")
  }
  if (!is.null(x$municipios)) {
    m <- x$municipios
    cli::cli_h2("Municipios (valor agregado {m$anio})")
    cli::cli_text("{m$n_mpios} municipios. {m$mpio_principal} concentra {fmt_num(m$part_principal, 1)}% del valor agregado y los 3 primeros {fmt_num(m$part_top3, 1)}%; HHI {fmt_num(m$hhi, 3)} (equivale a {fmt_num(m$n_equivalente, 1)} municipios de igual tama\u00f1o).")
  }
  if (length(x$errores)) {
    cli::cli_h2("Bloques no disponibles")
    for (n in names(x$errores)) cli::cli_li("{n}: {x$errores[[n]]}")
  }
  invisible(x)
}
