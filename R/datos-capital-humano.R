#' Capital humano por departamento (Saber 11 y matrícula en educación superior)
#'
#' Resume, por departamento, los resultados de la prueba Saber 11 (ICFES) y
#' la matrícula en educación superior (SNIES) publicados en datos.gov.co.
#'
#' @param actualizar Si es `TRUE` vuelve a consultar datos.gov.co.
#' @return Un `tibble` con una fila por departamento: `saber11_periodo`,
#'   `saber11_estudiantes`, `saber11_global` y `saber11_matematicas`
#'   (puntajes promedio, según el departamento del colegio),
#'   `superior_anio`, `matriculados` (educación superior, según el
#'   departamento donde se ofrece el programa), `matriculados_1000hab`,
#'   `pct_ingenieria_ciencias` (ingeniería, arquitectura, matemáticas y
#'   ciencias naturales), `pct_agro` (agronomía y veterinaria) y
#'   `pct_economia_admin`.
#' @details Se usa el último periodo publicado en datos.gov.co: Saber 11
#'   llega hasta el calendario A de 2022 y la matrícula del SNIES hasta el
#'   primer semestre de 2021. Si se publica un conjunto más reciente, su
#'   dirección se cambia con `options(splcolombia.url.saber11 = ...)` o
#'   `options(splcolombia.url.snies_matricula = ...)`, siempre que conserve
#'   las mismas columnas.
#' @export
#' @examples
#' \dontrun{
#' ch <- spl_datos_capital_humano()
#' spl_ranking(ch, saber11_global, cod_depto)
#' }
spl_datos_capital_humano <- function(actualizar = FALSE) {
  con_cache("capital_humano", actualizar, function() {
    s11 <- datos_saber11()
    sup <- datos_snies()
    res <- dplyr::full_join(s11, sup, by = "cod_depto")
    pob <- tryCatch(spl_datos_poblacion("depto", anio = res$superior_anio[!is.na(res$superior_anio)][1],
                                        con_area = FALSE), error = function(e) NULL)
    if (!is.null(pob)) {
      res$matriculados_1000hab <- 1000 * res$matriculados / pob$pob_total[match(res$cod_depto, pob$cod_depto)]
    }
    dv <- splcolombia::divipola
    res$depto <- dv$depto[match(res$cod_depto, dv$cod_depto)]
    res <- res[!is.na(res$depto), ]
    res[, c("cod_depto", "depto", setdiff(names(res), c("cod_depto", "depto")))] |>
      dplyr::arrange(.data$cod_depto)
  })
}

id_socrata <- function(clave) sub("^.*/resource/([a-z0-9-]+)\\.json$", "\\1", url_fuente(clave))

datos_saber11 <- function() {
  id <- id_socrata("saber11")
  per <- consultar_socrata(id, `$select` = "max(periodo) AS p",
                           `$where` = "periodo like '%4' OR periodo like '%2'")$p
  cli::cli_inform("Consultando Saber 11 (periodo {per}).")
  x <- consultar_socrata(
    id,
    `$select` = paste("cole_cod_depto_ubicacion AS cod, count(distinct estu_consecutivo) AS n,",
                      "avg(punt_global::number) AS global, avg(punt_matematicas::number) AS mat"),
    `$where` = sprintf("periodo = '%s'", per),
    `$group` = "cole_cod_depto_ubicacion"
  )
  tibble::tibble(
    cod_depto = sprintf("%02d", suppressWarnings(as.integer(x$cod))),
    saber11_periodo = sub("^([0-9]{4})([0-9])$", "\\1-\\2", per),
    saber11_estudiantes = as.integer(x$n),
    saber11_global = as.numeric(x$global),
    saber11_matematicas = as.numeric(x$mat)
  ) |>
    dplyr::filter(!is.na(.data$cod_depto) & .data$cod_depto != "NA")
}

datos_snies <- function() {
  id <- id_socrata("snies_matricula")
  ult <- consultar_socrata(id, `$select` = "max(a_o) AS a")$a
  # El segundo semestre del conjunto est\u00e1 incompleto: se usa el primero
  sem <- "1"
  cli::cli_inform("Consultando la matr\u00edcula en educaci\u00f3n superior (SNIES {ult}-{sem}).")
  col <- consultar_socrata(id, paso = 1, max_filas = 1)
  vcol <- grep("^matriculados", names(col), value = TRUE)[1]
  x <- consultar_socrata(
    id,
    `$select` = sprintf("c_digo_del_departamento_programa AS cod, id_area AS area, sum(%s::number) AS n", vcol),
    `$where` = sprintf("a_o = '%s' AND semestre = '%s'", ult, sem),
    `$group` = "c_digo_del_departamento_programa, id_area"
  )
  x$cod_depto <- sprintf("%02d", suppressWarnings(as.integer(x$cod)))
  x$n <- as.numeric(x$n)
  x |>
    dplyr::group_by(.data$cod_depto) |>
    dplyr::summarise(
      superior_anio = as.integer(ult),
      matriculados = sum(.data$n),
      pct_ingenieria_ciencias = 100 * sum(.data$n[.data$area %in% c("7", "8")]) / sum(.data$n),
      pct_agro = 100 * sum(.data$n[.data$area %in% "1"]) / sum(.data$n),
      pct_economia_admin = 100 * sum(.data$n[.data$area %in% "6"]) / sum(.data$n),
      .groups = "drop"
    )
}
