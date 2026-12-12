# Cámaras de comercio y departamento de su sede. Algunas cámaras atienden
# municipios de otros departamentos (por ejemplo, la de Bogotá atiende 59
# municipios de Cundinamarca); el RUES público no trae el municipio, así que
# se asigna todo al departamento de la sede.
.camaras <- tibble::tribble(
  ~codigo_camara, ~cod_depto,
  "01", "63", "02", "68", "03", "08", "04", "11", "05", "68", "06", "76",
  "07", "76", "08", "76", "09", "13", "10", "76", "11", "54", "12", "17",
  "13", "15", "14", "25", "15", "73", "16", "73", "17", "52", "18", "17",
  "19", "13", "20", "17", "21", "05", "22", "23", "23", "41", "24", "76",
  "25", "54", "26", "52", "27", "66", "28", "19", "29", "27", "30", "44",
  "31", "88", "32", "47", "33", "66", "34", "70", "35", "15", "36", "76",
  "37", "52", "38", "15", "39", "20", "40", "50", "41", "18", "42", "91",
  "43", "76", "44", "05", "45", "73", "46", "86", "47", "25", "48", "81",
  "49", "54", "50", "85", "51", "05", "52", "05", "53", "20", "54", "66",
  "55", "05", "56", "81", "57", "95", "58", "25"
)

#' Matrículas mercantiles activas del RUES por departamento
#'
#' Cuenta las matrículas activas y renovadas del Registro Único Empresarial
#' y Social (Confecámaras, en datos.gov.co) por cámara de comercio,
#' actividad principal (CIIU Rev. 4 A.C.) y tipo de matriculado, y asigna
#' cada cámara al departamento de su sede.
#'
#' @param depto Opcional. Nombres o códigos de departamento para filtrar.
#' @param renovado_desde Año mínimo de la última renovación. Por defecto, el
#'   año anterior al actual: así se descartan las matrículas activas en el
#'   papel pero sin renovar.
#' @param actualizar Si es `TRUE` vuelve a consultar datos.gov.co.
#' @return Un `tibble` con `cod_depto`, `depto`, `codigo_camara`, `camara`,
#'   `ciiu4`, `seccion`, `cod_mip68`, `tipo` (`"Persona natural"`,
#'   `"Sociedad"` o `"ESAL y economía solidaria"`) y `matriculas`.
#' @details El RUES público no trae el municipio ni la dirección, solo la
#'   cámara de comercio, por eso solo sirve a escala departamental. Algunas
#'   cámaras atienden municipios de otro departamento (la de Bogotá cubre 59
#'   municipios de Cundinamarca, la de Villavicencio cubre Vichada y otras
#'   zonas de la Orinoquía); todo se asigna al departamento de la sede, y
#'   Guainía, Vaupés y Vichada no tienen cámara propia. Los establecimientos
#'   de comercio, sucursales y agencias no se incluyen. La consulta agregada
#'   tarda alrededor de un minuto y se guarda en caché.
#' @export
#' @examples
#' \dontrun{
#' rues <- spl_datos_rues()
#' spl_lq(rues, matriculas, seccion, cod_depto, ic = TRUE)
#' }
spl_datos_rues <- function(depto = NULL, renovado_desde = NULL, actualizar = FALSE) {
  if (is.null(renovado_desde)) renovado_desde <- as.integer(format(Sys.Date(), "%Y")) - 1L
  datos <- con_cache(paste0("rues_", renovado_desde), actualizar, function() {
    descargar_rues(renovado_desde)
  })
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  datos
}

descargar_rues <- function(renovado_desde) {
  cli::cli_inform("Consultando el RUES en datos.gov.co (matr\u00edculas activas renovadas desde {renovado_desde}).")
  x <- consultar_socrata(
    "c82u-588k",
    `$select` = "codigo_camara, camara_comercio, cod_ciiu_act_econ_pri, categoria_matricula, organizacion_juridica, count(*) AS n",
    `$where` = sprintf("estado_matricula = 'ACTIVA' AND ultimo_ano_renovado >= '%d' AND ultimo_ano_renovado <= '%s'",
                       renovado_desde, format(Sys.Date(), "%Y")),
    `$group` = "codigo_camara, camara_comercio, cod_ciiu_act_econ_pri, categoria_matricula, organizacion_juridica",
    `$order` = "codigo_camara, cod_ciiu_act_econ_pri, categoria_matricula, organizacion_juridica"
  )
  if (nrow(x) == 0) cli::cli_abort("El RUES no devolvi\u00f3 registros.", call = NULL)
  oj <- toupper(stringi::stri_trans_general(x$organizacion_juridica %||% NA_character_, "Latin-ASCII"))
  tipo <- ifelse(grepl("PERSONA NATURAL", x$categoria_matricula),
                 "Persona natural",
                 ifelse(grepl("^SOCIEDAD|UNIPERSONAL|OTRAS SOCIEDADES", oj), "Sociedad",
                        "ESAL y econom\u00eda solidaria"))
  ciiu4 <- limpiar_ciiu(x$cod_ciiu_act_econ_pri)
  res <- tibble::tibble(
    codigo_camara = x$codigo_camara, camara = x$camara_comercio,
    ciiu4 = ciiu4, tipo = tipo, matriculas = as.integer(x$n)
  ) |>
    dplyr::group_by(.data$codigo_camara, .data$camara, .data$ciiu4, .data$tipo) |>
    dplyr::summarise(matriculas = sum(.data$matriculas), .groups = "drop")
  res$cod_depto <- .camaras$cod_depto[match(res$codigo_camara, .camaras$codigo_camara)]
  if (anyNA(res$cod_depto)) {
    nuevas <- unique(res$camara[is.na(res$cod_depto)])
    cli::cli_warn("C\u00e1maras sin departamento asignado: {nuevas}. Se excluyen.")
    res <- res[!is.na(res$cod_depto), ]
  }
  dv <- splcolombia::divipola
  res$depto <- dv$depto[match(res$cod_depto, dv$cod_depto)]
  res$seccion <- suppressWarnings(spl_ciiu_a_mip(res$ciiu4, "seccion"))
  res$cod_mip68 <- suppressWarnings(spl_ciiu_a_mip(res$ciiu4))
  res[, c("cod_depto", "depto", "codigo_camara", "camara", "ciiu4", "seccion",
          "cod_mip68", "tipo", "matriculas")]
}
