#' Sociedades reportantes a la Superintendencia de Sociedades
#'
#' Arma una tabla de empresas (una fila por sociedad) a partir de los
#' estados financieros NIIF publicados en datos.gov.co: razón social, CIIU
#' Rev. 4 A.C. de la actividad principal, municipio del domicilio con código
#' DIVIPOLA, ingresos de actividades ordinarias y total de activos.
#'
#' @param anio Año de corte de los estados financieros (31 de diciembre).
#'   Por defecto, el año anterior al actual si ya pasó junio; si no, dos
#'   años atrás.
#' @param depto Opcional. Nombres o códigos de departamento del domicilio.
#' @param solo_pymes Si es `TRUE` (por defecto) solo conserva las sociedades
#'   que reportan con NIIF para pymes (grupo 2).
#' @param actualizar Si es `TRUE` vuelve a consultar datos.gov.co.
#' @return Un `tibble` con `nit`, `razon_social`, `niif_grupo` (`"Plenas"` o
#'   `"Pymes"`), `tipo_estado` (individual o separado), `ciiu4`,
#'   `cod_mip68`, `seccion`, `cod_depto`, `depto`, `cod_mpio`, `mpio`,
#'   `ciudad_texto` (como la reporta la sociedad), `ingresos` y `activos`
#'   (en pesos, como se reportan), y `anio`.
#' @details Se usan estados financieros individuales o separados (no
#'   consolidados ni combinados) para no contar dos veces a los grupos
#'   empresariales. El municipio es el del domicilio, que no siempre es el de
#'   la planta. La primera consulta de un año puede tardar varios minutos;
#'   después se lee de la caché.
#' @export
#' @examples
#' \dontrun{
#' emp <- spl_datos_supersoc(depto = "Norte de Santander")
#' }
spl_datos_supersoc <- function(anio = NULL, depto = NULL, solo_pymes = TRUE,
                               actualizar = FALSE) {
  if (is.null(anio)) {
    hoy <- Sys.Date()
    anio <- as.integer(format(hoy, "%Y")) - if (as.integer(format(hoy, "%m")) >= 7) 1L else 2L
  }
  datos <- con_cache(paste0("supersoc_", anio), actualizar, function() {
    descargar_supersoc(anio)
  })
  if (solo_pymes) datos <- datos[datos$niif_grupo %in% "Pymes", ]
  if (!is.null(depto)) datos <- datos[datos$cod_depto %in% spl_codigo_depto(depto), ]
  datos
}

descargar_supersoc <- function(anio) {
  corte <- sprintf("fecha_corte = '%d-12-31T00:00:00.000'", anio)
  tipos <- "(punto_entrada like '%Individual%' OR punto_entrada like '%Separado%')"
  cli::cli_inform("Consultando la car\u00e1tula de los estados financieros {anio} en datos.gov.co (puede tardar unos minutos).")
  car <- consultar_socrata(
    "6hqw-m3dm",
    `$select` = "codigo_instancia, nit, punto_entrada, concepto, valor",
    `$where` = paste(corte, "AND", tipos, "AND (concepto like '%CIIU%'",
                     "OR concepto like 'Ciudad de la direcci%n del domicilio'",
                     "OR concepto like 'Departamento de la direcci%n del domicilio'",
                     "OR concepto like 'Raz%n social de la sociedad')")
  )
  if (!nrow(car)) {
    cli::cli_abort("No hay estados financieros con corte a diciembre de {anio} en datos.gov.co.", call = NULL)
  }
  car$campo <- ifelse(grepl("CIIU", car$concepto), "ciiu",
                      ifelse(grepl("^Ciudad", car$concepto), "ciudad",
                             ifelse(grepl("^Departamento", car$concepto), "depto_txt", "razon_social")))
  ancha <- car |>
    dplyr::distinct(.data$codigo_instancia, .data$nit, .data$punto_entrada, .data$campo,
                    .keep_all = TRUE) |>
    dplyr::select("codigo_instancia", "nit", "punto_entrada", "campo", "valor") |>
    tidyr::pivot_wider(names_from = "campo", values_from = "valor")

  cli::cli_inform("Consultando ingresos y activos {anio}.")
  ing <- consultar_socrata(
    "prwj-nzxa", `$select` = "codigo_instancia, valor",
    `$where` = paste(corte, "AND concepto = 'Ingresos de actividades ordinarias'",
                     "AND periodo = 'Periodo Actual'")
  )
  act <- consultar_socrata(
    "pfdp-zks5", `$select` = "codigo_instancia, valor",
    `$where` = paste(corte, "AND concepto = 'Total de activos'", "AND periodo = 'Periodo Actual'")
  )
  ancha$ingresos <- a_numero(ing$valor[match(ancha$codigo_instancia, ing$codigo_instancia)])
  ancha$activos <- a_numero(act$valor[match(ancha$codigo_instancia, act$codigo_instancia)])

  # Una fila por NIT: se prefiere el estado individual sobre el separado
  ancha$prioridad <- ifelse(grepl("Individual", ancha$punto_entrada), 1L, 2L)
  ancha <- ancha[order(ancha$nit, ancha$prioridad), ]
  ancha <- ancha[!duplicated(ancha$nit), ]

  ciudad <- ancha$ciudad
  cod_mpio <- spl_homologar_mpio(ciudad, sep = "-")
  # Si la ciudad no trae el departamento, usar el campo de departamento
  falta <- is.na(cod_mpio) & !is.na(ciudad)
  if (any(falta)) {
    dep <- spl_codigo_depto(ancha$depto_txt[falta], error = FALSE)
    cod_mpio[falta] <- suppressWarnings(
      spl_homologar_mpio(sub("-.*$", "", ciudad[falta]), depto = ifelse(is.na(dep), NA, dep), sep = NULL)
    )
  }
  ciiu4 <- limpiar_ciiu(substr(ancha$ciiu, 1, regexpr(" ", paste0(ancha$ciiu, " ")) - 1))
  dv <- splcolombia::divipola
  res <- tibble::tibble(
    nit = ancha$nit,
    razon_social = ancha$razon_social,
    niif_grupo = ifelse(grepl("Pymes", ancha$punto_entrada), "Pymes", "Plenas"),
    tipo_estado = ifelse(grepl("Individual", ancha$punto_entrada), "Individual", "Separado"),
    ciiu4 = ciiu4,
    cod_mip68 = suppressWarnings(spl_ciiu_a_mip(ciiu4)),
    seccion = suppressWarnings(spl_ciiu_a_mip(ciiu4, "seccion")),
    cod_depto = substr(cod_mpio, 1, 2),
    depto = dv$depto[match(substr(cod_mpio, 1, 2), dv$cod_depto)],
    cod_mpio = cod_mpio,
    mpio = dv$mpio[match(cod_mpio, dv$cod_mpio)],
    ciudad_texto = ciudad,
    ingresos = ancha$ingresos,
    activos = ancha$activos,
    anio = as.integer(anio)
  )
  n_sin <- sum(is.na(res$cod_mpio))
  if (n_sin) {
    cli::cli_warn("{n_sin} sociedad{?es} sin municipio DIVIPOLA (texto de ciudad no reconocido). Revise {.field ciudad_texto}.")
  }
  res
}
