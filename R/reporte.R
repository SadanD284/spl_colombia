#' Reporte HTML del perfil departamental
#'
#' Genera un reporte en HTML con el perfil del departamento (población, PIB,
#' especialización, empresas, comercio, condiciones sociales y municipios),
#' sus tablas y el gráfico de estructura productiva. Requiere los paquetes
#' `rmarkdown` y `knitr` y Pandoc (incluido en RStudio y en Google Colab).
#'
#' @param depto Nombre o código del departamento.
#' @param archivo Ruta del archivo HTML de salida. Por defecto,
#'   `perfil_<código>.html` en la carpeta de trabajo.
#' @param empresas Si es `TRUE` incluye el bloque de Supersociedades.
#' @param abrir Si es `TRUE` abre el reporte en el navegador.
#' @return Invisiblemente, la ruta del reporte.
#' @export
#' @examples
#' \dontrun{
#' spl_perfil_reporte("Norte de Santander")
#' }
spl_perfil_reporte <- function(depto, archivo = NULL, empresas = TRUE,
                               abrir = interactive()) {
  rlang::check_installed(c("rmarkdown", "knitr"), reason = "para generar el reporte.")
  cod <- spl_codigo_depto(depto)
  if (is.null(archivo)) archivo <- file.path(getwd(), paste0("perfil_", cod, ".html"))
  plantilla <- system.file("reporte", "perfil.Rmd", package = "splcolombia")
  tmp <- tempfile("perfil_")
  dir.create(tmp)
  file.copy(plantilla, tmp)
  salida <- rmarkdown::render(
    file.path(tmp, "perfil.Rmd"),
    params = list(depto = cod, empresas = empresas),
    output_file = basename(archivo), output_dir = dirname(normalizePath(archivo, mustWork = FALSE)),
    intermediates_dir = tmp, envir = new.env(), quiet = TRUE
  )
  cli::cli_inform("Reporte guardado en {.file {salida}}.")
  if (abrir) utils::browseURL(salida)
  invisible(salida)
}
