# Ocupados por departamento y rama de actividad (CIIU Rev. 4 A.C., 2 dígitos)
# a partir de los microdatos anuales de la GEIH del DANE.
#
# - Base: módulo "Ocupados" de los 12 meses del año (catálogo GEIH del año en
#   microdatos.dane.gov.co).
# - Factores: para los 23 departamentos con representatividad anual se usa
#   el factor de expansión departamental (FEX_DPTO, catálogo "Factores de
#   Expansión Departamental"), que ya está anualizado. Para Bogotá y los
#   departamentos de Amazonía-Orinoquía y San Andrés se usa FEX_C18 / 12; en
#   estos últimos la precisión es baja (ver n_muestra).
#
# Descarga ~750 MB (12 archivos zip); se borran tras extraer el módulo.
# Ejecutar desde la raíz del paquete: Rscript data-raw/empleo_geih.R [año]

devtools::load_all(".")
args <- commandArgs(trailingOnly = TRUE)
anio <- if (length(args)) as.integer(args[1]) else 2025L
catalogo_geih <- c(`2025` = 853)            # GEIH del año
catalogo_fex <- 789                         # factores de expansión departamental
tmp <- file.path(tempdir(), "geih")
dir.create(tmp, showWarnings = FALSE)

enlaces <- function(id) {
  html <- paste(readLines(sprintf("https://microdatos.dane.gov.co/index.php/catalog/%d/get-microdata", id),
                          warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  m <- regmatches(html, gregexpr("mostrarModal\\('[^']*' , '[^']*'", html))[[1]]
  unique(data.frame(
    archivo = sub("mostrarModal\\('([^']*)'.*", "\\1", m),
    url = trimws(sub(".*, '([^']*)'$", "\\1", m))
  ))
}

bajar <- function(url, destino) {
  if (!file.exists(destino)) utils::download.file(url, destino, mode = "wb", quiet = TRUE)
  destino
}

# 1. Factores departamentales del año
fx <- enlaces(catalogo_fex)
fx <- fx[grepl(paste0(anio, "\\.zip$"), fx$archivo), ]
zf <- bajar(fx$url[1], file.path(tmp, "fex.zip"))
csvf <- grep("CSV/.*\\.CSV$", utils::unzip(zf, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
utils::unzip(zf, csvf, exdir = tmp, junkpaths = TRUE)
fex <- utils::read.csv2(file.path(tmp, basename(csvf)), colClasses = "character")
fex$llave <- paste(as.integer(fex$DIRECTORIO), as.integer(fex$SECUENCIA_P), as.integer(fex$ORDEN),
                   as.integer(fex$MES))
fex$FEX_DPTO <- as.numeric(fex$FEX_DPTO)

# 2. Ocupados de los 12 meses
meses <- enlaces(catalogo_geih[[as.character(anio)]])
meses <- meses[grepl(paste0(anio, "\\.zip$"), meses$archivo), ]
stopifnot(nrow(meses) == 12)
cols <- c("MES", "DIRECTORIO", "SECUENCIA_P", "ORDEN", "FEX_C18", "DPTO", "CLASE",
          "P6430", "P6920", "RAMA2D_R4")
ocu <- do.call(rbind, lapply(seq_len(nrow(meses)), function(k) {
  message("Mes: ", meses$archivo[k])
  z <- bajar(meses$url[k], file.path(tmp, sprintf("mes_%02d.zip", k)))
  nombre <- grep("^CSV/Ocupados\\.CSV$", utils::unzip(z, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
  utils::unzip(z, nombre, exdir = tmp, junkpaths = TRUE)
  x <- utils::read.csv2(file.path(tmp, basename(nombre)), colClasses = "character")
  unlink(z)
  x[, cols]
}))

ocu$llave <- paste(as.integer(ocu$DIRECTORIO), as.integer(ocu$SECUENCIA_P), as.integer(ocu$ORDEN),
                   as.integer(ocu$MES))
ocu$fex_dpto <- fex$FEX_DPTO[match(ocu$llave, fex$llave)]
ocu$cod_depto <- sprintf("%02d", as.integer(ocu$DPTO))
ocu$fex_c18 <- as.numeric(sub(",", ".", ocu$FEX_C18))
usa_dpto <- ocu$cod_depto %in% unique(sprintf("%02d", as.integer(fex$DPTO)))
ocu$factor <- ifelse(usa_dpto, ocu$fex_dpto, ocu$fex_c18 / 12)
ocu$fuente_factor <- ifelse(usa_dpto, "FEX_DPTO", "FEX_C18/12")
stopifnot(!anyNA(ocu$factor[usa_dpto]))

rama <- sprintf("%02d", suppressWarnings(as.integer(ocu$RAMA2D_R4)))
rama[rama == "NA"] <- NA
seccion_de_division <- function(d) {
  as.character(cut(as.integer(d), breaks = c(0, 3, 9, 33, 35, 39, 43, 47, 53, 56, 63, 66, 68, 75, 82, 84, 85, 88, 93, 96, 98, 99),
                   labels = LETTERS[1:21], right = TRUE))
}
ocu$division <- rama
ocu$seccion <- seccion_de_division(rama)
pos <- as.integer(ocu$P6430)
ocu$asalariado <- pos %in% c(1, 2, 3, 8)
ocu$cuenta_propia <- pos %in% 4
ocu$patron <- pos %in% 5
ocu$cotiza <- as.integer(ocu$P6920) %in% c(1, 3)
ocu$rural <- ocu$CLASE == "2"

empleo_geih <- ocu |>
  dplyr::filter(!is.na(.data$division)) |>
  dplyr::group_by(.data$cod_depto, .data$division, .data$seccion, .data$fuente_factor) |>
  dplyr::summarise(
    ocupados = sum(.data$factor),
    asalariados = sum(.data$factor * .data$asalariado),
    cuenta_propia = sum(.data$factor * .data$cuenta_propia),
    patrones = sum(.data$factor * .data$patron),
    cotizan_pension = sum(.data$factor * .data$cotiza),
    rurales = sum(.data$factor * .data$rural),
    n_muestra = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(anio = anio) |>
  dplyr::arrange(.data$cod_depto, .data$division)
empleo_geih <- as.data.frame(empleo_geih)
empleo_geih <- tibble::as_tibble(empleo_geih)

message("Ocupados totales: ", format(round(sum(empleo_geih$ocupados)), big.mark = "."))
usethis::use_data(empleo_geih, overwrite = TRUE, compress = "xz")
