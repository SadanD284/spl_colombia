# Exportaciones e importaciones por departamento, producto (Sistema
# Armonizado a 4 dígitos) y país, a partir de los microdatos anuales del
# DANE (microdatos.dane.gov.co, catálogos EXPO e IMPO).
#
# - Exportaciones: departamento de origen (DPTO1), valor FOB en dólares,
#   país de destino (COD_PAI4, ISO 3).
# - Importaciones: departamento de destino (DEPTODES), valor CIF en dólares,
#   país de origen (PAISGEN, código numérico que se pasa a ISO 3 con la tabla
#   de las exportaciones).
#
# Descarga ~1 GB. Ejecutar desde la raíz del paquete:
#   Rscript data-raw/comercio_dane.R [año] [carpeta con los zip ya bajados]

devtools::load_all(".")
args <- commandArgs(trailingOnly = TRUE)
anio <- if (length(args) >= 1) as.integer(args[1]) else 2025L
carpeta <- if (length(args) >= 2) args[2] else file.path(tempdir(), "comercio")
dir.create(carpeta, showWarnings = FALSE)
catalogos <- c(expo = 859, impo = 856)      # catálogos 2025-2026

enlaces <- function(id) {
  html <- paste(readLines(sprintf("https://microdatos.dane.gov.co/index.php/catalog/%d/get-microdata", id),
                          warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  m <- regmatches(html, gregexpr("mostrarModal\\('[^']*' , '[^']*'", html))[[1]]
  unique(data.frame(archivo = sub("mostrarModal\\('([^']*)'.*", "\\1", m),
                    url = trimws(sub(".*, '([^']*)'$", "\\1", m))))
}
bajar <- function(id, patron) {
  e <- enlaces(id)
  e <- e[grepl(patron, e$archivo), ]
  vapply(seq_len(nrow(e)), function(k) {
    destino <- file.path(carpeta, e$archivo[k])
    if (!file.exists(destino)) utils::download.file(e$url[k], destino, mode = "wb", quiet = TRUE)
    destino
  }, character(1))
}
# Los meses vienen con formatos distintos: "23800,00", " 178.325,47 ", "36900000"
num <- function(x) {
  x <- gsub("\\s", "", x)
  coma <- grepl(",", x)
  x[coma] <- gsub(",", ".", gsub(".", "", x[coma], fixed = TRUE), fixed = TRUE)
  varios <- !coma & lengths(regmatches(x, gregexpr(".", x, fixed = TRUE))) > 1
  x[varios] <- gsub(".", "", x[varios], fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
leer_csv <- function(con, cols) {
  # Sin recodificar (hay meses en latin1 y otros en UTF-8): las columnas que
  # se usan son num\u00e9ricas o c\u00f3digos
  x <- utils::read.csv2(con, colClasses = "character", check.names = FALSE, encoding = "latin1")
  names(x) <- sub("^[^A-Za-z]+", "", trimws(names(x)))
  x[, cols]
}

# Exportaciones: un zip anual con un zip por mes
zexp <- bajar(catalogos[["expo"]], sprintf("Expo_%d\\.zip$", anio))
tmp <- file.path(carpeta, "expo")
utils::unzip(zexp, exdir = tmp)
expo <- do.call(rbind, lapply(list.files(tmp, "\\.zip$", full.names = TRUE), function(z) {
  csv <- grep("\\.csv$", utils::unzip(z, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
  utils::unzip(z, csv, exdir = tmp)
  leer_csv(file.path(tmp, csv), c("PAIS", "COD_PAI4", "DPTO1", "POSAR", "PNK", "FOBDOL"))
}))
paises <- unique(expo[, c("PAIS", "COD_PAI4")])
paises <- paises[!duplicated(paises$PAIS), ]

# Importaciones: uno o varios zip con una carpeta por mes
zimp <- bajar(catalogos[["impo"]], sprintf("Impo_%d.*\\.zip$", anio))
# Los zip traen carpetas o zip por mes, y algunos meses se repiten entre
# archivos: se toma una sola versi\u00f3n de cada mes (la del \u00faltimo zip).
tmpi <- file.path(carpeta, "impo")
for (z in zimp) {
  csvs <- grep("\\.(csv|zip)$", utils::unzip(z, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
  utils::unzip(z, csvs, exdir = tmpi, junkpaths = TRUE, overwrite = TRUE)
  for (zz in list.files(tmpi, "\\.zip$", full.names = TRUE)) {
    cc <- grep("\\.csv$", utils::unzip(zz, list = TRUE)$Name, value = TRUE, ignore.case = TRUE)
    utils::unzip(zz, cc, exdir = tmpi, junkpaths = TRUE, overwrite = TRUE)
    unlink(zz)
  }
}
csv_meses <- list.files(tmpi, "\\.csv$", full.names = TRUE, ignore.case = TRUE)
stopifnot(length(csv_meses) == 12)
impo <- do.call(rbind, lapply(csv_meses, function(csv) {
  message("Importaciones: ", basename(csv))
  leer_csv(csv, c("PAISGEN", "DEPTODES", "NABAN", "PNK", "VACID"))
}))

armar <- function(cod_depto, posar, pais, valor, kg, flujo) {
  tibble::tibble(
    flujo = flujo,
    cod_depto = sprintf("%02d", suppressWarnings(as.integer(cod_depto))),
    hs4 = substr(sprintf("%010s", gsub("\\D", "", posar)), 1, 4),
    pais = pais, valor_usd = num(valor), kg = num(kg)
  )
}
x <- armar(expo$DPTO1, expo$POSAR, expo$COD_PAI4, expo$FOBDOL, expo$PNK, "x")
m <- armar(impo$DEPTODES, impo$NABAN, paises$COD_PAI4[match(sprintf("%03d", as.integer(impo$PAISGEN)),
                                                            sprintf("%03d", as.integer(paises$PAIS)))],
           impo$VACID, impo$PNK, "m")
m$pais[is.na(m$pais)] <- "ZZZ"
todo <- rbind(x, m)
todo <- todo[todo$cod_depto %in% splcolombia::divipola$cod_depto, ]
todo$hs4 <- gsub(" ", "0", todo$hs4)

comercio_producto <- todo |>
  dplyr::group_by(.data$flujo, .data$cod_depto, .data$hs4) |>
  dplyr::summarise(valor_usd = sum(.data$valor_usd, na.rm = TRUE), kg = sum(.data$kg, na.rm = TRUE),
                   .groups = "drop") |>
  dplyr::mutate(anio = anio)
comercio_pais <- todo |>
  dplyr::group_by(.data$flujo, .data$cod_depto, .data$pais) |>
  dplyr::summarise(valor_usd = sum(.data$valor_usd, na.rm = TRUE), .groups = "drop") |>
  dplyr::mutate(anio = anio)

message("Exportaciones: ", round(sum(x$valor_usd) / 1e6), " millones USD; importaciones: ",
        round(sum(m$valor_usd) / 1e6), " millones USD")
usethis::use_data(comercio_producto, comercio_pais, overwrite = TRUE, compress = "xz")
