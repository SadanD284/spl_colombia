# Construye la tabla `divipola` que se incluye en el paquete.
# Fuente: DIVIPOLA - Códigos municipios (DANE, datos.gov.co, gdxc-w37w) y
# nombres en mayúsculas/minúsculas de las proyecciones de población del DANE.
# Ejecutar desde la raíz del paquete: Rscript data-raw/divipola.R

library(dplyr)
devtools::load_all(".")

options(splcolombia.cache = "data-raw/cache")

d <- consultar_socrata("gdxc-w37w") |>
  as_tibble() |>
  transmute(
    cod_depto = cod_dpto,
    depto_oficial = dpto,
    cod_mpio,
    mpio_oficial = nom_mpio,
    tipo = tipo_municipio,
    lon = as.numeric(sub(",", ".", longitud)),
    lat = as.numeric(sub(",", ".", latitud))
  )

# Nombres con mayúsculas y minúsculas tomados de las proyecciones de población
pob <- readxl::read_excel(descargar(url_fuente("poblacion_mpio")),
                          sheet = 3, skip = 5, col_types = "text")
names(pob)[1:4] <- c("cod_depto", "depto", "cod_mpio", "mpio")
nombres <- pob |> distinct(cod_depto, depto, cod_mpio, mpio) |>
  filter(!is.na(cod_mpio))

divipola <- d |>
  left_join(nombres, by = c("cod_depto", "cod_mpio")) |>
  group_by(cod_depto) |>
  mutate(depto = dplyr::coalesce(depto, first(stats::na.omit(depto)))) |>
  ungroup() |>
  mutate(
    depto = dplyr::coalesce(depto, tools::toTitleCase(tolower(depto_oficial))),
    mpio = dplyr::coalesce(mpio, tools::toTitleCase(tolower(mpio_oficial)))
  ) |>
  select(cod_depto, depto, cod_mpio, mpio, tipo, lon, lat, depto_oficial, mpio_oficial) |>
  arrange(cod_mpio)

stopifnot(nrow(divipola) >= 1100, !anyNA(divipola$depto), !anyNA(divipola$mpio))
save(divipola, file = "data/divipola.rda", compress = "xz")
