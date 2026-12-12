# Alias de municipios: nombre normalizado -> código DIVIPOLA. Cubre nombres
# largos o antiguos frecuentes en registros administrativos.
.alias_mpio <- c(
  "BOGOTA" = "11001", "BOGOTA D C" = "11001", "BOGOTA DC" = "11001",
  "SANTAFE DE BOGOTA" = "11001", "SANTA FE DE BOGOTA" = "11001",
  "SANTAFE DE BOGOTA D C" = "11001", "BOGOTA DISTRITO CAPITAL" = "11001",
  "CUCUTA" = "54001", "SAN JOSE DE CUCUTA" = "54001",
  "CALI" = "76001", "SANTIAGO DE CALI" = "76001",
  "CARTAGENA" = "13001", "CARTAGENA DE INDIAS" = "13001",
  "TUMACO" = "52835", "SAN ANDRES DE TUMACO" = "52835",
  "MOMPOS" = "13468", "SANTA CRUZ DE MOMPOX" = "13468", "MOMPOX" = "13468",
  "SAN ANDRES" = "88001", "SAN ANDRES ISLA" = "88001",
  "PROVIDENCIA" = "88564", "PROVIDENCIA Y SANTA CATALINA" = "88564",
  "UBATE" = "25843", "VILLA DE SAN DIEGO DE UBATE" = "25843",
  "MARIQUITA" = "73443", "SAN SEBASTIAN DE MARIQUITA" = "73443",
  "TOLU" = "70820", "SANTIAGO DE TOLU" = "70820",
  "PIENDAMO" = "19548", "PIENDAMO TUNIA" = "19548",
  "ITAGUI" = "05360", "EL CARMEN DE VIBORAL" = "05148", "CARMEN DE VIBORAL" = "05148",
  "SANTAFE DE ANTIOQUIA" = "05042", "SANTA FE DE ANTIOQUIA" = "05042",
  "PURISIMA" = "23586", "PURISIMA DE LA CONCEPCION" = "23586",
  "CERETE" = "23162", "GUADALAJARA DE BUGA" = "76111", "BUGA" = "76111",
  "SOTARA" = "19760", "SOTARA PAISPAMBA" = "19760",
  "MANAURE BALCON DEL CESAR" = "20443", "MANAURE" = "20443",
  "LOPEZ DE MICAY" = "19418", "LOPEZ" = "19418",
  "VISTAHERMOSA" = "50711", "VISTA HERMOSA" = "50711",
  "ARMERO GUAYABAL" = "73055", "ARMERO" = "73055",
  "SAN VICENTE FERRER" = "05674", "CHIBOLO" = "47170",
  "BARRANCABERMEJA" = "68081", "VILLAVICENCIO" = "50001",
  "MEDELLIN" = "05001", "BARRANQUILLA" = "08001", "BUCARAMANGA" = "68001",
  "VILLA ROSARIO" = "54874", "CARMEN DE BOLIVAR" = "13244", "SINCE" = "70742",
  # Formas cortas usadas en Supersociedades; solo aplican con el departamento
  # (sin él, el nombre queda ambiguo con otros municipios homónimos)
  "SAN PEDRO" = "05664", "SANTUARIO" = "05697", "BOLIVAR" = "05101",
  "ANTIOQUIA" = "05042"
)

#' Homologar nombres de municipios a códigos DIVIPOLA
#'
#' Convierte textos como `"CUCUTA-NORTE DE SANTANDER"` (formato de la
#' Superintendencia de Sociedades), `"Medellín"` o `"SANTIAGO DE CALI"` al
#' código DIVIPOLA de 5 dígitos. Compara los nombres sin tildes ni
#' puntuación, usa una tabla de alias frecuentes y, si no hay coincidencia
#' exacta, una búsqueda aproximada dentro del departamento.
#'
#' Si el texto trae el departamento después de un separador (`"-"` por
#' defecto) o se indica con el argumento `depto`, la búsqueda se limita a ese
#' departamento. Sin departamento, los nombres repetidos en varios
#' departamentos (por ejemplo, "La Unión") quedan como `NA` con aviso.
#'
#' @param texto Vector de nombres de municipio.
#' @param depto Opcional. Nombre o código del departamento de cada elemento
#'   (un valor para todos o uno por elemento).
#' @param sep Separador entre municipio y departamento dentro de `texto`.
#'   Use `NULL` si el texto solo trae el municipio.
#' @param max_distancia Distancia máxima (número de caracteres distintos)
#'   para la búsqueda aproximada. Use `0` para desactivarla.
#' @param detalle Si es `TRUE` devuelve un `tibble` con el método usado.
#' @return Vector de códigos DIVIPOLA (5 dígitos) o `tibble` si `detalle = TRUE`.
#' @export
#' @examples
#' spl_homologar_mpio(c("CUCUTA-NORTE DE SANTANDER", "BOGOTA D.C.-BOGOTA D.C.",
#'                      "FLORIDABLANCA-SANTANDER", "Medellin"))
#' spl_homologar_mpio("La Unión", depto = "Nariño")
#' spl_homologar_mpio(c("Soledad", "Malambo", "Puerto Colonbia"),
#'                    depto = "Atlántico", detalle = TRUE)
spl_homologar_mpio <- function(texto, depto = NULL, sep = "-", max_distancia = 2,
                               detalle = FALSE) {
  texto <- as.character(texto)
  n <- length(texto)
  dv <- splcolombia::divipola
  deptos <- spl_divipola("depto")

  # 1. Separar municipio y departamento
  mpio_txt <- texto
  dep_cod <- rep(NA_character_, n)
  if (!is.null(depto)) {
    dep_cod <- rep_len(spl_codigo_depto(depto), n)
  }
  if (!is.null(sep)) {
    tiene <- !is.na(texto) & grepl(sep, texto, fixed = TRUE)
    if (any(tiene)) {
      pos <- regexpr(paste0(sep, "[^", sep, "]*$"), texto[tiene])
      cola <- substring(texto[tiene], pos + nchar(sep))
      cabeza <- substring(texto[tiene], 1, pos - 1)
      cod_cola <- spl_codigo_depto(cola, error = FALSE)
      ok <- !is.na(cod_cola)
      idx <- which(tiene)[ok]
      mpio_txt[idx] <- cabeza[ok]
      dep_cod[idx] <- ifelse(is.na(dep_cod[idx]), cod_cola[ok], dep_cod[idx])
    }
  }
  clave <- normalizar_texto(mpio_txt)
  clave <- trimws(gsub("\\b(D ?C|D ?T|DISTRITO|DISTRITO ESPECIAL|DISTRITO TURISTICO.*|ANM|CD)\\b$", "", clave, perl = TRUE))
  clave <- gsub(" (DPTO|DEPARTAMENTO)$", "", clave)

  # 2. Tabla de nombres normalizados
  nombres <- dplyr::bind_rows(
    tibble::tibble(clave = normalizar_texto(dv$mpio), cod_mpio = dv$cod_mpio),
    tibble::tibble(clave = normalizar_texto(dv$mpio_oficial), cod_mpio = dv$cod_mpio),
    tibble::tibble(clave = normalizar_texto(gsub("\\(.*\\)", "", dv$mpio)), cod_mpio = dv$cod_mpio),
    tibble::tibble(clave = names(.alias_mpio), cod_mpio = unname(.alias_mpio))
  ) |>
    dplyr::distinct()
  nombres$cod_depto <- substr(nombres$cod_mpio, 1, 2)

  res <- rep(NA_character_, n)
  metodo <- rep(NA_character_, n)
  for (i in seq_len(n)) {
    if (is.na(clave[i]) || clave[i] == "") next
    cand <- nombres[nombres$clave == clave[i], ]
    if (!is.na(dep_cod[i])) cand <- cand[cand$cod_depto == dep_cod[i], ]
    cods <- unique(cand$cod_mpio)
    if (length(cods) == 1) {
      res[i] <- cods
      metodo[i] <- "exacto"
    } else if (length(cods) > 1) {
      metodo[i] <- "ambiguo"
    } else if (max_distancia > 0) {
      pool <- if (is.na(dep_cod[i])) nombres else nombres[nombres$cod_depto == dep_cod[i], ]
      dist <- utils::adist(clave[i], pool$clave)[1, ]
      mejor <- which(dist == min(dist))
      cods <- unique(pool$cod_mpio[mejor])
      if (min(dist) <= max_distancia && length(cods) == 1) {
        res[i] <- cods
        metodo[i] <- "aproximado"
      }
    }
  }
  if (any(metodo == "ambiguo", na.rm = TRUE)) {
    cli::cli_warn(c(
      "{sum(metodo == 'ambiguo', na.rm = TRUE)} nombre{?s} existe{?n} en varios departamentos y qued{?\u00f3/aron} como NA: {.val {utils::head(unique(texto[metodo %in% 'ambiguo']), 5)}}.",
      "i" = "Indique el departamento con el argumento {.arg depto}."
    ))
  }
  if (!detalle) return(res)
  tibble::tibble(texto = texto, cod_mpio = res,
                 mpio = dv$mpio[match(res, dv$cod_mpio)],
                 depto = dv$depto[match(res, dv$cod_mpio)],
                 metodo = ifelse(is.na(metodo), "sin coincidencia", metodo))
}
