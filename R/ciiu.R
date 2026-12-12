#' Correspondencia CIIU Rev. 4 A.C. con la matriz insumo-producto
#'
#' Reglas para asignar una clase CIIU Rev. 4 A.C. a una de las 68 actividades
#' de la matriz insumo-producto (MIP) del DANE, base 2015, y a sus
#' agregaciones (25 actividades MIP, secciones CIIU y 12 agrupaciones del PIB
#' departamental). Cada regla se aplica por prefijo del código CIIU (clase de
#' 4 dígitos, grupo de 3 o división de 2); gana el prefijo más largo.
#'
#' Las reglas se construyeron a partir de las descripciones oficiales de las
#' actividades MIP, que enumeran su contenido CIIU. Revíselas antes de usarlas
#' en trabajos publicados.
#'
#' @format Un `tibble` con columnas `ciiu` (prefijo CIIU), `cod_mip68`,
#'   `actividad_mip68`, `cod_mip25`, `actividad_mip25`, `seccion` (letra CIIU) y
#'   `cod_pib12` (agrupación del PIB departamental).
#' @source DANE, metodología MIP, anexo 2 (tabla correlativa de actividades
#'   económicas). Script en `data-raw/ciiu_mip.R`.
"ciiu_mip"

#' Actividades de la matriz insumo-producto del DANE
#'
#' Las 68 actividades de la MIP base 2015 con su agregación en 25 actividades.
#'
#' @format Un `tibble` con `cod_mip68`, `actividad_mip68`, `cod_mip25` y
#'   `actividad_mip25`.
#' @source DANE, metodología MIP, anexo 2.
"mip_actividades"

#' Asignar códigos CIIU Rev. 4 A.C. a actividades de la MIP y del PIB
#'
#' @param ciiu4 Vector de códigos CIIU Rev. 4 A.C. Acepta formatos como
#'   `"4620"`, `"G4620"` (como los reporta Supersociedades), `"0111"` o `"111"`.
#' @param nivel Nivel de salida: `"mip68"` (68 actividades MIP, por defecto),
#'   `"mip25"` (25 actividades MIP), `"seccion"` (letra CIIU) o `"pib12"`
#'   (12 agrupaciones del PIB departamental).
#' @param detalle Si es `TRUE` devuelve un `tibble` con todos los niveles; si
#'   es `FALSE` (por defecto) un vector con el código del nivel pedido.
#' @return Vector de códigos o `tibble`.
#' @export
#' @examples
#' spl_ciiu_a_mip(c("G4620", "0123", "1011", "4520", "8511"))
#' spl_ciiu_a_mip("1082", nivel = "pib12")
#' spl_ciiu_a_mip(c("0111", "4711"), detalle = TRUE)
spl_ciiu_a_mip <- function(ciiu4, nivel = c("mip68", "mip25", "seccion", "pib12"),
                           detalle = FALSE) {
  nivel <- match.arg(nivel)
  cod <- limpiar_ciiu(ciiu4)
  reglas <- splcolombia::ciiu_mip
  idx <- rep(NA_integer_, length(cod))
  for (largo in 2:4) {
    r <- which(nchar(reglas$ciiu) == largo)
    m <- match(substr(cod, 1, largo), reglas$ciiu[r])
    idx[!is.na(m)] <- r[m[!is.na(m)]]
  }
  if (any(is.na(idx) & !is.na(cod))) {
    cli::cli_warn("Sin correspondencia para {sum(is.na(idx) & !is.na(cod))} c\u00f3digo{?s} CIIU: {.val {utils::head(unique(ciiu4[is.na(idx) & !is.na(cod)]), 5)}}.")
  }
  res <- reglas[idx, ]
  if (detalle) {
    return(tibble::tibble(ciiu4 = as.character(ciiu4), ciiu_limpio = cod) |>
             dplyr::bind_cols(res[, setdiff(names(res), "ciiu")]))
  }
  col <- switch(nivel, mip68 = "cod_mip68", mip25 = "cod_mip25",
                seccion = "seccion", pib12 = "cod_pib12")
  res[[col]]
}

# "G4620" -> "4620"; "111" -> "0111"; valores no válidos -> NA
limpiar_ciiu <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  tres <- which(nchar(x) == 3)
  x[tres] <- paste0("0", x[tres])
  x[is.na(x) | !nchar(x) %in% 4 | x %in% c("0000", "9999")] <- NA_character_
  x
}
