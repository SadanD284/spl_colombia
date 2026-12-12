.fuentes <- list(
  pib_departamento = list(
    descripcion = "PIB departamental por actividad econ\u00f3mica (12 agrupaciones, secciones CIIU Rev. 4), base 2015",
    entidad = "DANE - Cuentas nacionales departamentales",
    url = "https://www.dane.gov.co/files/operaciones/PIB/anex-PIBDep-departamento-2025pr.xlsx"
  ),
  vam = list(
    descripcion = "Valor agregado municipal por grandes actividades (primarias, secundarias, terciarias)",
    entidad = "DANE - Cuentas nacionales departamentales",
    url = "https://www.dane.gov.co/files/operaciones/PIB/anex-PIBDep-ValorAgreMuni-2011-2024p.xlsx"
  ),
  poblacion_mpio = list(
    descripcion = "Proyecciones de poblaci\u00f3n municipal por \u00e1rea (cabecera, centros poblados y rural disperso), 2018-2042",
    entidad = "DANE - Proyecciones de poblaci\u00f3n",
    url = "https://www.dane.gov.co/files/censo2018/proyecciones-de-poblacion/Municipal/PPED-AreaMun-2018-2042_VP.xlsx"
  ),
  pobreza_monetaria = list(
    descripcion = "Pobreza monetaria, pobreza extrema y Gini por departamento",
    entidad = "DANE - Pobreza monetaria",
    url = "https://www.dane.gov.co/files/operaciones/PM/anex-PMDepartamental-2025.xlsx"
  ),
  ipm = list(
    descripcion = "\u00cdndice de pobreza multidimensional por departamento (total, cabeceras, rural)",
    entidad = "DANE - Pobreza multidimensional",
    url = "https://www.dane.gov.co/files/operaciones/PM/anex-PMultidimensional-Departamental-2025.xlsx"
  ),
  exportaciones = list(
    descripcion = "Exportaciones seg\u00fan departamento de origen (excluye petr\u00f3leo y derivados), a\u00f1o corrido",
    entidad = "DANE - Comercio internacional",
    url = "https://www.dane.gov.co/files/operaciones/EXPORTACIONES/anex-EXPORTACIONES-oct2026.xlsx"
  ),
  importaciones = list(
    descripcion = "Importaciones seg\u00fan departamento de destino, a\u00f1o corrido",
    entidad = "DANE - Comercio internacional",
    url = "https://www.dane.gov.co/files/operaciones/IMP/anex-IMP-sep2026.xlsx"
  ),
  mip = list(
    descripcion = "Matriz insumo-producto sim\u00e9trica 2021 (68 actividades), nacional e importada",
    entidad = "DANE - Cuentas nacionales anuales",
    url = "https://www.dane.gov.co/files/operaciones/MIP/anex-MIP-2021.xlsx"
  ),
  mupni = list(
    descripcion = "Matriz de utilizaci\u00f3n desagregada en productos nacionales e importados (MUPNI) 2014-2023p",
    entidad = "DANE - Cuentas nacionales anuales",
    url = "https://www.dane.gov.co/files/operaciones/MUPNI/anex-MUPNI-2022-2023p.xlsx"
  ),
  mgn = list(
    descripcion = "Marco Geoestad\u00edstico Nacional 2025 (servicio ArcGIS de municipios y departamentos)",
    entidad = "DANE - Geoportal",
    url = "https://geoportal.dane.gov.co/mparcgis/rest/services/MGN2025/Serv_CapasMGN_2025/FeatureServer"
  ),
  divipola = list(
    descripcion = "DIVIPOLA - C\u00f3digos de municipios (conjunto gdxc-w37w)",
    entidad = "DANE en datos.gov.co",
    url = "https://www.datos.gov.co/resource/gdxc-w37w.json"
  ),
  supersoc_caratula = list(
    descripcion = "Estados financieros NIIF - Car\u00e1tula (CIIU, domicilio, raz\u00f3n social) (conjunto 6hqw-m3dm)",
    entidad = "Superintendencia de Sociedades en datos.gov.co",
    url = "https://www.datos.gov.co/resource/6hqw-m3dm.json"
  ),
  supersoc_resultados = list(
    descripcion = "Estados financieros NIIF - Estado de resultado integral (conjunto prwj-nzxa)",
    entidad = "Superintendencia de Sociedades en datos.gov.co",
    url = "https://www.datos.gov.co/resource/prwj-nzxa.json"
  ),
  supersoc_situacion = list(
    descripcion = "Estados financieros NIIF - Estado de situaci\u00f3n financiera (conjunto pfdp-zks5)",
    entidad = "Superintendencia de Sociedades en datos.gov.co",
    url = "https://www.datos.gov.co/resource/pfdp-zks5.json"
  ),
  rues = list(
    descripcion = "Registro \u00danico Empresarial y Social - matr\u00edculas mercantiles (conjunto c82u-588k)",
    entidad = "Confec\u00e1maras en datos.gov.co",
    url = "https://www.datos.gov.co/resource/c82u-588k.json"
  ),
  saber11 = list(
    descripcion = "Resultados \u00fanicos Saber 11 (conjunto kgxf-xxbe)",
    entidad = "ICFES en datos.gov.co",
    url = "https://www.datos.gov.co/resource/kgxf-xxbe.json"
  ),
  snies_matricula = list(
    descripcion = "Matr\u00edcula en educaci\u00f3n superior por programa (SNIES, conjunto 5wck-szir)",
    entidad = "Ministerio de Educaci\u00f3n Nacional en datos.gov.co",
    url = "https://www.datos.gov.co/resource/5wck-szir.json"
  )
)

#' Fuentes de información que usa el paquete
#'
#' Lista las fuentes oficiales con su dirección de descarga. Si una entidad
#' publica una versión nueva de un archivo (por ejemplo, el PIB de un año más
#' reciente), se puede cambiar la dirección sin esperar una versión nueva del
#' paquete con `options(splcolombia.url.<clave> = "nueva url")`, por ejemplo
#' `options(splcolombia.url.pib_departamento = "https://...")`.
#'
#' @return Un `tibble` con la clave, la descripción, la entidad y la URL vigente.
#' @export
#' @examples
#' spl_fuentes()
spl_fuentes <- function() {
  tibble::tibble(
    clave = names(.fuentes),
    descripcion = vapply(.fuentes, `[[`, "", "descripcion"),
    entidad = vapply(.fuentes, `[[`, "", "entidad"),
    url = vapply(names(.fuentes), url_fuente, "")
  )
}

url_fuente <- function(clave) {
  getOption(paste0("splcolombia.url.", clave), .fuentes[[clave]]$url)
}
