# splcolombia 0.1.0

Primera versión (fase 1: datos e infraestructura).

* Tablas y utilidades territoriales: `spl_divipola()`, `spl_codigo_depto()`,
  `spl_homologar_mpio()` y `spl_geometria()` (MGN 2025 del DANE).
* Correspondencia CIIU Rev. 4 A.C. → MIP: `spl_ciiu_a_mip()` y los datos
  `ciiu_mip` y `mip_actividades`.
* Descarga y limpieza de fuentes: `spl_datos_pib()`, `spl_datos_vam()`,
  `spl_datos_poblacion()`, `spl_datos_social()`, `spl_datos_comercio()`,
  `spl_datos_supersoc()`, `spl_datos_mip()` y `spl_datos_mupni()`.
* Lectura de archivos locales del RNDC: `spl_leer_rndc()`.
* Caché local de descargas: `spl_cache_dir()`, `spl_cache_limpiar()` y
  registro de fuentes `spl_fuentes()`.
