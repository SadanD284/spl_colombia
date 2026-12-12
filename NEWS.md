# splcolombia 0.5.1

* Corrige `spl_produccion_regional()`: las actividades de la MIP de las
  agrupaciones compuestas del PIB (D+E, G+H+I, M+N, O+P+Q y R+S+T) quedaban
  con producción regional cero, de modo que `spl_mip_regional()` subestimaba
  el tamaño del departamento (Atlántico: 2,7 % del valor agregado nacional en
  lugar de 4,4 %) y dejaba fuera de la red los servicios, la energía y el
  comercio. Cambian los multiplicadores, los encadenamientos y las redes.
* Nuevo cuaderno de clase `inst/notebooks/spl_clase_colab.ipynb`: teoría de
  los SPL y de cada indicador, selector de departamento, ejemplo resuelto
  de Atlántico y preguntas para estudiantes, con enlace "Abrir en Colab".

# splcolombia 0.5.0

Primera versión pública. Pendientes para próximas versiones: el Índice
Departamental de Competitividad y los flujos del RNDC.

* Datos de microdatos incluidos en el paquete: `empleo_geih` /
  `spl_datos_empleo()` (ocupados 2025 por departamento y rama, GEIH) y
  `comercio_producto`, `comercio_pais` / `spl_datos_comercio_detalle()`
  (exportaciones e importaciones 2025 por partida y país).
* `spl_perfil()` y el reporte incluyen empleo con LQ, SLQ e IEPT y el
  comercio por sección del SA con VCR y socios.
* `spl_participacion_importada()`: actualiza la parte importada de los
  insumos de la MIP 2021 con el cambio de la MUPNI (2021 a 2023);
  `spl_mip_regional(importaciones = "mupni")` es el nuevo valor por defecto.
* `spl_ellison_glaeser()`: índices de Ellison-Glaeser y Maurel-Sédillot;
  `spl_identificar()` los reporta por sección.

# splcolombia 0.4.0

Fase 4: articulación potencial.

* `spl_produccion_regional()` y `spl_mip_regional()`: MIP regional con FLQ
  (también LQ simple y CILQ), inversa de Leontief y multiplicadores.
* `spl_encadenamientos()`: Rasmussen-Hirschman, actividades clave e
  impulsoras y retención regional del multiplicador.
* Redes: `spl_red_actividades()`, `spl_grafico_red()`, `spl_red_empresas()` y
  `spl_mapa_red()`.
* Cuaderno de Google Colab (`inst/notebooks`) y guía de uso
  (`vignette("splcolombia")`).

# splcolombia 0.3.0

Fase 3: análisis municipal dentro del departamento.

* Base municipal: `spl_municipios()` (población, valor agregado, sociedades y
  polígonos) y `spl_empresas_mpio()` (sociedades por municipio y sección).
* Estadística espacial: `spl_pesos()`, `spl_moran()`, `spl_lisa()`,
  `spl_gi()`, `spl_moran_bi()` y `spl_tasa_suavizada()`. Avisa con menos de
  30 municipios y no calcula con menos de 8.
* `spl_identificar()`: zonas candidatas a SPL según especialización del
  departamento y puntos calientes de empresas por sección CIIU.
* Mapas: `spl_mapa_mpio()`, `spl_mapa_clusters()` y
  `spl_mapa_identificacion()`.
* Datos nuevos: `spl_datos_rues()` (matrículas activas del RUES por
  departamento) y `spl_datos_capital_humano()` (Saber 11 y educación
  superior). Ambos se incluyen en `spl_perfil()` y en el reporte.

# splcolombia 0.2.0

Fase 2: perfil y estadísticas departamentales.

* Indicadores: `spl_lq()` (con LQ simétrico e intervalo de confianza para
  conteos), `spl_slq()` (LQ estandarizado de O'Donoghue y Gleave),
  `spl_iept()`, `spl_gini()` (Brown), `spl_krugman()`, `spl_hhi()`,
  `spl_vcr()` y `spl_ranking()`.
* Documento de referencia de los indicadores en `referencias/`.
* Perfil departamental: `spl_perfil()` y su reporte HTML `spl_perfil_reporte()`.
* Gráficos: `spl_grafico_estructura()` y `spl_mapa_depto()`.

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
