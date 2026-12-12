# splcolombia

Paquete de R para analizar el potencial de **Sistemas Productivos Locales (SPL)** a nivel departamental en Colombia.

[![Abrir el cuaderno de clase en Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/SadanD284/spl_colombia/blob/main/inst/notebooks/spl_clase_colab.ipynb)

> **Estado:** versión 0.5.1. Datos, perfil departamental, análisis municipal y articulación potencial (fases 1 a 4).

## Objetivo

Ofrecer herramientas reproducibles para identificar y caracterizar aglomeraciones productivas en los departamentos de Colombia, articulando información económica, territorial y empresarial. El paquete está pensado para uso docente (cursos de maestría, con ejecución en Google Colab) y para investigación en economía regional y urbana.

## Instalación

```r
# install.packages("pak")
pak::pak("SadanD284/spl_colombia")
# o bien: remotes::install_github("SadanD284/spl_colombia")
```

En Google Colab (entorno R) se instala igual. Para que las descargas no se repitan en cada sesión, se puede guardar la caché en Google Drive:

```r
options(splcolombia.cache = "/content/drive/MyDrive/splcolombia_cache")
```

## Fase 1: datos e infraestructura

Todas las tablas usan los códigos DIVIPOLA (2 dígitos para departamento, 5 para municipio) como llave. El argumento `depto` acepta nombres (`"Atlántico"`, `"Norte de Santander"`) o códigos (`"08"`).

| Función | Qué hace | Fuente |
|---|---|---|
| `spl_divipola()` | Códigos y nombres de departamentos y municipios | DANE (datos.gov.co) |
| `spl_codigo_depto()` | Nombre de departamento → código | |
| `spl_homologar_mpio()` | `"CUCUTA-NORTE DE SANTANDER"` → `"54001"`, con alias y búsqueda aproximada | |
| `spl_geometria()` | Polígonos `sf` de municipios o departamentos | DANE, MGN 2025 |
| `spl_ciiu_a_mip()` | CIIU Rev. 4 A.C. → actividad de la MIP (68 o 25), sección o agrupación del PIB | DANE, metodología MIP |
| `spl_datos_pib()` | PIB departamental por 12 agrupaciones de actividad, corrientes o constantes | DANE, cuentas departamentales |
| `spl_datos_vam()` | Valor agregado municipal (primario, secundario, terciario) | DANE |
| `spl_datos_poblacion()` | Población, ruralidad y densidad por depto o municipio | DANE, proyecciones CNPV 2018 |
| `spl_datos_social()` | Pobreza monetaria, extrema, Gini e IPM | DANE |
| `spl_datos_comercio()` | Exportaciones e importaciones por departamento | DANE |
| `spl_datos_supersoc()` | Sociedades con CIIU, municipio DIVIPOLA, ingresos y activos (foco en pymes) | Supersociedades (datos.gov.co) |
| `spl_datos_mip()` / `spl_datos_mupni()` | Matriz insumo-producto 2021 y MUPNI (nacional/importado) | DANE |
| `spl_leer_rndc()` | Lee y estandariza archivos locales del RNDC | Archivos del usuario |
| `spl_fuentes()` | Lista de fuentes y direcciones de descarga | |
| `spl_cache_dir()` / `spl_cache_limpiar()` | Ubicación y limpieza de la caché local | |

## Fase 2: perfil y estadísticas departamentales

| Función | Qué hace |
|---|---|
| `spl_lq()` | Cociente de localización, LQ simétrico y, para conteos, intervalo de confianza (Moineddin et al., 2003) |
| `spl_slq()` | LQ estandarizado (O'Donoghue y Gleave, 2004): z de log(LQ), umbral 1,96 o 1,65, tamaño mínimo y prueba de normalidad |
| `spl_iept()` | Índice de especialización productiva territorial (empleo sobre población), con umbrales de población, empleo y establecimientos |
| `spl_gini()` | Gini del tamaño de las empresas con la fórmula de Brown (datos individuales o por tramos) |
| `spl_krugman()` | Índice de disimilitud estructural de Krugman frente al resto del país |
| `spl_hhi()` | Concentración de Herfindahl-Hirschman (sectores, municipios, productos) |
| `spl_vcr()` | Ventaja comparativa revelada de Balassa y su versión simétrica |
| `spl_ranking()` | Posición del departamento frente a los demás |
| `spl_perfil()` | Perfil del departamento en un solo objeto; `print()` da un resumen |
| `spl_perfil_reporte()` | Reporte HTML del departamento |
| `spl_grafico_estructura()` | Participaciones sectoriales del depto frente a Colombia, con LQ |
| `spl_mapa_depto()` | Mapa de departamentos para cualquier indicador |

```r
p <- spl_perfil("Atlántico")
p                              # resumen en consola
spl_grafico_estructura(p)
spl_perfil_reporte("Atlántico") # perfil_08.html

# LQ de todos los departamentos con el PIB y mapa de la industria
pib <- spl_datos_pib()
sect <- pib[!pib$cod_actividad %in% c("VA", "IMP", "PIB"), ]
slq <- spl_slq(sect, valor, cod_actividad, cod_depto)
spl_mapa_depto(slq[slq$cod_actividad == "C", ], slq, centro = 0, destacar = "Atlántico")
```

## Fase 3: análisis municipal dentro del departamento

Requiere `sf` y `spdep` (`install.packages(c("sf", "spdep"))`). Todo el análisis se hace entre los municipios del departamento elegido; con menos de 30 municipios el paquete avisa que los resultados son poco estables y con menos de 8 (San Andrés) no calcula.

| Función | Qué hace |
|---|---|
| `spl_municipios()` | Base municipal: población, ruralidad, valor agregado (total, por habitante y por grandes ramas), sociedades y polígonos |
| `spl_empresas_mpio()` | Sociedades por municipio y sección CIIU, con ceros |
| `spl_pesos()` | Matriz de pesos: reina, torre, k vecinos o distancia; une las islas a su vecino más cercano |
| `spl_moran()` | I de Moran global con valor p normal y por permutación |
| `spl_lisa()` | LISA: agrupamientos alto-alto, bajo-bajo y atípicos, con ajuste opcional por pruebas múltiples (FDR, Bonferroni) |
| `spl_gi()` | Puntos calientes y fríos Gi* de Getis-Ord |
| `spl_moran_bi()` | I de Moran bivariado |
| `spl_tasa_suavizada()` | Tasas por habitante suavizadas por Bayes empírico (global o local) |
| `spl_identificar()` | Zonas candidatas a SPL: especialización del departamento (LQ con IC) + puntos calientes de empresas por sección |
| `spl_mapa_mpio()`, `spl_mapa_clusters()`, `spl_mapa_identificacion()` | Mapas municipales |

```r
m <- spl_municipios("Santander")
spl_moran(m, va_pc)                       # ¿se agrupan los municipios de mayor valor agregado por habitante?
m <- spl_lisa(m, va_pc)
spl_mapa_clusters(m)
m <- spl_gi(m, empresas_10mil, w = "knn", k = 5)
spl_mapa_clusters(m, "gi")

id <- spl_identificar("Santander")
id                                        # resumen por tipo
id$resumen
spl_mapa_identificacion(id, "C")
```

## Fase 4: articulación potencial

| Función | Qué hace |
|---|---|
| `spl_produccion_regional()` | Valor agregado y producción del departamento en las 68 actividades de la MIP (PIB departamental + ingresos de las sociedades) |
| `spl_mip_regional()` | Coeficientes técnicos regionales con FLQ de Flegg (o LQ simple / CILQ), inversa de Leontief y multiplicadores |
| `spl_participacion_importada()` | Parte importada de los insumos por actividad, MIP 2021 actualizada con el cambio de la MUPNI (correspondencia actividades MIP → divisiones CPC hecha a mano); `spl_mip_regional()` la usa por defecto |
| `spl_encadenamientos()` | Encadenamientos de Rasmussen-Hirschman, actividades clave/impulsoras/base y retención del multiplicador |
| `spl_red_actividades()`, `spl_grafico_red()` | Red de articulación potencial entre actividades |
| `spl_red_empresas()`, `spl_mapa_red()` | Red potencial de proveedores entre las sociedades del departamento, por municipios |

```r
r <- spl_mip_regional("Caldas", delta = 0.3)
r
spl_encadenamientos(r)
red <- spl_red_actividades(r)
spl_grafico_red(red)
spl_mapa_red(spl_red_empresas(r))
```

## Google Colab y guía

- **Cuaderno de clase** sobre Sistemas Productivos Locales, con la teoría de cada indicador, selector de departamento, ejemplo resuelto e interpretado para Atlántico y preguntas para los estudiantes: [`inst/notebooks/spl_clase_colab.ipynb`](inst/notebooks/spl_clase_colab.ipynb)  
  [![Abrir en Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/SadanD284/spl_colombia/blob/main/inst/notebooks/spl_clase_colab.ipynb)
- Cuaderno técnico con todo el recorrido de funciones: [`inst/notebooks/splcolombia_colab.ipynb`](inst/notebooks/splcolombia_colab.ipynb)  
  [![Abrir en Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/SadanD284/spl_colombia/blob/main/inst/notebooks/splcolombia_colab.ipynb)
- Guía de uso: `vignette("splcolombia")`.

### Ejemplo de la fase 1

```r
library(splcolombia)

# Estructura productiva del Atlántico
pib <- spl_datos_pib(depto = "Atlántico")

# Municipios del Atlántico: valor agregado, población y mapa
vam <- spl_datos_vam(depto = "Atlántico")
pob <- spl_datos_poblacion("mpio", depto = "Atlántico")
mapa <- spl_geometria("mpio", depto = "Atlántico")

# Pymes del departamento con su actividad MIP
pymes <- spl_datos_supersoc(depto = "Atlántico")

# Matriz insumo-producto nacional (parte de origen nacional)
mip <- spl_datos_mip("nacional")
mip
```

### Actualizar una fuente

Los archivos del DANE cambian de nombre cuando se publica un año nuevo. Si una descarga falla, se puede indicar la nueva dirección sin esperar una versión del paquete:

```r
spl_fuentes()
options(splcolombia.url.pib_departamento = "https://www.dane.gov.co/files/operaciones/PIB/<nuevo-archivo>.xlsx")
```

### Datos añadidos después de la fase 1

| Función | Fuente |
|---|---|
| `spl_datos_rues()` | Matrículas mercantiles activas y renovadas del RUES por cámara, CIIU y tipo (persona natural, sociedad, ESAL), asignadas al departamento de la sede de la cámara |
| `spl_datos_capital_humano()` | Saber 11 (puntaje global y matemáticas) y matrícula en educación superior (SNIES) por departamento; últimos periodos en datos.gov.co: 2022-4 y 2021-1 |

| `spl_datos_empleo()` | Ocupados 2025 por departamento y sección o división CIIU, procesados de los microdatos de la GEIH (factor de expansión departamental); incluidos en el paquete |
| `spl_datos_comercio_detalle()` | Exportaciones e importaciones 2025 por departamento y partida del Sistema Armonizado o por país, de los microdatos del DANE; incluidos en el paquete |
| `spl_ellison_glaeser()` | Índices de aglomeración de Ellison-Glaeser y Maurel-Sédillot (datos por empresa) |

Todos estos bloques entran en `spl_perfil()` y en el reporte; con el empleo, el perfil calcula LQ, SLQ e IEPT por sección. `spl_identificar()` añade los índices de Ellison-Glaeser y Maurel-Sédillot de cada sección entre los municipios. Los datos de microdatos se regeneran con `data-raw/empleo_geih.R` y `data-raw/comercio_dane.R`.

## Pendiente para próximas versiones

Esta es la versión inicial (0.5.0). Quedan fuera dos fuentes:

- **Índice Departamental de Competitividad (IDC)**: todavía no se descarga desde el paquete.
- **RNDC (Registro Nacional de Despachos de Carga)**: `spl_leer_rndc()` lee archivos locales con un formato flexible, pero falta ajustarlo con archivos reales, calcular los flujos de carga entre municipios y usarlos para validar la red de articulación potencial.

## Notas metodológicas

- La definición de los indicadores (SLQ, IEPT, Gini intra-SPL) sigue el documento `referencias/indicadores-especializacion-concentracion-spl.md`.

- La correspondencia CIIU → MIP (`ciiu_mip`) se construyó a partir de las descripciones oficiales de las 68 actividades de la MIP; conviene revisarla antes de usarla en trabajos publicados (`data-raw/ciiu_mip.R`).
- El municipio de Supersociedades es el del domicilio, no necesariamente el de la planta. Por eso `spl_identificar()` tiende a ubicar núcleos en las capitales y sus áreas metropolitanas aun en actividades rurales; sus resultados son exploratorios.
- Las distancias y vecindades se calculan en la proyección oficial Origen Nacional (EPSG:9377).
- La pobreza monetaria y el Gini solo se publican para 23 departamentos y Bogotá.
- El RUES público no trae el municipio: cada cámara se asigna al departamento de su sede (la de Bogotá incluye 59 municipios de Cundinamarca; Guainía, Vaupés y Vichada no tienen cámara propia).
- El empleo de la GEIH no es representativo cada año para Arauca, Casanare, Putumayo, San Andrés ni los departamentos de la Amazonía y la Orinoquía; `spl_datos_empleo()` los excluye salvo que se pida `incluir_parciales = TRUE`. Las celdas con menos de 30 personas encuestadas quedan marcadas.
- La matrícula en educación superior publicada en datos.gov.co llega a 2021 y Saber 11 a 2022; con `options(splcolombia.url.snies_matricula = ...)` se puede apuntar a un conjunto más reciente con las mismas columnas.

## Autor

Sadan, Universidad de Pamplona.
