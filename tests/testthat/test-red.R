# Pruebas que descargan datos reales. Se ejecutan solo si se define la
# variable de entorno SPL_PRUEBAS_RED=true.
skip_red <- function() {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("SPL_PRUEBAS_RED"), "true"), "Pruebas de red desactivadas")
}

test_that("PIB departamental: 33 departamentos y el PIB cuadra", {
  skip_red()
  p <- spl_datos_pib()
  expect_equal(length(unique(p$cod_depto)), 33)
  a <- p[p$cod_depto == "08", ]
  suma <- sum(a$valor[!a$cod_actividad %in% c("VA", "IMP", "PIB")])
  expect_equal(suma, a$valor[a$cod_actividad == "VA"], tolerance = 1e-6)
})

test_that("VAM municipal cubre todos los municipios", {
  skip_red()
  v <- spl_datos_vam()
  expect_gte(nrow(v), 1100)
  expect_false(anyNA(v$mpio))
})

test_that("MIP: el consumo intermedio cuadra con el total publicado", {
  skip_red()
  m <- spl_datos_mip("total")
  expect_equal(dim(m$Z), c(68L, 68L))
  expect_equal(unname(rowSums(m$Z)), m$demanda_final$total_consumo_intermedio, tolerance = 1e-6)
})

test_that("indicadores sociales y comercio por departamento", {
  skip_red()
  s <- spl_datos_social()
  expect_equal(nrow(s), 33)
  x <- spl_datos_comercio("x")
  expect_equal(length(unique(x$cod_depto)), 33)
})

test_that("el perfil departamental se arma y se imprime", {
  skip_red()
  p <- spl_perfil("Atlántico", empresas = FALSE)
  expect_s3_class(p, "spl_perfil")
  expect_equal(nrow(p$pib), 12)
  expect_length(p$errores, 0)
  expect_message(print(p), "Atl")
  expect_s3_class(spl_grafico_estructura(p), "ggplot")
})

test_that("base municipal e identificación de SPL", {
  skip_red()
  skip_if_not_installed("spdep")
  m <- spl_municipios("Santander", anio_empresas = 2024)
  expect_s3_class(m, "sf")
  expect_equal(nrow(m), 87)
  expect_true(all(c("va_pc", "n_empresas", "empresas_10mil", "densidad") %in% names(m)))
  expect_gt(sum(m$n_empresas), 900)
  r <- spl_moran(m, va_pc, nsim = 199)
  expect_true(r$p_permutacion < 0.05)
  id <- spl_identificar("Santander", municipios = m, anio_empresas = 2024, nsim = 199)
  expect_s3_class(id, "spl_identificacion")
  expect_true(all(c("tipo", "nucleos", "lq") %in% names(id$resumen)))
  expect_s3_class(spl_mapa_identificacion(id, id$resumen$seccion[1]), "ggplot")
})

test_that("RUES por departamento", {
  skip_red()
  r <- spl_datos_rues()
  expect_gt(sum(r$matriculas), 1e6)
  expect_true(all(c("Persona natural", "Sociedad") %in% r$tipo))
  expect_gte(length(unique(r$cod_depto)), 29)
})

test_that("capital humano por departamento", {
  skip_red()
  ch <- spl_datos_capital_humano()
  expect_equal(nrow(ch), 33)
  expect_true(all(ch$saber11_global > 150 & ch$saber11_global < 400, na.rm = TRUE))
  expect_gt(sum(ch$matriculados, na.rm = TRUE), 1e6)
})

test_that("MIP regional, red y mapa", {
  skip_red()
  r <- spl_mip_regional("Caldas", anio_empresas = 2024)
  expect_s3_class(r, "spl_mip_regional")
  expect_equal(dim(r$A), c(68, 68))
  expect_true(all(r$encadenamientos$retencion <= 1 + 1e-8, na.rm = TRUE))
  p <- r$produccion
  expect_equal(sum(p$va_regional) / sum(p$va_nacional), 0.017, tolerance = 0.3)
  red <- spl_red_actividades(r)
  expect_gt(nrow(red$enlaces), 10)
  expect_s3_class(spl_grafico_red(red), "ggplot")
  v <- spl_red_empresas(r, anio_empresas = 2024)
  expect_true(all(c("mpio_de", "mpio_a", "vinculos") %in% names(v)))
  expect_s3_class(spl_mapa_red(v), "ggplot")
})

test_that("participación importada actualizada con la MUPNI", {
  skip_red()
  pm <- spl_participacion_importada()
  expect_equal(nrow(pm), 68)
  expect_true(all(pm$importado_actualizado >= 0 & pm$importado_actualizado <= 0.95))
  r <- spl_mip_regional("Caldas", importaciones = "mupni", anio_empresas = 2024)
  expect_equal(r$importaciones, "mupni")
  expect_true(all(is.finite(r$L)))
})
