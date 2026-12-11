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
