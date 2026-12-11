test_that("homologa el formato de Supersociedades", {
  x <- c("CUCUTA-NORTE DE SANTANDER", "BOGOTA D.C.-BOGOTA D.C.",
         "FLORIDABLANCA-SANTANDER", "CARTAGENA-BOLIVAR", "SAN ANDRES-SAN ANDRES ISLAS")
  expect_equal(spl_homologar_mpio(x), c("54001", "11001", "68276", "13001", "88001"))
})

test_that("usa el departamento para nombres repetidos", {
  expect_warning(r <- spl_homologar_mpio("La Unión"), "varios departamentos")
  expect_true(is.na(r))
  expect_equal(spl_homologar_mpio("La Unión", depto = "Nariño"), "52399")
})

test_that("corrige errores de digitación dentro del departamento", {
  r <- spl_homologar_mpio("Puerto Colonbia", depto = "Atlántico", detalle = TRUE)
  expect_equal(r$cod_mpio, "08573")
  expect_equal(r$metodo, "aproximado")
  expect_true(is.na(spl_homologar_mpio("Puerto Colonbia", depto = "08", max_distancia = 0)))
})
