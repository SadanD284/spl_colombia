test_that("cada cámara de comercio tiene un departamento válido", {
  cam <- splcolombia:::.camaras
  expect_equal(anyDuplicated(cam$codigo_camara), 0)
  expect_equal(nrow(cam), 58)
  expect_true(all(cam$cod_depto %in% splcolombia::divipola$cod_depto))
})
