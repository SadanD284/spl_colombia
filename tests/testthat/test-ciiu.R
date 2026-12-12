test_that("asigna clases CIIU a actividades MIP", {
  expect_equal(
    spl_ciiu_a_mip(c("G4620", "0123", "1011", "4520", "8511", "111")),
    c("070", "003", "023-024-025", "071", "100-101", "A0101")
  )
  expect_equal(spl_ciiu_a_mip(c("1082", "4711"), nivel = "pib12"), c("C", "G+H+I"))
  expect_equal(spl_ciiu_a_mip("3511", nivel = "seccion"), "D")
})

test_that("todas las actividades MIP tienen al menos una regla", {
  expect_setequal(unique(ciiu_mip$cod_mip68), mip_actividades$cod_mip68)
  expect_equal(nrow(mip_actividades), 68)
})

test_that("códigos inválidos dan NA", {
  expect_true(is.na(spl_ciiu_a_mip("9999")))
  expect_true(is.na(spl_ciiu_a_mip(NA)))
})
