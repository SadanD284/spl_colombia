test_that("lee el archivo de ejemplo del RNDC", {
  ruta <- system.file("extdata", "rndc_ejemplo.csv", package = "splcolombia")
  r <- suppressMessages(spl_leer_rndc(ruta))
  expect_equal(r$cod_mpio_origen, c("08001", "08001", "08001", "08758"))
  expect_equal(r$cod_mpio_destino, c("08758", "08433", "13001", "54001"))
  expect_equal(r$intra_depto, c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(r$valor_mercancia[1], 45e6)
  expect_s3_class(r$fecha, "Date")
})

test_that("convierte números con formato colombiano", {
  expect_equal(splcolombia:::a_numero_flexible(c("1.234.567,89", "1,234,567.89", "$ 1.000,5", "250")),
               c(1234567.89, 1234567.89, 1000.5, 250))
})
