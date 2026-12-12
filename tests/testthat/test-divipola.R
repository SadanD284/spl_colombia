test_that("la DIVIPOLA tiene 33 departamentos y códigos bien formados", {
  d <- spl_divipola("depto")
  expect_equal(nrow(d), 33)
  expect_true(all(grepl("^[0-9]{2}$", d$cod_depto)))
  m <- spl_divipola("mpio")
  expect_gte(nrow(m), 1100)
  expect_true(all(grepl("^[0-9]{5}$", m$cod_mpio)))
  expect_true(all(substr(m$cod_mpio, 1, 2) == m$cod_depto))
  expect_equal(nrow(spl_divipola("mpio", depto = "Atlántico")), 23)
})

test_that("spl_codigo_depto reconoce nombres, alias y códigos", {
  expect_equal(spl_codigo_depto(c("Atlántico", "ATLANTICO", "8", "08")), rep("08", 4))
  expect_equal(spl_codigo_depto("Bogotá D.C."), "11")
  expect_equal(spl_codigo_depto("Valle"), "76")
  expect_equal(spl_codigo_depto("San Andrés, Providencia y Santa Catalina (Archipiélago)"), "88")
  expect_error(spl_codigo_depto("Narnia"))
  expect_true(is.na(spl_codigo_depto("Narnia", error = FALSE)))
})
