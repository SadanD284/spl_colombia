A <- matrix(c(0.1, 0.2, 0.05,
              0.3, 0.1, 0.10,
              0.0, 0.2, 0.20), 3, byrow = TRUE, dimnames = list(c("a", "b", "c"), c("a", "b", "c")))

test_that("LQ simple: filas con LQ >= 1 no se tocan", {
  r <- splcolombia:::regionalizar(A, c(2, 0.5, 1), 0.05, "lq_simple")$A
  expect_equal(r["a", ], A["a", ])
  expect_equal(r["b", ], A["b", ] * 0.5)
  expect_equal(r["c", ], A["c", ])
})

test_that("CILQ usa LQ_i / LQ_j fuera de la diagonal y LQ_i en ella", {
  lq <- c(2, 0.5, 1)
  r <- splcolombia:::regionalizar(A, lq, 0.05, "cilq")$A
  expect_equal(r["b", "a"], A["b", "a"] * 0.25)
  expect_equal(r["a", "b"], A["a", "b"])            # 4 -> se acota en 1
  expect_equal(r["b", "b"], A["b", "b"] * 0.5)
})

test_that("FLQ aplica lambda y nunca supera los coeficientes nacionales", {
  lq <- c(2, 0.5, 1)
  reg <- splcolombia:::regionalizar(A, lq, 0.05, "flq", delta = 0.3)
  expect_equal(reg$lambda, log2(1.05)^0.3)
  expect_true(all(reg$A <= A + 1e-12))
  expect_equal(reg$A["b", "a"], A["b", "a"] * reg$lambda * 0.25)
  # Región más grande -> lambda mayor -> coeficientes mayores o iguales
  grande <- splcolombia:::regionalizar(A, lq, 0.4, "flq")$A
  expect_true(all(grande >= reg$A - 1e-12))
  # delta = 0 equivale al CILQ
  expect_equal(splcolombia:::regionalizar(A, lq, 0.05, "flq", delta = 0)$A,
               splcolombia:::regionalizar(A, lq, 0.05, "cilq")$A)
})

test_that("actividades ausentes (LQ 0) no compran ni venden en la región", {
  r <- splcolombia:::regionalizar(A, c(1, 0, 1), 0.1, "flq")$A
  expect_true(all(r["b", ] == 0))
  expect_true(all(r[, "b"] == 0))
})

test_that("encadenamientos de Rasmussen-Hirschman", {
  L <- splcolombia:::leontief(A)
  expect_equal(L %*% (diag(3) - A), diag(3), ignore_attr = TRUE, tolerance = 1e-10)
  e <- splcolombia:::encadenamientos_interno(L, rownames(A), c("A", "B", "C"))
  expect_equal(mean(e$encadenamiento_atras), 1)
  expect_equal(mean(e$encadenamiento_adelante), 1)
  expect_equal(e$multiplicador, unname(colSums(L)))
  expect_true(all(e$tipo %in% c("Clave", "Impulsor", "Base", "Independiente")))
})

test_that("la correspondencia MIP -> CPC cubre las 68 actividades", {
  cc <- splcolombia:::.mip_cpc
  expect_setequal(names(cc), splcolombia::mip_actividades$cod_mip68)
  expect_true(all(nchar(unlist(cc)) >= 2))
})

test_that("cada actividad de la MIP recibe su agrupación del PIB departamental", {
  codigos <- c("A", "B", "C", "D+E", "F", "G+H+I", "J", "K", "L", "M+N", "O+P+Q", "R+S+T")
  expect_equal(grupo_a_pib(c("D+E", "G", "C", NA, "X"), codigos),
               c("D+E", "G+H+I", "C", NA, NA))
  grupos <- unique(splcolombia::ciiu_mip$cod_pib12)
  expect_false(anyNA(grupo_a_pib(grupos, codigos)))
})
