d <- data.frame(
  depto = rep(c("A", "B", "C"), each = 2),
  sector = rep(c("agro", "industria"), 3),
  n = c(30, 70, 10, 90, 50, 50)
)

test_that("LQ y SLQ coinciden con el cálculo manual", {
  r <- spl_lq(d, n, sector, depto)
  agro <- r[r$sector == "agro", ]
  expect_equal(agro$lq[agro$depto == "A"], 1)
  expect_equal(agro$lq[agro$depto == "B"], (10 / 100) / (90 / 300))
  expect_equal(agro$lq[agro$depto == "C"], (50 / 100) / (90 / 300))
  expect_equal(agro$slq, (agro$lq - 1) / (agro$lq + 1))
  # Los argumentos también se aceptan como texto
  expect_equal(spl_lq(d, "n", "sector", "depto"), r)
})

test_that("el intervalo de confianza del LQ sigue a Moineddin et al.", {
  r <- spl_lq(d, n, sector, depto, ic = TRUE)
  x <- r[r$depto == "C" & r$sector == "agro", ]
  se <- sqrt(1 / 50 - 1 / 100 + 1 / 90 - 1 / 300)
  expect_equal(x$lq_inf, x$lq * exp(-qnorm(0.975) * se))
  expect_equal(x$lq_sup, x$lq * exp(qnorm(0.975) * se))
  expect_equal(x$clasificacion, "especializado")
  expect_warning(spl_lq(transform(d, n = n + 0.5), n, sector, depto, ic = TRUE), "conteos")
})

test_that("Krugman: 0 con estructura idéntica y simetría con dos territorios", {
  k <- spl_krugman(d, n, sector, depto, referencia = "total")
  expect_equal(k$krugman[k$depto == "A"], 0)
  k2 <- spl_krugman(d[d$depto != "C", ], n, sector, depto)
  expect_equal(k2$krugman[1], k2$krugman[2])
  expect_equal(k2$krugman[1], abs(0.3 - 0.1) + abs(0.7 - 0.9))
})

test_that("HHI y su versión normalizada", {
  m <- data.frame(depto = rep(c("A", "B"), each = 3), mpio = paste0("m", 1:6),
                  va = c(80, 10, 10, 30, 30, 40))
  h <- spl_hhi(m, va, mpio, por = depto)
  expect_equal(h$hhi, c(0.66, 0.34))
  expect_equal(h$hhi_norm[1], (0.66 - 1 / 3) / (1 - 1 / 3))
  expect_equal(h$part_max, c(0.8, 0.4))
  expect_equal(nrow(spl_hhi(m, va, mpio)), 1)
})

test_that("VCR es el LQ de las exportaciones", {
  x <- data.frame(depto = rep(c("A", "B"), each = 2),
                  producto = rep(c("cafe", "flores"), 2), fob = c(90, 10, 20, 80))
  v <- spl_vcr(x, fob, producto, depto)
  expect_equal(v$vcr[v$depto == "A" & v$producto == "cafe"], 0.9 / (110 / 200))
  expect_true(v$ventaja[v$depto == "A" & v$producto == "cafe"])
})

test_that("ranking por sector", {
  r <- spl_ranking(spl_lq(d, n, sector, depto), lq, depto, sector = sector)
  expect_equal(r$posicion[r$depto == "C" & r$sector == "agro"], 1)
  expect_equal(unique(r$n), 3)
  expect_equal(nrow(spl_ranking(d, n, depto, destacar = "B")), 2)
})
