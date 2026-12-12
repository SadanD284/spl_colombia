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
  expect_equal(agro$lq_sim, (agro$lq - 1) / (agro$lq + 1))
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

test_that("SLQ estandarizado: z de log(LQ) por sector", {
  set.seed(1)
  e <- expand.grid(depto = sprintf("%02d", 1:30), sector = c("agro", "industria"),
                   stringsAsFactors = FALSE)
  e$empleo <- rpois(nrow(e), 500)
  e$empleo[e$depto == "05" & e$sector == "industria"] <- 1500
  r <- spl_slq(e, empleo, sector, depto, minimo = 250)
  ind <- r[r$sector == "industria", ]
  z <- (log(ind$lq) - mean(log(ind$lq))) / sd(log(ind$lq))
  expect_equal(ind$slq, z)
  expect_equal(ind$depto[ind$especializado], "05")
  expect_false(any(spl_slq(e, empleo, sector, depto, minimo = 2000)$especializado))
  expect_true(all(r$p_normalidad >= 0 & r$p_normalidad <= 1))
  expect_warning(spl_slq(d, n, sector, depto), "Menos de 8")
})

test_that("IEPT usa la población como denominador", {
  m <- data.frame(mpio = rep(c("m1", "m2", "m3"), each = 2),
                  act = rep(c("calzado", "muebles"), 3),
                  ocup = c(400, 20, 30, 300, 50, 60),
                  pob = rep(c(8000, 12000, 500), each = 2),
                  estab = c(12, 1, 2, 9, 3, 4))
  r <- spl_iept(m, ocup, act, mpio, poblacion = pob, establecimientos = estab, estab_min = 5)
  x <- r[r$mpio == "m1" & r$act == "calzado", ]
  expect_equal(x$iept, (400 / 8000) / (480 / 20500))
  expect_true(x$candidato)
  # m3 no cumple la población mínima de 1.000 habitantes
  expect_false(any(r$candidato[r$mpio == "m3"]))
  m$pob[1] <- 1
  expect_error(spl_iept(m, ocup, act, mpio, poblacion = pob), "misma")
})

test_that("Gini de Brown: 0 con empresas iguales y coincide con datos agrupados", {
  g <- spl_gini(data.frame(x = c(5, 5, 5, 5)), x)
  expect_equal(g$gini, 0)
  ind <- spl_gini(data.frame(x = c(1, 1, 1, 7)), x)
  expect_equal(ind$gini, 1 - sum(rep(0.25, 4) * (c(0.1, 0.2, 0.3, 1) + c(0, 0.1, 0.2, 0.3))))
  agr <- spl_gini(data.frame(total = c(3, 7), n = c(3, 1)), total, frecuencia = n)
  expect_equal(agr$gini, ind$gini)
  expect_equal(agr$n_empresas, 4)
})

test_that("Ellison-Glaeser y Maurel-Sédillot", {
  # Sector concentrado en un territorio y sector repartido como la referencia
  emp <- data.frame(
    sector = c(rep("a", 20), rep("b", 40)),
    t = c(rep(1, 20), rep(1:4, 10)),
    e = 10
  )
  r <- spl_ellison_glaeser(emp, e, sector, t)
  expect_gt(r$gamma_eg[r$sector == "a"], 0.1)
  # Con referencia uniforme, el sector repartido por igual no se aglomera
  ru <- spl_ellison_glaeser(emp, e, sector, t, referencia = data.frame(t = 1:4, peso = 1))
  expect_lt(ru$gamma_eg[ru$sector == "b"], 0)
  # H con empresas iguales = 1/n
  expect_equal(r$H[r$sector == "a"], 1 / 20)
  # Fórmulas
  x <- tapply(emp$e, emp$t, sum) / sum(emp$e)
  s <- c(1, 0, 0, 0)
  G <- sum((s - x)^2)
  H <- 1 / 20
  expect_equal(r$gamma_eg[r$sector == "a"], (G - (1 - sum(x^2)) * H) / ((1 - sum(x^2)) * (1 - H)))
  expect_equal(r$gamma_ms[r$sector == "a"], ((sum(s^2) - sum(x^2)) / (1 - sum(x^2)) - H) / (1 - H))
  # Mínimo de empresas
  expect_equal(nrow(spl_ellison_glaeser(emp, e, sector, t, minimo = 30)), 1)
})
