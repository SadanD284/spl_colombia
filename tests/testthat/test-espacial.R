skip_if_not_installed("sf")
skip_if_not_installed("spdep")

malla <- function(n = 6) {
  g <- sf::st_make_grid(sf::st_bbox(c(xmin = -74, ymin = 6, xmax = -73.4, ymax = 6.6), crs = 4326),
                        n = c(n, n))
  x <- sf::st_sf(cod_mpio = sprintf("%05d", seq_along(g)), mpio = paste("M", seq_along(g)),
                 geometry = g)
  cen <- sf::st_coordinates(sf::st_centroid(sf::st_geometry(x)))
  # Valores altos en la esquina noreste, bajos en la suroeste
  x$v <- cen[, 1] + cen[, 2] + c(0.01, -0.01)[(seq_len(nrow(x)) %% 2) + 1]
  x$casos <- rep(c(0, 2, 5, 1), length.out = nrow(x))
  x$pob <- rep(c(1000, 5000, 20000), length.out = nrow(x))
  x
}

test_that("spl_pesos arma vecindades reina, torre, knn y distancia", {
  x <- malla()
  wr <- spl_pesos(x, "reina")
  wt <- spl_pesos(x, "torre")
  expect_s3_class(wr, "listw")
  expect_equal(spdep::card(wr$neighbours)[1], 3)   # esquina: 3 vecinos reina
  expect_equal(spdep::card(wt$neighbours)[1], 2)   # esquina: 2 vecinos torre
  wk <- spl_pesos(x, "knn", k = 4)
  expect_true(all(spdep::card(wk$neighbours) == 4))
  expect_message(wd <- spl_pesos(x, "distancia"), "Distancia")
  expect_true(all(spdep::card(wd$neighbours) > 0))
  expect_equal(attr(wr, "tipo"), "reina")
})

test_that("un municipio aislado se une a su vecino más cercano", {
  x <- malla()
  isla <- sf::st_sf(cod_mpio = "99999", mpio = "Isla", v = 1, casos = 0, pob = 100,
                    geometry = sf::st_sfc(sf::st_polygon(list(rbind(
                      c(-72.9, 6), c(-72.8, 6), c(-72.8, 6.1), c(-72.9, 6.1), c(-72.9, 6)))), crs = 4326))
  x <- rbind(x, isla)
  expect_warning(w <- spl_pesos(x, "reina"), "sin vecinos")
  expect_true(all(spdep::card(w$neighbours) > 0))
  expect_equal(attr(w, "islas"), "99999")
})

test_that("Moran global detecta agrupamiento y LISA/Gi* clasifican", {
  set.seed(123)
  x <- malla()
  r <- suppressWarnings(spl_moran(x, "v", nsim = 199))
  expect_true(r$moran_i > 0.5)
  expect_true(r$p_permutacion < 0.05)
  expect_match(r$lectura, "Agrupamiento")
  l <- suppressWarnings(spl_lisa(x, v, nsim = 199))
  expect_s3_class(l$lisa_cluster, "factor")
  expect_true(any(l$lisa_cluster == "Alto-Alto"))
  expect_true(any(l$lisa_cluster == "Bajo-Bajo"))
  g <- suppressWarnings(spl_gi(x, v, nsim = 199))
  expect_true(any(g$gi_clase == "Punto caliente"))
  expect_true(all(g$gi_z[g$gi_clase == "Punto caliente"] > 0))
  expect_equal(attr(g, "gi")$variable, "v")
  bi <- suppressWarnings(spl_moran_bi(x, v, v, nsim = 199))
  expect_true(bi$moran_bv > 0.5)
  expect_s3_class(spl_mapa_clusters(l), "ggplot")
  expect_s3_class(spl_mapa_clusters(g), "ggplot")
  expect_s3_class(spl_mapa_mpio(x, v), "ggplot")
})

test_that("pocos municipios: aviso con menos de 30, error con menos de 8", {
  expect_error(spl_moran(malla(2), v), "no tiene sentido")
  x <- malla(5)
  expect_warning(spl_moran(x, v, nsim = 99), "poco estables")
})

test_that("las filas sin dato se excluyen y quedan con NA", {
  x <- malla()
  x$v[3] <- NA
  l <- suppressWarnings(suppressMessages(spl_lisa(x, v, nsim = 99)))
  expect_true(is.na(l$lisa_cluster[3]))
  expect_false(anyNA(l$lisa_cluster[-3]))
})

test_that("tasas suavizadas por Bayes empírico", {
  x <- malla()
  t <- spl_tasa_suavizada(x, casos, pob)
  expect_equal(t$tasa_cruda, x$casos / x$pob * 1e4)
  # El suavizado acerca las tasas extremas a la media
  expect_lt(stats::var(t$tasa_suavizada), stats::var(t$tasa_cruda))
  t2 <- spl_tasa_suavizada(x, casos, pob, metodo = "local", nombre = "loc")
  expect_true(all(c("loc_cruda", "loc_suavizada") %in% names(t2)))
})
