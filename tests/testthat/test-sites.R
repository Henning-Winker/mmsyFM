atl_tables <- function() {
  rd <- function(x) utils::read.csv(system.file("extdata", paste0("atlantic_", x, ".csv"), package = "mmsyFM"),
                                    check.names = FALSE)
  list(sp = rd("species"), mt = rd("metiers"), q = rd("catchability"), sg = rd("segments"))
}

test_that("fleet units set the capacity and convert days", {
  t <- atl_tables(); sg <- t$sg
  sg$vessels <- c(50, 20, 100); sg$days_per_vessel <- 200; sg$days_per_trip <- c(2, 1, 1)
  sys <- ms_system(t$sp, t$mt, t$q, sg)
  expect_equal(unname(sys$capacity), c(10000, 4000, 20000))
  fu <- ms_fleet_units(sys, c(demersal = 5000, pelagic = 1000, mixed = 2000))
  expect_equal(fu$trips, c(2500, 1000, 2000))
  expect_equal(fu$vessels_active, c(25, 5, 10))
  expect_equal(fu$fleet_used, c(0.5, 0.25, 0.1))
})

test_that("sites with infinite range reproduce the model without sites", {
  t <- atl_tables(); mt <- t$mt
  mt$x <- c(0, 0, 5, 40, 40, 45); mt$y <- 0
  sites <- data.frame(site = c("A", "B"), type = c("Harbour", "Beach"), x = 0, y = c(0, 10))
  s0 <- ms_system(t$sp, t$mt, t$q, t$sg)
  s1 <- ms_system(t$sp, mt, t$q, t$sg, sites = sites)
  a <- ms_status_quo(s0, capacity = rep(1000, 3), gamma = 1.5, years = 100)
  b <- ms_status_quo(s1, capacity = rep(1000, 3), gamma = 1.5, years = 100)
  expect_equal(a$B, b$B, tolerance = 1e-10)
})

test_that("a short range keeps vessels off distant grounds, and travel cost lowers profit", {
  t <- atl_tables(); mt <- t$mt; sg <- t$sg
  mt$x <- c(0, 0, 5, 40, 40, 45); mt$y <- 0
  sites <- data.frame(site = "A", x = 0, y = 0)
  sg$range <- c(Inf, Inf, 10)                      # mixed small boats: 10 km
  sys <- ms_system(t$sp, mt, t$q, sg, sites = sites, range_shape = "hard")
  x <- ms_simulate(sys, matrix(1000, 1, 3), 60, capacity = matrix(1000, 1, 3), gamma = 1.5, avg_years = 10)
  Eg <- apply(x$E_seg_metier[, 1, , , drop = FALSE], c(3, 4), mean)
  expect_equal(sum(Eg[3, 4:6]), 0)                 # deep grounds (40-45 km) out of reach
  expect_gt(sum(Eg[3, 1:3]), 0)
  expect_error(ms_system(t$sp, mt, t$q, transform(sg, range = c(Inf, 1, Inf)), sites = sites, range_shape = "hard"),
               "cannot reach")
  sg2 <- sg; sg2$travel_cost <- c(5, 5, 5)
  sys2 <- ms_system(t$sp, mt, t$q, sg2, sites = sites, range_shape = "hard")
  y <- ms_simulate(sys2, matrix(1000, 1, 3), 60, capacity = matrix(1000, 1, 3), gamma = 1.5, avg_years = 10)
  expect_lt(mean(y$profit), mean(x$profit))
})

test_that("site_mix spreads vessels over sites by type, and ms_frame reports them", {
  t <- atl_tables(); mt <- t$mt; sg <- t$sg
  mt$x <- c(0, 0, 5, 40, 40, 45); mt$y <- 0
  sg$vessels <- c(50, 20, 100); sg$days_per_vessel <- 200
  sites <- data.frame(site = c("H", "B1", "B2"), type = c("Harbour", "Beach", "Beach"), x = 0, y = c(0, 5, 10))
  mix <- cbind(demersal = c(Harbour = 1, Beach = 0), pelagic = c(1, 0), mixed = c(1, 1))
  sys <- ms_system(t$sp, mt, t$q, sg, sites = sites, site_mix = mix)
  expect_equal(unname(sys$site_share["mixed", ]), rep(1 / 3, 3))
  expect_equal(unname(sys$site_share["demersal", ]), c(1, 0, 0))
  f <- ms_frame(sys, c(demersal = 2000, pelagic = 400, mixed = 3000))
  expect_equal(sum(f$vessels[f$segment == "mixed"]), 100, tolerance = 0.01)
  expect_equal(sum(f$days[f$segment == "mixed"]), 3000)
  d <- tempfile(); write_ms_system(sys, d, "x")
  sys2 <- read_ms_system(d, "x")
  expect_equal(sys2$site_share, sys$site_share)
})

test_that("training system loads with fleet units and optional sites", {
  sys <- training_system()
  expect_equal(sys$S, 6); expect_equal(sys$M, 5); expect_equal(sys$G, 3)
  expect_equal(unname(sys$capacity), c(60000, 14400, 450000))
  expect_null(sys$sites)
  s2 <- training_system(sites = TRUE)
  expect_equal(nrow(s2$sites), 3)
  expect_equal(unname(rowSums(s2$site_share)), rep(1, 3))
  skip_on_cran()
  sq <- ms_status_quo(sys, capacity = sys$capacity, gamma = 1.5, years = 300)
  tg <- 2 * utils::read.csv(system.file("extdata", "got_species.csv", package = "mmsyFM"))$dep_2024[
    match(c("SHR", "IMK", "SQD", "TBR", "SHK"), utils::read.csv(system.file("extdata", "got_species.csv", package = "mmsyFM"))$code)]
  expect_lt(max(abs(sq$BBmsy[c(1, 2, 4, 5, 6)] - pmin(tg, 1.5))), 0.03)
})
