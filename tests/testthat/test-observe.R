test_that("ms_history follows the effort history and ms_observe returns MS-JABBA3 data", {
  skip_on_cran()
  sys <- training_system()
  E <- matrix(c(1000, 200, 5000), 30, 3, byrow = TRUE) * seq(0.2, 1, length.out = 30)
  h <- ms_history(sys, years = 1995:2024, effort = E, nsim = 2, proc_sd = rep(0, 6), effort_cv = 0)
  expect_s3_class(h, "ms_history")
  expect_equal(unname(h$E_seg[, 1, ]), unname(E), tolerance = 1e-8)        # effort follows the history
  d <- ms_observe(h, index = c("SHR", "SQD"), index_type = c("survey", "cpue"), index_years = 2010:2024,
                  effort_fleets = "trawl", unsorted = list(mixed = list(fleet = "small_scale", species = c("TBR", "SHK"))))
  expect_named(d$catch, c("year", "fleet", "species", "catch", "catch_true", "se"))
  expect_named(d$effort, c("year", "fleet", "effort", "effort_true"))
  expect_true(all(d$effort$fleet == "trawl"))
  expect_equal(sort(unique(d$indices$species)), c("SHR", "SQD"))
  expect_true(all(d$indices$year >= 2010))
  expect_equal(d$groups$mixed, c("TBR", "SHK"))
  expect_false(any(d$catch$fleet == "small_scale" & d$catch$species %in% c("TBR", "SHK")))
  # fleet catches add up to the stock catch, and the truth has B/Bmsy and H/Hmsy
  tot <- stats::aggregate(catch ~ species + year, d$truth_fleet, sum)
  C <- h$C[, 1, ]; colnames(C) <- sys$code
  expect_equal(tot$catch[tot$species == "SHR"], unname(C[, "SHR"]), tolerance = 1e-8)
  expect_setequal(unique(d$truth$qname), c("B/Bmsy", "H/Hmsy"))
  # creep raises effective effort, not the reported days
  hc <- ms_history(sys, years = 1995:2024, effort = E, creep = 0.02, proc_sd = rep(0, 6), effort_cv = 0)
  expect_equal(unname(hc$effort), unname(E))
  expect_gt(sum(hc$C), sum(ms_history(sys, years = 1995:2024, effort = E, proc_sd = rep(0, 6), effort_cv = 0)$C))
  dm <- ms_observe(h, fleets = "metier")
  expect_true(all(dm$catch$fleet %in% sys$metiers$name))
})
