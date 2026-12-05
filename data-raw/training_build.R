# Build the Gulf of Thailand training system: a simplified version of got_system_draft()
# for teaching (6 stocks, 5 metiers, 3 fleet segments, fleet units in vessels).
#
# Each stock is there to teach one principle:
#   Shrimps (fast, valuable; trawl and small-scale)     the profit driver
#   Indo-Pacific mackerel (purse seine)                  a single-fleet target, seasonal closure
#   Anchovies (light-luring purse seine)                 optimising for one stock
#   Squids (fast; all three fleets)                      a shared resource
#   Threadfin breams (demersal; trawl)                   ordinary trawl by-catch
#   Sharks (slow; by-catch of trawl and small-scale)     the choke stock
#
# Stock data (r, K, 2024 depletion) come from mmsyapp (GOT_full.csv), as in the full
# draft; anchovy r and K are indicative. Prices are relative and indicative.
# Fleet units are indicative round numbers: they set the scale of days, and the
# calibration (daily costs to the day shares, catchability to the 2024 depletions)
# makes the status quo consistent with them.
#
# Landing sites (optional, training_system(sites = TRUE)): three sites of the types used
# in the casimir catch-survey trainer (Harbour, Beach, Jetty) on the coast (x = 0), with
# grounds at increasing distance offshore. They are not part of the calibration:
# switching them on is an exercise (same fleet, limited range: effort concentrates near
# the ports).

library(mmsyFM)
out <- "inst/extdata"
got <- read.csv(file.path(out, "got_species.csv"))

codes <- c("SHR", "IMK", "ANC", "SQD", "TBR", "SHK")
sp <- got[match(codes, got$code), c("species", "code", "group", "r", "K", "price", "dep_2024")]
sp$season_amp <- 0; sp$season_peak <- 1; sp$F_cap <- 1.95
target <- setNames(pmin(pmax(2 * sp$dep_2024, 0.05), 1.5), sp$code)   # B/Bmsy in 2024
target["ANC"] <- NA                                                   # no assessment: free

met <- data.frame(
  metier = c("SSF_coastal", "TR_inner", "TR_outer", "PS_mackerel", "PS_anchovy"),
  tactic = c("Small-scale gillnet, trap and jig (coastal)", "Trawl inner shelf (15-40 m)",
             "Trawl outer shelf (40-80 m)", "Mackerel purse seine", "Light-luring anchovy purse seine"),
  ground = c("coastal", "inner shelf", "outer shelf", "offshore", "offshore"),
  x = c(5, 25, 65, 45, 35), y = c(NA, NA, NA, 25, 75))   # km offshore (x); NA y = a band along the coast

# expert overlap: main fishery 1, secondary 0.5, by-catch 0.2; scaled by r below
ov <- rbind(
  SSF_coastal = c(SHR = 1,   IMK = 0.5, ANC = 0,   SQD = 1,   TBR = 0.2, SHK = 0.2),
  TR_inner    = c(SHR = 1,   IMK = 0,   ANC = 0,   SQD = 0.5, TBR = 1,   SHK = 0.5),
  TR_outer    = c(SHR = 0.2, IMK = 0,   ANC = 0,   SQD = 0.5, TBR = 1,   SHK = 1),
  PS_mackerel = c(SHR = 0,   IMK = 1,   ANC = 0.2, SQD = 0,   TBR = 0,   SHK = 0.2),
  PS_anchovy  = c(SHR = 0,   IMK = 0.2, ANC = 1,   SQD = 1,   TBR = 0,   SHK = 0))
Q <- sweep(ov, 2, sp$r, "*") * 2e-5
colnames(Q) <- sp$species

seg <- data.frame(
  segment = c("trawl", "purse_seine", "small_scale"),
  share_target = c(0.12, 0.06, 0.82), loyalty = 1,
  efficiency = c(1, 1, 0.075), cost_multiplier = c(1, 1, 0.075), vessel_cv = 0.25,
  vessels = c(300, 80, 3000), days_per_vessel = c(200, 180, 150), days_per_trip = c(3, 1, 1),
  range = c(50, 150, 15), travel_cost = 0,
  home = c("TR_inner;TR_outer", "PS_mackerel;PS_anchovy", "SSF_coastal"))
seg$capacity <- seg$vessels * seg$days_per_vessel

sys <- ms_system(sp, met, data.frame(metier = rownames(Q), Q, check.names = FALSE), seg)
cap <- sys$capacity

# 1. daily costs: active days 12/6/82% and a median status of 0.3 Bmsy (a start for step 2)
sys <- ms_tune(sys, status = c(median = 0.3), cap = cap, gamma = 1.5, verbose = TRUE)
# 2. catchability: the 2024 depletions (day shares kept by re-tuning the costs)
sys <- ms_condition(sys, target, on = "B", cap = cap, gamma = 1.5, verbose = TRUE)
print(attr(sys, "conditioning"))
sq <- attr(sys, "status_quo")
print(round(sq$E_seg / sum(sq$E_seg), 3))
print(ms_fleet_units(sys, sq))

write_ms_system(sys, out, "training")
# keep the fleet units, range and the landing sites in separate files (sites optional)
sg <- read.csv(file.path(out, "training_segments.csv"), check.names = FALSE)
sg$days_per_trip <- seg$days_per_trip; sg$range <- seg$range
write.csv(sg, file.path(out, "training_segments.csv"), row.names = FALSE)
mt <- read.csv(file.path(out, "training_metiers.csv")); mt$x <- met$x; mt$y <- met$y
write.csv(mt, file.path(out, "training_metiers.csv"), row.names = FALSE)
sites <- data.frame(site = c("Harbour", "Beach", "Jetty"), type = c("Harbour", "Beach", "Jetty"),
                    x = 0, y = c(50, 15, 85),
                    trawl = c(240, 0, 60), purse_seine = c(60, 0, 20), small_scale = c(600, 1800, 600))
write.csv(sites, file.path(out, "training_sites_optional.csv"), row.names = FALSE)
