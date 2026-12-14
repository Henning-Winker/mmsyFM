# Build the coral-reef training system (reef_system()): a small-scale multi-gear reef
# fishery with the four species and three gears of the FLOSS reef example, on the same
# seabed, stocks, landing sites and ranges as the cpueTargeting reef logbook
# (cpueTargeting::reef_logbook_settings()).
#
#   Whitespotted rabbitfish (Siganus sutor)        fast; lagoon and seagrass; traps
#   Mahsena emperor (Lethrinus mahsena)            broadest habitat; all gears
#   Two-spot red snapper (Lutjanus bohar)          slope and banks; hook and line
#   Blacktip reef shark (Carcharhinus melanopterus) very slow; gillnet and line by-catch
#
# Gear metiers: gear (trap, hook and line, gillnet) x depth ground (lagoon < 10 m, reef
# 10-40 m, slope and banks > 40 m), kept where the gear makes >= 2% of its trips in the
# logbook's last five years. Each fleet segment is one gear (loyalty 1: a canoe does not
# switch gear) and chooses among its gear's grounds by profit and reach.
#
# Landing sites and range: the eight sites of the logbook, with the vessels of each segment
# based there (a frame survey of the logbook's active vessels). Trap canoes (8 km) and
# hook-and-line canoes (16 km) fish in front of their home site; gillnetters range widest
# (30 km). In the logbook gillnetters are also the least loyal to their landing site (60% of
# trips from the home site); mmsyFM has every vessel at its home site, so this enters only
# through the wider range.
#
# Steps:
#   1. simulate the reef logbook (1969-2025) with catchability tuned to the depletion targets
#      (cpueTargeting::tune_logbook_q());
#   2. catchability shape from the seabed: ms_landscape() with the logbook's carrying
#      capacities (distribution) and the FLOSS relative catchability by gear (selectivity);
#   3. ms_system() with sites and ranges; ms_tune() to the logbook's 2021-2025 shares of days;
#      ms_condition() to the logbook's 2021-2025 B/Bmsy.
#
# Needs cpueTargeting (branch reef-gears or later).

library(mmsyFM)
library(cpueTargeting)
out <- "inst/extdata"

# 1. spatial OM ----------------------------------------------------------------------------
# Catchability of the logbook is tuned to B/B0 2016-2025 of 0.35, 0.30, 0.40 and 0.25
# (rabbitfish, emperor, snapper, shark; the reef_logbook_settings() defaults): indicative
# values in the spirit of the FLOSS reef reference scenario (rabbitfish B/Bmsy about 0.7).
# To use other targets (e.g. FLOSS truth), retune first:
#   tu <- tune_logbook_q(reef_logbook_settings(q_species = NULL), target_b0, years = 2016:2025)
#   sim <- simulate_logbook(tu$settings, seed = 1, plots = FALSE)
sim <- simulate_logbook(reef_logbook_settings(), seed = 1, plots = FALSE)
inp <- reef_mmsy_inputs(sim, final = 5)

# 2. catchability from the seabed --------------------------------------------------------------
codes <- c("RBF", "EMP", "SNP", "BRS")
names(codes) <- inp$status$species
met <- inp$metiers
Q <- ms_landscape(inp$cells, data.frame(species = inp$status$species), met[c("metier", "depth_min", "depth_max")],
                  inp$selectivity, q0 = 1e-3, distribution = inp$distribution)

# 3. system -------------------------------------------------------------------------------------
sp <- data.frame(species = inp$status$species, code = codes, group = c("reef fish", "reef fish", "reef fish", "shark"),
                 r = inp$status$r, K = inp$status$K, price = inp$status$price,
                 season_amp = 0, season_peak = 1, F_cap = 1.95)
gear_lab <- c(Trap = "Trap", Line = "Hook and line", Gillnet = "Gillnet")
ground_lab <- c(lagoon = "lagoon and seagrass (< 10 m)", reef = "reef and reef edge (10-40 m)",
                slope = "reef slope and banks (> 40 m)")
mt <- data.frame(metier = met$metier, tactic = gear_lab[met$gear], ground = ground_lab[met$ground],
                 x = round(met$x, 1), y = NA)
fl <- inp$fleet
seg <- data.frame(segment = fl$segment, share_target = round(fl$days / sum(fl$days), 3), loyalty = 1,
                  efficiency = 1, cost_multiplier = 1, vessel_cv = 0.25,
                  vessels = fl$vessels, days_per_vessel = round(1.25 * fl$days / fl$vessels),
                  days_per_trip = 1, range = fl$range_km, travel_cost = 0, home = fl$home)
seg$capacity <- seg$vessels * seg$days_per_vessel
sites <- inp$sites

sys <- ms_system(sp, mt, data.frame(metier = rownames(Q), Q, check.names = FALSE), seg, sites = sites)
cap <- sys$capacity
target <- setNames(pmin(pmax(2 * inp$status$dep, 0.05), 1.5), codes)   # B/Bmsy 2021-2025
sys <- ms_tune(sys, status = c(median = median(target)), cap = cap, gamma = 1.5, verbose = TRUE)
sys <- ms_condition(sys, target, on = "B", cap = cap, gamma = 1.5, verbose = TRUE)
print(attr(sys, "conditioning"))
sq <- attr(sys, "status_quo")
print(round(sq$E_seg / sum(sq$E_seg), 3))
print(ms_frame(sys, sq))
write_ms_system(sys, out, "reef")
