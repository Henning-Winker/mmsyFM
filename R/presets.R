#' Atlantic example system
#'
#' Ten stocks (six demersal, four pelagic), six métiers (reef handline,
#' sediment longline and pelagic troll, each on a shallow and a deep ground)
#' and three segments (demersal and pelagic specialists, and a mixed
#' generalist fishing at 0.75 efficiency). The catchability matrix was
#' derived from the habitat landscape of `cpueTargeting::simulate_logbook()`
#' (seed 1). Daily costs are tuned so that the open-access equilibrium has
#' 35/35/30% of days by segment and the weakest stock at 0.4 Bmsy (see
#' [ms_tune()]).
#'
#' Dentex (narrow reef habitat, high catchability relative to its growth
#' rate) is the choke stock.
#'
#' @return An `ms_system`.
#' @export
#' @examples
#' sys <- atlantic_system()
#' sq <- ms_status_quo(sys, capacity = 1000, gamma = 1.5, years = 200)
#' round(sq$BBmsy, 2)
atlantic_system <- function() {
  read_ms_system(system.file("extdata", package = "mmsyFM"), "atlantic", effort_season_amp = 0.3)
}

#' Gulf of Thailand species groups (mmsyapp input)
#'
#' The 18 species groups of the multispecies MSY app (mmsyapp; Amoroso, Pons and Sharma) for the Gulf of
#' Thailand: K, r, 2024 depletion (`Dep_ini`, B/K), a placeholder
#' catchability `q` and a group label. This is the starting point for a
#' Gulf of Thailand system (trawl, purse seine and small-scale segments);
#' métiers and catchability are still to be defined.
#'
#' @return A data frame.
#' @export
#' @examples
#' head(got_species())
got_species <- function() {
  d <- utils::read.csv(system.file("extdata", "got_species_mmsyapp.csv", package = "mmsyFM"),
                       fileEncoding = "UTF-8-BOM", check.names = FALSE)
  d <- d[, c("Species", "K", "r", "Dep_ini", "q", "Group")]
  d$Species <- sub("_2024$", "", sub("^[0-9]+\\.\\s*", "", d$Species))
  names(d) <- c("species", "K", "r", "dep_2024", "q", "group")
  d
}

#' Gulf of Thailand system (draft)
#'
#' **Draft, indicative only.** Twenty stocks (the 18 mmsyapp groups plus
#' anchovies and sardines), ten métiers and three segments:
#' * trawl: inner (15-30 m, mud), mid (30-50 m) and outer shelf (50-80 m,
#'   sand) grounds;
#' * purse seine: mackerel/scad, and light-luring anchovy/small pelagics;
#' * small-scale: five coastal métiers (crab, shrimp, pelagic gillnet,
#'   hook and trap, cephalopod), confined to the coastal zone. Small-scale
#'   is the generalist, switching freely between its five tactics, with low
#'   efficiency (0.075 of an industrial vessel-day) and a matching low daily
#'   cost.
#'
#' Every segment has loyalty 1 (zoning): it switches only among its own
#' métiers.
#'
#' Catchability starts from an expert overlap matrix (main fishery 1,
#' by-catch 0.2, scaled by r) and was then conditioned with [ms_condition()]
#' so that each stock's status quo matches its mmsyapp 2024 depletion
#' (`dep_2024`), with B/Bmsy limited to 0.05-1.5: shrimp is set to 1.5
#' (mmsyapp: 0.97 B/K), croakers end at 0.07 (target 0.12, at the F cap),
#' anchovies and sardines are free (about 0.75 Bmsy). Daily costs keep the
#' days at 12/6/82% (trawl / purse seine / small-scale; capacity 450 / 225 /
#' 3000 days, `gamma = 1.5`). The median status is 0.46 Bmsy. All stocks
#' have `F_cap = 1.95` (a floor at 0.05 Bmsy) and simulations start from the
#' conditioned depletions (`dep_init`). Squid is shared by small-scale, trawl
#' and the light-luring seine, and scads by both seines and trawl. Prices are
#' relative and indicative.
#'
#' @return An `ms_system`.
#' @export
#' @examples
#' sys <- got_system_draft()
#' sys
#' \donttest{
#' sq <- ms_status_quo(sys, capacity = c(450, 225, 3000), gamma = 1.5, years = 300)
#' round(sort(sq$BBmsy), 2)
#' }
got_system_draft <- function() {
  read_ms_system(system.file("extdata", package = "mmsyFM"), "got")
}

#' Adriatic Sea demersal fisheries system (draft)
#'
#' **Draft, indicative only.** The demersal fisheries of the Adriatic Sea
#' (GFCM geographical subareas 17 and 18) under the multiannual management
#' plan (Recommendation GFCM/43/2019/5):
#'
#' * ten stocks: European hake, red mullet, common sole, deep-water rose
#'   shrimp (Adriatic part of GSAs 17-20) and Norway lobster in four
#'   functional units (17C Pomo, 17NW, 17NE, 18), the key stocks of the
#'   plan (`plan = 1`; the Norway lobster units share the management unit
#'   `NEP`), plus spottail mantis shrimp and common cuttlefish (assessed, not
#'   in the plan);
#' * five areas: western (Italian) and eastern (Croatian) GSA 17, the
#'   Jabuka/Pomo Pits, the GSA 18 shelf and the upper slope of the South
#'   Adriatic Pit;
#' * twelve metiers in five segments: bottom otter trawl (five grounds),
#'   beam trawl "rapido" for sole, gillnets/trammel nets/pots/creels, and
#'   bottom longlines in GSA 18 (deep) and eastern GSA 17. Trawl and beam
#'   trawl are regulated by the plan's effort regime (segment `plan = 1`).
#'
#' r and K, catches by fleet and the latest status (B/Btarget, F/Ftarget,
#' reference years 2023-2024) come from GFCM stock assessments (WGSAD 2024,
#' SRC-AS 2025, stock assessment forms and benchmarks); the distribution of
#' stocks across areas follows Panzeri et al. (2024, Fish and Fisheries
#' 25:187-204). Catchability is the catch per day relative to biomass; daily
#' costs by metier and catchability by stock were calibrated so that the
#' status quo reproduces the observed days by metier and the assessed
#' F/Fmsy. Projections can start from the assessed biomass (`dep_now`, see
#' [ms_start()]). The build script is `data-raw/adriatic_build.R` in the
#' source repository; `adriatic_catch.csv` and `adriatic_distribution.csv`
#' in `extdata` hold the catches by metier and the distribution by area.
#'
#' @return An `ms_system`.
#' @export
#' @examples
#' sys <- adriatic_system_draft()
#' sys$capacity
adriatic_system_draft <- function() {
  read_ms_system(system.file("extdata", package = "mmsyFM"), "adriatic")
}

#' Gulf of Thailand training system
#'
#' **For training and teaching, not for advice.** A simplified Gulf of
#' Thailand system, built to make the principles of mixed-fishery management
#' visible with few moving parts: six stocks, six metiers, three fleet
#' segments counted in vessels, and three landing sites with the fishing
#' range of each fleet. Each stock is there to teach one principle:
#'
#' | Stock | Teaches |
#' |---|---|
#' | Shrimps (fast, valuable; trawl and small-scale) | the profit driver |
#' | Indo-Pacific mackerel (purse seine) | a single-fleet target; seasonal closure |
#' | Anchovies (light-luring purse seine) | optimising for one stock |
#' | Squids (fast; all three fleets) | a shared resource |
#' | Threadfin breams (demersal; trawl) | ordinary trawl by-catch |
#' | Sharks (slow; by-catch of trawl and small-scale) | the choke stock |
#'
#' **Landing sites and range** (as in the casimir catch-survey trainer): a
#' central Harbour, the base of 240 trawlers and all 80 purse seiners; a
#' Beach in the south with 1800 small-scale boats; a Jetty in the north with
#' 1200 small-scale boats and 60 trawlers. Every vessel returns to its home
#' site. Small-scale boats (range 15 km) reach only the coastal ground in
#' front of their site (south or north coast); trawlers (60 km) reach the
#' inner shelf easily and the outer shelf (70 km offshore) only partly;
#' purse seiners (150 km) reach both of their grounds.
#'
#' Fleet units (indicative): trawl 300 vessels x 200 days (3 days per
#' trip), purse seine 80 x 180, small-scale 3000 boats x 150 days at 0.075 of
#' the fishing power of an industrial vessel-day.
#'
#' Stock data (r, K, 2024 depletion) come from mmsyapp, as in
#' [got_system_draft()]; anchovy is indicative and free. Catchability starts
#' from an expert overlap matrix scaled by r; daily costs and catchability
#' were calibrated, with the sites and ranges in place, so that the status
#' quo matches the 2024 depletions (B/Bmsy limited to 0.05-1.5). Prices are
#' relative and indicative. Build script: `data-raw/training_build.R` in the
#' source repository.
#'
#' @param range optional named vector of fishing ranges (km) by segment, to
#'   explore (e.g. `c(trawl = 120)`, or `Inf` for no limit); see
#'   [ms_set_range()]. The calibration is not redone.
#' @return An `ms_system`.
#' @seealso [ms_fleet_units()], [ms_frame()], [ms_set_range()]
#' @export
#' @examples
#' sys <- training_system()
#' sys
#' ms_fleet_units(sys)
training_system <- function(range = NULL) {
  sys <- read_ms_system(system.file("extdata", package = "mmsyFM"), "training")
  if (!is.null(range)) sys <- ms_set_range(sys, range)
  sys
}

#' Coral-reef training system (FLOSS reef example)
#'
#' A small-scale multi-gear reef fishery for training, with the four species
#' and three gears of the FLOSS reef example and the seabed, stocks, landing
#' sites and fishing ranges of the cpueTargeting reef logbook
#' (`cpueTargeting::reef_logbook_settings()`), so that a CPUE exercise on the
#' logbook and a management exercise here share one fishery.
#'
#' | Stock | Teaches |
#' |---|---|
#' | Whitespotted rabbitfish (fast; lagoon and seagrass; traps) | a productive inshore stock with a small footprint |
#' | Mahsena emperor (broadest habitat; all gears) | a shared resource |
#' | Two-spot red snapper (slope and banks; hook and line) | an adult-selective target |
#' | Blacktip reef shark (very slow; gillnet and line by-catch) | the choke stock |
#'
#' **Gear métiers.** Trap, hook and line and gillnet, each on the depth
#' grounds it uses in the logbook: lagoon and seagrass (< 10 m), reef and reef
#' edge (10-40 m), reef slope and banks (> 40 m). Catchability comes from the
#' overlap of each stock's carrying capacity in the logbook with each ground
#' ([ms_landscape()]) times the FLOSS relative catchability of the gear.
#' Each segment is one gear (loyalty 1).
#'
#' **Landing sites and range.** Eight landing sites (beaches, markets,
#' jetties) with the vessels of each gear based there. Trap canoes (8 km) and
#' hook-and-line canoes (16 km) fish in front of their site; gillnetters
#' range widest (30 km). These are the 2021-2025 ranges: in the logbook, hook
#' and line doubled its range over 1985-2010 and gillnets over 1995-2020.
#'
#' Daily costs and catchability were calibrated, with the sites and ranges
#' in place, to the logbook's 2021-2025 shares of days by gear and B/Bmsy.
#' The depletion targets of the logbook are indicative. Build script:
#' `data-raw/reef_build.R` in the source repository.
#'
#' @param range optional named vector of ranges (km) by segment, see
#'   [ms_set_range()]. The calibration is not redone.
#' @return An `ms_system`.
#' @seealso [training_system()], [ms_set_range()], [ms_frame()]
#' @export
#' @examples
#' sys <- reef_system()
#' sys
#' ms_frame(sys)
reef_system <- function(range = NULL) {
  sys <- read_ms_system(system.file("extdata", package = "mmsyFM"), "reef")
  if (!is.null(range)) sys <- ms_set_range(sys, range)
  sys
}
