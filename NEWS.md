# mmsyFM 0.1.0

## 14 December 2026: coral-reef training system ("Coral reef simple")

* `reef_system()`: a small-scale multi-gear reef fishery (rabbitfish,
  emperor, snapper, blacktip reef shark; trap, hook and line and gillnet
  metiers on lagoon, reef and slope grounds; eight landing sites; gillnetters
  with the widest range), built from the cpueTargeting reef logbook
  (`data-raw/reef_build.R`) so that a CPUE exercise and a management exercise
  share one fishery. Shiny preset "Coral reef simple (training)".

## 5 December 2026: fleet units, landing sites, training system

* Operating model for multispecies assessments (multispecies JABBA3):
  `ms_history()` runs a system from near unfished through an effort history
  (develop, peak, settle at the status quo; efficiency creep; profit-driven
  metier choice), and `ms_observe()` returns catch by species and fleet,
  nominal effort, indices for anchor stocks, unsorted catch and the truth in
  the `jb3ms_data()` format.
* Fleet units: segment columns `vessels`, `days_per_vessel` and
  `days_per_trip` set the capacity and show days as active vessels and trips
  (`ms_fleet_units()`; app tables of status quo and optimum).
* Landing sites and fishing range, after the landing layer of cpueTargeting
  (as used by casimir): `ms_system(sites =, site_mix =, range_shape =)`,
  segment columns `range` and `travel_cost`, metier ground positions `x`,
  `y`. Vessels fish only the grounds they can reach from their site.
  `ms_frame()` reports active vessels and trips by site (a frame survey);
  `ms_set_range()` changes the range of a segment (app: range by segment in
  tab 1). Without sites, results are unchanged.
* Training system (`training_system()`, app preset "Gulf of Thailand
  training"): 6 stocks, 6 metiers, 3 segments in vessels fishing from three
  landing sites (Harbour, Beach, Jetty) with ranges, calibrated with the
  sites in place; vignette "Training" and app tab "Training cards" with six
  teaching cards; app tab "Logbook" (this list).

## 23 October 2026: Adriatic draft, management plans

* Adriatic demersal draft (`adriatic_system_draft()`, preset in the app):
  GFCM GSAs 17-18, ten stocks incl. four Norway lobster functional units,
  five fleets on five areas; built in `data-raw/adriatic_build.R`.
* `ms_condition(on = "F")` conditions on assessed F/Fmsy; species column
  `dep_now` and `ms_start()` start projections from the assessed biomass
  (option "Start from" in the app).
* Management plans: species columns `plan` and `unit`, segment column
  `plan`; `hcr_effort(segments =)`; app rules "HCR plan stocks" and "HCR
  plan stocks, pooled units" (default when a system defines a plan).
* `ms_landscape(distribution =)`: stock distribution by cell, e.g. from
  species distribution models.

## 23 October 2026: assessment strategies

* Assessment strategies in the app: rules with indicator species, species
  complexes (pooled biomass or CPUE) and nominal assignment of stocks to
  fleets, compared with the all-stocks rule; defaults from
  `ms_assessment_presets()`.

* First version, ported from the dev-mmsy prototype in cpueTargeting and
  combined with the multispecies MSY app (mmsyapp).
* Systems: `ms_system()` from four tables; habitat landscape for
  catchability (`ms_landscape()`); Atlantic example and Gulf of Thailand
  draft (`atlantic_system()`, `got_system_draft()`).
* Calibration: `ms_tune()` (fleet composition at open access) and
  `ms_condition()` (stock status, e.g. 2024 depletions).
* Stocks: discrete Schaefer with exact F/Fmsy (harvest-rate ratio), F cap
  (persistence floor), JABBA-type process error scaled by r and depletion,
  and JABBA's floor in the process equation.
* Equilibrium analyses: yield curves, shared-q comparison, safeguarded MMSY
  (`ms_optimise()`; total yield, revenue, profit or the catch of one stock).
* Harvest strategies: `hcr_effort()` with full effort at the MMSY days,
  value-weighted or weakest-link status, triggers by segment, minimum
  effort, phased annual changes, stock-triggered closures, indicator
  species, complexes and nominal assignment; fixed metier closures
  (`ms_closure()`); trigger tuning (`ms_tune_hcr()`).
* Performance statistics in the mseviz format (`ms_perf()`), boxplots,
  trade-offs and colour-coded decision tables (`plot_quilt()`).
* Shiny app (`run_app()`) with a guide and a management-options tab.
