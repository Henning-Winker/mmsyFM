#' Build a multispecies fleet system from tables
#'
#' Defines the stocks, métiers, catchability, fleet segments and costs that
#' all other functions use.
#'
#' @param species data frame, one row per stock, with columns `species`,
#'   `r`, `K` and `price`; optional `code` (short label), `group`,
#'   `season_amp` (0 = resident, 1 = absent at the low point),
#'   `season_peak` (month of highest availability), `F_cap` (cap on
#'   realised F in units of Fmsy, see [ms_simulate()]), `dep_init`
#'   (starting B/K of simulations, default 1; set by [ms_condition()]) and
#'   `dep_now` (the assessed current B/K, `NA` if unknown: projections can
#'   start from it instead of the status-quo equilibrium, see
#'   [ms_start()]), `plan` (1 = a key stock of the management plan, used
#'   by the plan rules in [ms_assessment_presets()]) and `unit` (the
#'   management unit: stocks sharing a unit, e.g. the Norway lobster
#'   functional units, can be assessed as one stock).
#' @param metiers data frame, one row per métier, with column `metier`;
#'   optional `tactic`, `ground`, `cost` (cost per day of a vessel with
#'   efficiency 1) and `x`, `y` (position of the métier's ground, in km, needed
#'   with `sites`; a ground with `y` = `NA` is a band along the coast at
#'   distance `x` offshore, e.g. a coastal or shelf zone, and its distance from
#'   a site is measured in `x` only). Without `cost`, costs are `cost_share` times each
#'   métier's unfished revenue rate.
#' @param catchability catchability of each stock in each métier: a matrix
#'   (métiers x stocks, with dimnames) or a data frame with a `metier`
#'   column and one column per stock.
#' @param segments data frame, one row per fleet segment, with columns
#'   `segment`, `loyalty` (share of days on home métiers) and `home`
#'   (home métiers separated by `;`, empty = all); optional `efficiency`
#'   (on home métiers, default 1), `efficiency_away` (default `efficiency`),
#'   `cost_multiplier` (daily cost relative to a vessel of efficiency 1,
#'   default `efficiency`), `vessel_cv` (spread of vessel efficiency within
#'   the segment, default 0.25), `share_target` (target share of days,
#'   used by [ms_tune()]) and `capacity` (registered days, the default fleet
#'   capacity of the segment, e.g. for the app), `plan` (1 = the segment
#'   is regulated by the management plan's effort regime) and the fleet
#'   units and reach (see Details): `vessels`, `days_per_vessel`,
#'   `days_per_trip`, `range` (km) and `travel_cost` (cost per km of distance
#'   per day, in the units of `cost`).
#' @param sites optional data frame of landing sites (see Details), with
#'   columns `site`, `x`, `y` (km) and optional `type` and one column per
#'   segment (the segment's vessels at the site, e.g. from a frame survey,
#'   or weights). `NULL`: one site from which every ground can be reached.
#' @param site_mix optional matrix of weights of each segment by site type
#'   (site types x segments, with dimnames), used for segments without a
#'   column in `sites`: the segment's vessels are spread over the sites in
#'   proportion to the weight of each site's type (as `site_mix` in
#'   `cpueTargeting::landing_settings()`).
#' @param range_shape reach kernel of a vessel at distance d from its landing
#'   site: `"decay"`, exp(-(d / range)^2), or `"hard"`, d <= range.
#' @param cost_share used when `metiers` has no `cost` column.
#' @param effort_season_amp seasonal amplitude of effort (0 = equal months;
#'   effort peaks in July).
#' @param F_cap cap on realised F (units of Fmsy) for stocks without an
#'   `F_cap` column value; `Inf` = no cap, 1.95 = floor at 0.05 Bmsy.
#' @details
#' **Fleet units.** Effort is counted in days. With `vessels` and
#' `days_per_vessel` (the most days a vessel fishes in a year), the capacity
#' of a segment is vessels x days per vessel (unless `capacity` is given),
#' and days can be shown as active vessels and trips (`days_per_trip`,
#' default 1) with [ms_fleet_units()] and [ms_frame()].
#'
#' **Landing sites and range** follow the landing layer of the cpueTargeting
#' logbook simulator (used by the casimir catch-survey trainer). Each
#' segment's vessels are spread over the landing sites (`sites`, `site_mix`).
#' A vessel chooses among the métiers open to its segment (home métiers and
#' `loyalty` as before) by expected profit, with the reach of each ground
#' from the vessel's site, exp(-(d / range)^2) (or d <= range): the share of a
#' day spent fishing there (the rest is travel). Reach scales the catch per
#' day and the fishing mortality of a day, and a trip costs `travel_cost` x d
#' more per day. Grounds out of reach of a site are
#' not fished from it, so closures displace effort only to grounds the
#' displaced vessels can reach. Without `sites`, or with infinite ranges and
#' no travel cost, results are those of the model without sites.
#' @return An object of class `ms_system`.
#' @seealso [atlantic_system()] for a ready-made example.
#' @export
#' @examples
#' sys <- atlantic_system()
#' sys
ms_system <- function(species, metiers, catchability, segments, sites = NULL, site_mix = NULL,
                      range_shape = c("decay", "hard"),
                      cost_share = 0.4, effort_season_amp = 0, F_cap = Inf) {
  range_shape <- match.arg(range_shape)
  species <- as.data.frame(species); metiers <- as.data.frame(metiers)
  segments <- as.data.frame(segments)
  need <- function(df, cols, what) {
    miss <- setdiff(cols, names(df))
    if (length(miss)) stop("`", what, "` needs column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  }
  need(species, c("species", "r", "K", "price"), "species")
  need(metiers, "metier", "metiers")
  need(segments, c("segment", "loyalty", "home"), "segments")
  sp <- as.character(species$species); S <- length(sp)
  met <- as.character(metiers$metier); M <- length(met)
  if (anyDuplicated(sp) || anyDuplicated(met)) stop("stock and metier names must be unique", call. = FALSE)
  if (any(species$r <= 0) || any(species$K <= 0)) stop("`r` and `K` must be positive", call. = FALSE)

  # catchability: métiers x stocks, in the order of the tables
  Q <- if (is.data.frame(catchability)) {
    need(catchability, c("metier", sp), "catchability")
    q <- as.matrix(catchability[, sp, drop = FALSE]); rownames(q) <- catchability$metier; q
  } else as.matrix(catchability)
  if (!all(met %in% rownames(Q)) || !all(sp %in% colnames(Q)))
    stop("`catchability` needs rows for all metiers and columns for all stocks", call. = FALSE)
  Q <- Q[met, sp, drop = FALSE]
  storage.mode(Q) <- "double"
  if (any(Q < 0)) stop("catchability must be non-negative", call. = FALSE)

  # seasonal availability (months x stocks) and effort by month
  amp <- species$season_amp %||% rep(0, S); peak <- species$season_peak %||% rep(1, S)
  amp[is.na(amp)] <- 0; peak[is.na(peak)] <- 1
  avail <- t(vapply(1:12, function(mo)
    (1 - amp) + amp * (1 + cos(2 * pi * (mo - peak) / 12)) / 2, numeric(S)))
  colnames(avail) <- sp
  month_w <- 1 + effort_season_amp * cos(2 * pi * (1:12 - 7) / 12)
  month_w <- month_w / sum(month_w)

  # segments: home métiers, loyalty, efficiency, cost, vessel spread
  seg <- as.character(segments$segment); G <- length(seg)
  home <- matrix(0, G, M, dimnames = list(seg, met))
  for (g in seq_len(G)) {
    h <- trimws(strsplit(as.character(segments$home[g] %||% ""), ";")[[1]])
    h <- h[nzchar(h)]
    if (length(h) && !all(h %in% met))
      stop("unknown home metier(s) for segment ", seg[g], ": ", paste(setdiff(h, met), collapse = ", "), call. = FALSE)
    home[g, if (length(h)) h else met] <- 1
  }
  eff_home <- segments$efficiency %||% rep(1, G)
  eff_away <- segments$efficiency_away %||% eff_home
  eff <- home * eff_home + (1 - home) * eff_away
  cost_seg <- setNames(segments$cost_multiplier %||% eff_home, seg)
  vessel_cv <- segments$vessel_cv %||% rep(0.25, G)
  shares <- setNames(segments$share_target %||% rep(1 / G, G), seg)
  # fleet units: vessels, days per vessel, days per trip
  num <- function(v, d) { x <- if (is.null(v)) rep(d, G) else as.numeric(v); x[is.na(x)] <- d; setNames(x, seg) }
  fleet <- data.frame(segment = seg, vessels = num(segments$vessels, NA), days_per_vessel = num(segments$days_per_vessel, NA),
                      days_per_trip = num(segments$days_per_trip, 1), row.names = NULL)
  if (any(fleet$days_per_trip <= 0, fleet$vessels < 0, fleet$days_per_vessel <= 0, na.rm = TRUE))
    stop("`vessels`, `days_per_vessel` and `days_per_trip` must be positive", call. = FALSE)
  capacity <- if (is.null(segments$capacity) || all(is.na(segments$capacity))) NULL else
    setNames(as.numeric(segments$capacity), seg)
  cap_v <- setNames(fleet$vessels * fleet$days_per_vessel, seg)
  if (is.null(capacity) && all(!is.na(cap_v))) capacity <- cap_v
  else if (!is.null(capacity) && any(is.na(capacity) & !is.na(cap_v))) capacity[is.na(capacity)] <- cap_v[is.na(capacity)]

  # landing sites and reach
  rng <- num(segments$range, Inf); tcost <- num(segments$travel_cost, 0)
  if (any(rng <= 0) || any(tcost < 0)) stop("`range` must be positive and `travel_cost` non-negative", call. = FALSE)
  if (is.null(sites)) {
    sites_df <- NULL; L <- 1
    dist <- matrix(0, 1, M, dimnames = list("all", met))
    site_share <- matrix(1, G, 1, dimnames = list(seg, "all"))
  } else {
    sites_df <- as.data.frame(sites)
    need(sites_df, c("site", "x", "y"), "sites")
    if (is.null(metiers$x) || anyNA(metiers$x))
      stop("with `sites`, `metiers` needs the ground positions `x` (and `y`, or NA for a band along the coast)", call. = FALSE)
    my <- if (is.null(metiers$y)) rep(NA_real_, M) else as.numeric(metiers$y)
    L <- nrow(sites_df); ls <- as.character(sites_df$site)
    if (anyDuplicated(ls)) stop("site names must be unique", call. = FALSE)
    dy <- outer(sites_df$y, my, "-"); dy[is.na(dy)] <- 0            # bands: offshore distance only
    dist <- sqrt(outer(sites_df$x, metiers$x, "-")^2 + dy^2)
    dimnames(dist) <- list(ls, met)
    type <- as.character(sites_df$type %||% rep("site", L))
    site_share <- t(vapply(seg, function(g) {
      w <- if (!is.null(sites_df[[g]])) as.numeric(sites_df[[g]])
           else if (!is.null(site_mix) && g %in% colnames(site_mix)) {
             if (!all(type %in% rownames(site_mix))) stop("`site_mix` needs a row for every site type", call. = FALSE)
             as.numeric(site_mix[type, g])
           } else rep(1, L)
      w[is.na(w)] <- 0
      if (any(w < 0) || sum(w) <= 0) stop("segment ", g, " has no vessels at any site", call. = FALSE)
      w / sum(w)
    }, numeric(L)))
    if (L == 1) site_share <- t(site_share)
    dimnames(site_share) <- list(seg, ls)
  }
  reach <- array(1, c(G, L, M), dimnames = list(seg, rownames(dist), met))
  for (g in seq_len(G)) if (is.finite(rng[g]))
    reach[g, , ] <- if (range_shape == "decay") exp(-(dist / rng[g])^2) else (dist <= rng[g]) * 1
  for (g in seq_len(G)) {
    can <- colSums(site_share[g, ] * matrix(reach[g, , ], L, M)) > 1e-3
    if (!any(can & home[g, ] > 0)) stop("segment ", seg[g], " cannot reach any of its home metiers", call. = FALSE)
  }

  rev0 <- as.vector(Q %*% (species$price * species$K * colMeans(avail)))
  cost <- metiers$cost %||% (cost_share * rev0)

  fcap <- species$F_cap %||% rep(F_cap, S); fcap[is.na(fcap)] <- F_cap
  dep0 <- species$dep_init %||% rep(1, S); dep0[is.na(dep0)] <- 1
  if (any(dep0 <= 0 | dep0 > 1.5)) stop("`dep_init` must be in (0, 1.5]", call. = FALSE)
  plan_sp <- if (is.null(species$plan)) NULL else as.logical(as.numeric(species$plan) %in% 1)
  unit <- if (is.null(species$unit)) NULL else { u <- as.character(species$unit); u[is.na(u) | !nzchar(u)] <- sp[is.na(u) | !nzchar(u)]; u }
  depn <- if (is.null(species$dep_now)) rep(NA_real_, S) else as.numeric(species$dep_now)
  if (any(depn <= 0 | depn > 1.5, na.rm = TRUE)) stop("`dep_now` must be in (0, 1.5]", call. = FALSE)
  if (any(fcap <= 0)) stop("`F_cap` must be positive", call. = FALSE)

  mt <- data.frame(name = met, tactic = metiers$tactic %||% met, ground = metiers$ground %||% NA,
                   stringsAsFactors = FALSE)
  if (!is.null(metiers$x)) { mt$x <- as.numeric(metiers$x); mt$y <- if (is.null(metiers$y)) NA_real_ else as.numeric(metiers$y) }
  structure(list(
    species = sp, code = as.character(species$code %||% abbreviate(sp, 3)),
    group = as.character(species$group %||% rep("stock", S)),
    r = species$r, K = species$K, price = species$price, F_cap = fcap, dep_init = dep0, dep_now = depn,
    metiers = mt, Q = Q, avail = avail, month_w = month_w,
    plan = plan_sp, unit = unit,
    plan_seg = if (is.null(segments$plan)) NULL else setNames(as.logical(as.numeric(segments$plan) %in% 1), seg),
    segments = shares, capacity = capacity, fleet = fleet,
    sites = sites_df, site_share = site_share, dist = dist, reach = reach, range = rng, range_shape = range_shape,
    travel_cost = tcost, home = home, loyalty = setNames(segments$loyalty, seg), eff = eff,
    cost_seg = cost_seg, vessel_cv = mean(vessel_cv),
    cost = setNames(cost, met), rev0 = setNames(rev0, met),
    S = S, M = M, G = G), class = "ms_system")
}

#' @export
print.ms_system <- function(x, ...) {
  cat("<ms_system>", x$S, "stocks,", x$M, "metiers,", x$G, "segments\n")
  cat("  stocks:  ", paste(x$code, collapse = ", "), "\n")
  cat("  metiers: ", paste(x$metiers$name, collapse = ", "), "\n")
  for (g in seq_len(x$G))
    cat(sprintf("  segment %-10s loyalty %.2f, efficiency %.2f, daily cost x%.3f, home: %s\n",
                names(x$segments)[g], x$loyalty[g], max(x$eff[g, ]), x$cost_seg[g],
                paste(colnames(x$home)[x$home[g, ] > 0], collapse = ", ")))
  if (!is.null(x$sites))
    cat("  landing sites:", nrow(x$sites), "| range (km):",
        paste(sprintf("%s %s", names(x$range), format(x$range)), collapse = ", "), "\n")
  if (any(is.finite(x$F_cap %||% Inf)))
    cat("  F cap:    ", paste(unique(format(x$F_cap)), collapse = ", "), "x Fmsy\n")
  if (!is.null(attr(x, "status_quo"))) cat("  (tuned; status quo attached)\n")
  invisible(x)
}

#' Read a system from CSV tables
#'
#' Reads `<prefix>_species.csv`, `<prefix>_metiers.csv`,
#' `<prefix>_catchability.csv` and `<prefix>_segments.csv` from a folder, and
#' `<prefix>_sites.csv` if it exists, and passes them to [ms_system()].
#'
#' @param dir folder with the tables.
#' @param prefix file prefix.
#' @param ... passed to [ms_system()].
#' @export
read_ms_system <- function(dir, prefix, ...) {
  rd <- function(x) utils::read.csv(file.path(dir, paste0(prefix, "_", x, ".csv")),
                                    check.names = FALSE, stringsAsFactors = FALSE)
  sf <- file.path(dir, paste0(prefix, "_sites.csv"))
  dots <- list(...)
  if (file.exists(sf) && is.null(dots$sites)) dots$sites <- rd("sites")
  do.call(ms_system, c(list(rd("species"), rd("metiers"), rd("catchability"), rd("segments")), dots))
}

#' Write a system to CSV tables
#'
#' The inverse of [read_ms_system()]: writes the four input tables, and the
#' sites table when the system has landing sites.
#'
#' @param sys an `ms_system`.
#' @inheritParams read_ms_system
#' @export
write_ms_system <- function(sys, dir, prefix) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  wr <- function(d, x) utils::write.csv(d, file.path(dir, paste0(prefix, "_", x, ".csv")), row.names = FALSE)
  amp <- 1 - apply(sys$avail, 2, min)
  wr(data.frame(species = sys$species, code = sys$code, group = sys$group, r = sys$r, K = sys$K,
                price = sys$price, season_amp = round(amp, 6),
                season_peak = apply(sys$avail, 2, which.max), F_cap = sys$F_cap %||% Inf, dep_init = sys$dep_init %||% 1,
                dep_now = sys$dep_now %||% NA, plan = if (is.null(sys$plan)) NA else as.numeric(sys$plan),
                unit = sys$unit %||% NA), "species")
  mt <- data.frame(metier = sys$metiers$name, tactic = sys$metiers$tactic, ground = sys$metiers$ground, cost = sys$cost)
  if (!is.null(sys$metiers$x)) { mt$x <- sys$metiers$x; mt$y <- sys$metiers$y }
  wr(mt, "metiers")
  if (!is.null(sys$sites)) {
    st <- sys$sites[, intersect(c("site", "type", "x", "y"), names(sys$sites)), drop = FALSE]
    fl <- sys$fleet$vessels; names(fl) <- seg <- names(sys$segments)
    for (g in seg) st[[g]] <- round(sys$site_share[g, ] * (if (is.na(fl[g])) 1 else fl[g]), 6)
    wr(st, "sites")
  }
  wr(data.frame(metier = rownames(sys$Q), sys$Q, check.names = FALSE), "catchability")
  seg <- names(sys$segments)
  wr(data.frame(segment = seg, share_target = sys$segments, loyalty = sys$loyalty,
                efficiency = apply(sys$eff * sys$home, 1, max),
                efficiency_away = vapply(seq_len(sys$G), function(g) {
                  a <- sys$eff[g, sys$home[g, ] == 0]; if (length(a)) max(a) else max(sys$eff[g, ]) }, 0),
                cost_multiplier = sys$cost_seg, vessel_cv = sys$vessel_cv,
                capacity = if (is.null(sys$capacity)) NA else sys$capacity,
                plan = if (is.null(sys$plan_seg)) NA else as.numeric(sys$plan_seg),
                vessels = sys$fleet$vessels %||% NA, days_per_vessel = sys$fleet$days_per_vessel %||% NA,
                days_per_trip = sys$fleet$days_per_trip %||% 1, range = sys$range %||% Inf,
                travel_cost = sys$travel_cost %||% 0,
                home = vapply(seg, function(g) if (all(sys$home[g, ] > 0)) "" else
                  paste(colnames(sys$home)[sys$home[g, ] > 0], collapse = ";"), "")), "segments")
  invisible(dir)
}
