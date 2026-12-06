#' Days as vessels and trips
#'
#' Converts fishing days by segment into the units experts and managers use:
#' trips (days / days per trip) and active vessels (days / days per vessel,
#' i.e. vessels fishing a full season), and their share of the registered
#' fleet. Needs the segment columns `vessels` and `days_per_vessel` (and
#' optionally `days_per_trip`) of [ms_system()].
#'
#' @param sys an `ms_system`.
#' @param days days by segment: a named vector, an `ms_sim` run (mean days
#'   over its kept years and rows), a status quo from [ms_status_quo()] or an
#'   optimum from [ms_optimise()]. Default: the system's capacity.
#' @return A data frame by segment: `days`, `trips`, `vessels_active`,
#'   `vessels` (registered) and `fleet_used` (active / registered).
#' @seealso [ms_frame()] for active vessels and trips by landing site.
#' @export
#' @examples
#' sys <- training_system()
#' ms_fleet_units(sys)
ms_fleet_units <- function(sys, days = NULL) {
  E <- seg_days(sys, days)
  fl <- sys$fleet %||% data.frame(segment = names(sys$segments), vessels = NA, days_per_vessel = NA, days_per_trip = 1)
  va <- E / fl$days_per_vessel
  data.frame(segment = names(sys$segments), days = round(E), trips = round(E / fl$days_per_trip),
             vessels_active = round(va, 1), vessels = fl$vessels,
             fleet_used = round(va / fl$vessels, 3), row.names = NULL)
}

#' Active vessels and trips by landing site (a frame survey)
#'
#' Spreads days by segment over the landing sites with the system's site
#' shares and reports active vessels and trips by site and segment: the
#' quantities of a frame survey (boats by site and segment, and fishing
#' activity), e.g. for comparison with the frame survey of the casimir catch
#' survey trainer.
#'
#' @inheritParams ms_fleet_units
#' @return A data frame by site and segment: `site`, `type`, `segment`,
#'   `vessels` (registered), `vessels_active`, `days` and `trips`.
#' @export
ms_frame <- function(sys, days = NULL) {
  E <- seg_days(sys, days)
  ss <- sys$site_share %||% matrix(1, sys$G, 1, dimnames = list(names(sys$segments), "all"))
  fl <- sys$fleet %||% data.frame(vessels = rep(NA, sys$G), days_per_vessel = NA, days_per_trip = 1)
  st <- sys$sites %||% data.frame(site = "all", type = "all")
  out <- do.call(rbind, lapply(seq_len(sys$G), function(g) {
    d <- E[g] * ss[g, ]
    data.frame(site = colnames(ss), type = as.character(st$type %||% rep(NA, nrow(st))),
               segment = names(sys$segments)[g], vessels = round(fl$vessels[g] * ss[g, ], 1),
               vessels_active = round(d / fl$days_per_vessel[g], 1), days = round(d),
               trips = round(d / fl$days_per_trip[g]), row.names = NULL)
  }))
  out[out$vessels > 0 | is.na(out$vessels) | out$days > 0, , drop = FALSE]
}

# Days by segment from a vector, a run, a status quo or an optimum
seg_days <- function(sys, days) {
  seg <- names(sys$segments)
  E <- if (is.null(days)) sys$capacity
       else if (inherits(days, "ms_sim")) colMeans(apply(days$E_seg, c(2, 3), mean), na.rm = TRUE)
       else if (is.list(days) && !is.null(days$E_seg)) days$E_seg
       else if (is.list(days) && !is.null(days$caps)) days$caps
       else days
  E <- as.numeric(E)
  if (length(E) != sys$G || anyNA(E)) stop("`days` must give the days of every segment", call. = FALSE)
  stats::setNames(E, seg)
}

#' Change the fishing range of fleet segments
#'
#' Recomputes the reach of each segment's vessels from their landing sites
#' with new ranges (km), e.g. to ask what happens if trawlers could fish
#' further offshore. Everything else in the system (catchability, costs,
#' calibration) stays as it is.
#'
#' @param sys an `ms_system` with landing sites.
#' @param range named vector of ranges by segment (km; `Inf` = no limit);
#'   segments not named keep their range.
#' @param shape reach kernel, `"decay"` or `"hard"` (default: the system's).
#' @return The `ms_system` with the new ranges.
#' @export
#' @examples
#' sys <- training_system()
#' sys$range
#' far <- ms_set_range(sys, c(trawl = 120))
#' far$range
ms_set_range <- function(sys, range, shape = sys$range_shape %||% "decay") {
  if (is.null(sys$sites)) stop("the system has no landing sites", call. = FALSE)
  seg <- names(sys$segments)
  if (is.null(names(range)) || !all(names(range) %in% seg))
    stop("`range` must be named by segment: ", paste(seg, collapse = ", "), call. = FALSE)
  if (any(range <= 0)) stop("ranges must be positive", call. = FALSE)
  rng <- sys$range; rng[names(range)] <- range
  shape <- match.arg(shape, c("decay", "hard"))
  L <- nrow(sys$dist); M <- sys$M
  for (g in seq_len(sys$G))
    sys$reach[g, , ] <- if (!is.finite(rng[g])) 1 else if (shape == "decay") exp(-(sys$dist / rng[g])^2) else (sys$dist <= rng[g]) * 1
  for (g in seq_len(sys$G)) {
    can <- colSums(sys$site_share[g, ] * matrix(sys$reach[g, , ], L, M)) > 1e-3
    if (!any(can & sys$home[g, ] > 0)) stop("segment ", seg[g], " cannot reach any of its home metiers", call. = FALSE)
  }
  sys$range <- rng; sys$range_shape <- shape
  sys
}
