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
