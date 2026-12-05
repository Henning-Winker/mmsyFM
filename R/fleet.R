#' Days as vessels and trips
#'
#' Converts days by segment into the units experts and frame surveys use:
#' active vessels (days / days per vessel) and trips (days / days per trip),
#' with the share of the registered fleet that is active. Needs the segment
#' columns `vessels` and `days_per_vessel` (and optionally `days_per_trip`)
#' of [ms_system()].
#'
#' @param sys an `ms_system`.
#' @param days days by segment (named vector, a status quo from
#'   [ms_status_quo()], a result of [ms_optimise()] or an `ms_sim`, whose
#'   mean days over the kept years and rows are used).
#' @return A data frame by segment: `days`, `trips`, `vessels_active`
#'   (vessel equivalents at full days per vessel), `vessels` (registered),
#'   `share_active` and `trips_per_vessel` (per registered vessel).
#' @seealso [ms_frame()] for active vessels and trips by landing site.
#' @export
#' @examples
#' sys <- got_training()
#' ms_fleet_units(sys, sys$capacity)
ms_fleet_units <- function(sys, days) {
  d <- seg_days(sys, days)
  fl <- sys$fleet %||% data.frame(segment = names(sys$segments), vessels = NA, days_per_vessel = NA, days_per_trip = 1)
  va <- d / fl$days_per_vessel
  data.frame(segment = names(sys$segments), days = round(d, 1), trips = round(d / fl$days_per_trip, 1),
             vessels_active = round(va, 1), vessels = fl$vessels,
             share_active = round(va / fl$vessels, 3),
             trips_per_vessel = round(d / fl$days_per_trip / fl$vessels, 1), row.names = NULL)
}

#' A frame survey of the model fleet
#'
#' Active vessels and trips by landing site and segment, as a frame survey
#' of the landing sites would count them (casimir step 2). With landing
#' sites (see [ms_system()]), the days of each segment are spread over its
#' sites by the share of its vessels there.
#'
#' @inheritParams ms_fleet_units
#' @return A long data frame: `site`, `type`, `segment`, `vessels`
#'   (registered), `vessels_active`, `days` and `trips`.
#' @export
#' @examples
#' sys <- got_training(sites = TRUE)
#' head(ms_frame(sys, sys$capacity))
ms_frame <- function(sys, days) {
  d <- seg_days(sys, days)
  fl <- sys$fleet %||% data.frame(segment = names(sys$segments), vessels = NA, days_per_vessel = NA, days_per_trip = 1)
  ss <- sys$site_share
  sites <- sys$sites %||% data.frame(site = "all", type = "all")
  out <- do.call(rbind, lapply(seq_len(sys$G), function(g) {
    dd <- d[g] * ss[g, ]
    data.frame(site = colnames(ss), type = as.character(sites$type %||% rep("site", ncol(ss))),
               segment = names(sys$segments)[g], vessels = round(fl$vessels[g] * ss[g, ], 1),
               vessels_active = round(dd / fl$days_per_vessel[g], 1), days = round(dd, 1),
               trips = round(dd / fl$days_per_trip[g], 1), row.names = NULL)
  }))
  out[out$vessels > 0 | is.na(out$vessels), , drop = FALSE]
}

# days by segment from a vector, status quo, optimum or simulation
seg_days <- function(sys, days) {
  d <- if (inherits(days, "ms_sim")) colMeans(apply(days$E_seg, c(2, 3), mean))
       else if (is.list(days) && !is.null(days$E_seg)) days$E_seg
       else if (is.list(days) && !is.null(days$caps)) days$caps
       else days
  d <- as.numeric(d)
  if (length(d) != sys$G) stop("`days` needs one value per segment", call. = FALSE)
  stats::setNames(d, names(sys$segments))
}
