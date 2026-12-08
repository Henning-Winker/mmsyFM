#' Simulate a fishery's history
#'
#' Runs the system from (near) unfished through a history of fishing effort
#' by segment: the fleets develop, peak and settle at the status quo (or any
#' effort you give), while each segment still allocates its days among its
#' metiers by expected profit. The result is an operating model whose truth
#' is known, for testing assessments (e.g. multispecies JABBA3) with
#' [ms_observe()].
#'
#' Effort follows the history exactly (no entry or exit). Efficiency creep
#' raises the effective effort of every segment by `creep` a year without
#' showing in the nominal days that [ms_observe()] reports, as in FLOSS and
#' the JABBA3 multispecies self-test.
#'
#' @param sys an `ms_system`.
#' @param years calendar years of the history.
#' @param effort days by segment and year: a years x segments matrix, or
#'   `NULL` for the default develop - peak - settle history ending at
#'   `end_days` (the open-access status quo by default): each segment starts
#'   at `start` of its final days, rises along a logistic curve to `peak`
#'   times them (segments developing one after another, in the order of the
#'   system) and declines to them over the last 15 years.
#' @param end_days days by segment in the last year (default: the
#'   open-access status quo at the system's capacity).
#' @param start,peak shape of the default history.
#' @param creep annual efficiency creep (0.01 = 1% a year), by segment or one
#'   value.
#' @param dep_start starting B/K of every stock (default 0.95).
#' @param gamma,proc_sd,proc_dep,proc_center,rho,effort_cv,seed,... passed to
#'   [ms_simulate()]. Process error defaults to a moderate log-scale SD of
#'   0.1 for every stock, median-centred, with AR(1) 0.3 (as in the JABBA3
#'   multispecies self-test); `proc_sd_from_r(sys$r)` with `proc_dep =
#'   "jabba"` gives the stronger, depletion-dependent variability used for
#'   management stress tests.
#' @param nsim number of iterations (rows).
#' @return An `ms_history`: an [ms_simulate()] run with `keep = "all"`, plus
#'   `years`, `effort` (nominal days, years x segments) and `creep`.
#' @seealso [ms_observe()]
#' @export
#' @examples
#' \donttest{
#' sys <- training_system()
#' h <- ms_history(sys, years = 1971:2024, nsim = 2)
#' d <- ms_observe(h, index = c("SHR", "SQD"))
#' head(d$catch)
#' }
ms_history <- function(sys, years = 1971:2024, effort = NULL, end_days = NULL, start = 0.05, peak = 1.3,
                       creep = 0, dep_start = 0.95, nsim = 1, gamma = 1.5,
                       proc_sd = rep(0.1, sys$S), proc_dep = "none", proc_center = "median", rho = 0.3, effort_cv = 0.1,
                       seed = 1, ...) {
  N <- length(years); G <- sys$G; seg <- names(sys$segments)
  if (is.null(effort)) {
    if (is.null(end_days)) {
      cap <- sys$capacity %||% stats::setNames(rep(1000, G), seg)
      end_days <- ms_status_quo(sys, capacity = cap, gamma = gamma, years = 300)$E_seg
    }
    tt <- seq(0, 1, length.out = N)
    effort <- vapply(seq_len(G), function(g) {
      up <- start + (peak - start) * stats::plogis((tt - 0.25 - 0.1 * (g - 1) / max(G - 1, 1)) * 12)
      down <- (peak - 1) * pmin(pmax((tt - (1 - 15 / N)) / (15 / N), 0), 1)
      end_days[[g]] * (up - down * (up > 1))
    }, numeric(N))
  }
  effort <- matrix(effort, N, G, dimnames = list(years, seg))
  creep <- rep_len(creep, G)
  cm <- t(vapply(seq_len(N), function(t) (1 + creep)^(t - 1), numeric(G)))      # years x segments
  Emax <- apply(effort * cm, 2, max)
  traj <- sweep(effort * cm, 2, pmax(Emax, 1e-12), "/")                         # share of Emax by year
  rule <- function(st) matrix(traj[st$year, ], nrow(st$B), G, byrow = TRUE)
  x <- ms_simulate(sys, matrix(Emax, nsim, G, byrow = TRUE), years = N, gamma = gamma, phi = 0,
                   hcr = rule, hcr_lag = 0, B_init = matrix(dep_start * sys$K, nsim, sys$S, byrow = TRUE),
                   E_init = matrix(Emax * traj[1, ], nsim, G, byrow = TRUE), proc_sd = proc_sd, proc_dep = proc_dep,
                   proc_center = proc_center,
                   rho = rho, effort_cv = effort_cv, seed = seed, keep = "all", ...)
  x$years <- years; x$effort <- effort; x$creep <- creep
  class(x) <- c("ms_history", class(x))
  x
}

#' Observe a simulated history as assessment data
#'
#' Turns an [ms_history()] into the data a multispecies assessment sees, in
#' the format of the multispecies JABBA3 data function (`jb3ms_data()`:
#' `catch`, `effort`, `indices`, `groups`), with the truth beside them.
#'
#' * **Catch** by species and fleet (segment or metier), with lognormal
#'   error `sdc`. Each stock's catch is split among fleets in proportion to
#'   each fleet's share of its fishing mortality.
#' * **Effort**: nominal days by fleet, without the efficiency creep of the
#'   history, with lognormal error `sde`, for the fleets and years given.
#' * **Indices** for the stocks in `index` (anchor stocks; the others are
#'   catch-only): a survey (biomass x `q_survey`, error `sdI`) or a fleet CPUE
#'   (catch / nominal effort of the fleet that catches most of the stock,
#'   so creep and targeting changes are in it), for the years given.
#' * **Unsorted catch**: the stocks of each group in `unsorted` are reported
#'   by one fleet as one total (`species` = the group's name, `groups` lists
#'   its stocks).
#' * **Truth** by stock and year: B/Bmsy and H/Hmsy (harvest rate
#'   1 - exp(-F) over r/2, the Schaefer form of the JABBA3 definition), and
#'   by stock, fleet and year: true catch and harvest rate (`truth_fleet`).
#'
#' @param hist an [ms_history()].
#' @param iter iteration (row) to observe.
#' @param fleets `"segment"` (default) or `"metier"`.
#' @param index stock codes (or names) with an index; `NULL` = none.
#' @param index_type `"survey"` or `"cpue"`, one value or one per stock in
#'   `index`.
#' @param index_years years with index data (default the last 25).
#' @param effort_fleets fleets that report effort (default all; `NULL` =
#'   none).
#' @param effort_years years with effort data (default all).
#' @param unsorted optional named list of groups, each `list(fleet = , species = )`
#'   (stock codes or names), e.g. `list(mixed = list(fleet = "small_scale",
#'   species = c("TBR", "SHK")))`.
#' @param sdc,sde,sdI log-scale observation errors of catch, effort and
#'   indices.
#' @param q_survey catchability of the survey (index = q x biomass).
#' @param seed random seed for the observation errors.
#' @return A list: `catch` (year, fleet, species, catch, catch_true, se),
#'   `effort` (year, fleet, effort, effort_true), `indices` (year, species,
#'   name, index, se), `groups`, `truth` (species, year, qname, value),
#'   `truth_fleet` (species, fleet, year, catch, H) and `pars` (r, K, m = 2,
#'   creep, codes and names of the stocks and fleets).
#' @export
ms_observe <- function(hist, iter = 1, fleets = c("segment", "metier"), index = NULL,
                       index_type = "survey", index_years = utils::tail(hist$years, 25),
                       effort_fleets = "all", effort_years = hist$years, unsorted = NULL,
                       sdc = 0.05, sde = 0.1, sdI = 0.2, q_survey = 1e-3, seed = 1) {
  if (!inherits(hist, "ms_history")) stop("`hist` must come from ms_history()", call. = FALSE)
  fleets <- match.arg(fleets); set.seed(seed)
  sys <- hist$sys; yrs <- hist$years; N <- length(yrs); S <- sys$S; M <- sys$M; G <- sys$G
  code <- sys$code; seg <- names(sys$segments); met <- sys$metiers$name
  sp_id <- function(x) { i <- match(x, code); i[is.na(i)] <- match(x[is.na(i)], sys$species)
    if (anyNA(i)) stop("unknown stock(s): ", paste(x[is.na(i)], collapse = ", "), call. = FALSE); i }
  C <- matrix(hist$C[, iter, ], N, S); Fy <- matrix(hist$F[, iter, ], N, S); B <- matrix(hist$B[, iter, ], N, S)
  Egm <- array(hist$E_seg_metier[, iter, , ], c(N, G, M))                    # nominal days by segment x metier
  # effective days by segment x metier (efficiency x reach), x creep
  cm <- t(vapply(seq_len(N), function(t) (1 + hist$creep)^(t - 1), numeric(G)))
  wgm <- sys$eff * t(vapply(seq_len(G), function(g) seg_reach(sys, g), numeric(M)))
  Eeff <- Egm * aperm(array(wgm, c(G, M, N)), c(3, 1, 2)) * array(cm, c(N, G, M))
  # fishing mortality share by fleet (fleet x stock, each year)
  fl_names <- if (fleets == "segment") seg else met
  Ff <- array(0, c(N, length(fl_names), S))
  for (t in seq_len(N)) {
    Em <- matrix(Eeff[t, , ], G, M)
    Ff[t, , ] <- if (fleets == "segment") Em %*% sys$Q else diag(colSums(Em), M) %*% sys$Q
  }
  share <- Ff
  for (t in seq_len(N)) { tot <- colSums(matrix(Ff[t, , ], length(fl_names), S)); share[t, , ] <- sweep(matrix(Ff[t, , ], length(fl_names), S), 2, pmax(tot, 1e-12), "/") }
  Cf <- share * aperm(array(C, c(N, S, length(fl_names))), c(1, 3, 2))       # true catch by fleet
  H <- 1 - exp(-Fy)                                                           # harvest rate by stock
  Hf <- share * aperm(array(H, c(N, S, length(fl_names))), c(1, 3, 2))
  # catch observations
  ix <- expand.grid(t = seq_len(N), f = seq_along(fl_names), s = seq_len(S))
  catch <- data.frame(year = yrs[ix$t], fleet = fl_names[ix$f], species = code[ix$s],
                      catch_true = Cf[cbind(ix$t, ix$f, ix$s)], stringsAsFactors = FALSE)
  groups <- list()
  if (length(unsorted)) for (gname in names(unsorted)) {
    u <- unsorted[[gname]]; us <- code[sp_id(u$species)]
    if (!u$fleet %in% fl_names) stop("unknown fleet in `unsorted`: ", u$fleet, call. = FALSE)
    sel <- catch$fleet == u$fleet & catch$species %in% us
    agg <- stats::aggregate(catch_true ~ year, catch[sel, ], sum)
    catch <- rbind(catch[!sel, ], data.frame(year = agg$year, fleet = u$fleet, species = gname, catch_true = agg$catch_true))
    groups[[gname]] <- us
  }
  catch <- catch[catch$catch_true > 0, ]
  catch$catch <- catch$catch_true * exp(stats::rnorm(nrow(catch), -sdc^2 / 2, sdc)); catch$se <- sdc
  catch <- catch[order(catch$species, catch$fleet, catch$year), c("year", "fleet", "species", "catch", "catch_true", "se")]
  rownames(catch) <- NULL
  # effort: nominal days (no creep), by fleet
  En <- if (fleets == "segment") hist$effort else
    t(vapply(seq_len(N), function(t) colSums(matrix(Egm[t, , ], G, M)), numeric(M)))
  colnames(En) <- fl_names
  ef_f <- if (identical(effort_fleets, "all")) fl_names else effort_fleets
  effort <- if (length(ef_f)) {
    e <- expand.grid(t = which(yrs %in% effort_years), f = match(ef_f, fl_names))
    data.frame(year = yrs[e$t], fleet = fl_names[e$f], effort_true = En[cbind(e$t, e$f)])
  } else data.frame(year = integer(0), fleet = character(0), effort_true = numeric(0))
  effort$effort <- effort$effort_true * exp(stats::rnorm(nrow(effort), -sde^2 / 2, sde))
  effort <- effort[effort$effort_true > 0, c("year", "fleet", "effort", "effort_true")]
  # indices of the anchor stocks
  indices <- NULL
  if (length(index)) {
    ii <- sp_id(index); type <- rep_len(index_type, length(ii)); ty <- which(yrs %in% index_years)
    indices <- do.call(rbind, lapply(seq_along(ii), function(k) {
      s <- ii[k]
      if (type[k] == "survey") {
        v <- q_survey * B[ty, s]; nm <- paste0(code[s], ".survey")
      } else {
        f <- which.max(colSums(matrix(Cf[, , s], N)))
        v <- Cf[ty, f, s] / pmax(En[ty, f], 1e-12); nm <- paste0(code[s], ".cpue.", fl_names[f])
      }
      data.frame(year = yrs[ty], species = code[s], name = nm, index = v * exp(stats::rnorm(length(ty), -sdI^2 / 2, sdI)), se = sdI)
    }))
  }
  # truth
  tr <- expand.grid(t = seq_len(N), s = seq_len(S))
  truth <- rbind(
    data.frame(species = code[tr$s], year = yrs[tr$t], qname = "B/Bmsy", value = B[cbind(tr$t, tr$s)] / (sys$K[tr$s] / 2)),
    data.frame(species = code[tr$s], year = yrs[tr$t], qname = "H/Hmsy", value = H[cbind(tr$t, tr$s)] / (sys$r[tr$s] / 2)))
  truth_fleet <- data.frame(species = code[ix$s], fleet = fl_names[ix$f], year = yrs[ix$t],
                            catch = Cf[cbind(ix$t, ix$f, ix$s)], H = Hf[cbind(ix$t, ix$f, ix$s)])
  list(catch = catch, effort = effort, indices = indices, groups = groups, truth = truth,
       truth_fleet = truth_fleet[truth_fleet$catch > 0, ],
       pars = list(r = stats::setNames(sys$r, code), K = stats::setNames(sys$K, code), m = 2,
                   creep = stats::setNames(hist$creep, seg), species = stats::setNames(sys$species, code),
                   fleets = fl_names))
}
