# Chapter 3 empirical pipeline, owner-level CV decomposition (three factors)
#
# File.Number means the permit holder, as everywhere else in this pipeline
# (see 05_table4_figure3_owner.R's header). The owner is the unit here because
# an owner running several vessels can move effort across its vessels as well
# as across fisheries, and that margin is invisible at the vessel level.
#
# THE IDENTITY. Over a unit's active years T (owner.year.rev > 0), with y_ijt
# the owner's revenue in fishery j in year t, R_it = sum_j y_ijt, and A_ij the
# years in T in which the owner fished j (positive revenue),
#
#   CV_i = U_fleet_i * (CV_swap_i / U_fleet_i) * (CV_i / CV_swap_i)
#
# U_fleet_i (fishery riskiness) is sum_j omega_ij * CV(f_j over T), with
# omega_ij = sum_t y_ijt / sum_t R_it (floored at 0) and f_jt the fleet's mean
# revenue per active owner in j, leaving the owner out when it fished j
# alongside others and set to 0 in a closure year. CV_swap_i is the CV over T
# of the fleet-swapped total P_it = sum_j P_ijt, with
#
#   P_ijt = f_jt * mean(y_ij over A_ij) / mean(f_j over A_ij)   in years the owner fished j
#   P_ijt = y_ijt                                                 otherwise
#
# (the second line is 0 except for the rare nonpositive revenue in a year the
# owner did not fish j). The swapped total keeps the owner's fisheries, its
# years in each and its average level in each, so it has the owner's own mean
# and the same jumps between fisheries, but inside each fishery it moves with
# the fleet. So the two ratios read as follows.
#
#   pattern of active years   CV_swap / U_fleet. Below 1 when fisheries fished
#                             in the same years smooth each other at fleet
#                             level, above 1 when the jumps from entering,
#                             leaving and switching fisheries add more. It is
#                             exactly 1 for a single-fishery unit and at most 1
#                             for a unit that fished every fishery every year.
#   owner's own volatility    CV / CV_swap. How much more (or less) the owner's
#                             actual total moves than the swapped one, from
#                             luck, skill, gear and how it shifts effort between
#                             fisheries in the same year.
#
# Both CVs are over all of T, so no CV is ever taken over one fishery's years
# and a fishery fished in a single year needs no special handling. What the
# split cannot do is tell luck that lasts the owner's whole stretch in a
# fishery from its normal level there, so that luck counts as pattern. The
# placebo check (Sections 2 and 7) measures how much this moves the factors,
# using owners whose normal level is known because they fished every fishery
# in every year.
#
# Variance shares, Phi bins and specialists work as in 14_ (see its header).
#
# Reads intermediate data/ch3_panel.rdata (01_build_panel.R) and
# intermediate data/ch3_rolling_owner.rdata
# (rolling_periods/01b_build_rolling_panel_owner.R). Writes
# table_cv_decomposition_owner.tex, cv_decomposition_shares_owner.csv,
# cv_decomposition_by_phi_owner.csv, cv_decomposition_placebo_owner.csv,
# cv_decomposition_fleet_size_owner.csv (all aggregates, safe to bring off the
# server) and figure_cv_decomposition_by_phi_rolling_owner.png. Saves the
# owner-level and owner-window-level pieces to
# intermediate data/ch3_cv_decomposition_owner.rdata.

source("code/empirical_pipeline/00_setup.R")

if (!exists("owner_fishery_year") || !exists("owner_year") || !exists("fleet_mean_revenue_owner") ||
    !exists("owner_summary") || !exists("owner_mean_share")) {
  load(panel_path)
}

rolling_owner_panel_path <- file.path(intermediate_dir, "ch3_rolling_owner.rdata")
if (!exists("owner_window_summary.rolling") || !exists("owner_year_window_eligible.rolling")) {
  load(rolling_owner_panel_path)
}

PIECES <- c(
  p.fishery = "Fishery riskiness",
  p.pattern = "Pattern of active years",
  p.own     = "Owner's own volatility"
)

# ============================================================================
# 1. Inputs shared by both grains
# ============================================================================
#
# Zero-revenue rows are dropped and negative-revenue rows kept, for the
# reasons given in 14_ Section 1. A negative-revenue year is not a year the
# owner fished j, so it is not swapped and enters both totals as it is.

fishery_revenue_rows_owner <- as.data.table(owner_fishery_year)[
  !is.na(revenue) & revenue != 0,
  .(File.Number, Batch.Year, Fishery, revenue, fished)
]
stopifnot(!anyDuplicated(fishery_revenue_rows_owner, by = c("File.Number", "Batch.Year", "Fishery")))

# Unlike the vessel-level fleet_mean_revenue, fleet_mean_revenue_owner carries
# no count of active owners, and the leave-one-out series needs one. It is
# rebuilt here from the same rows the mean was taken over (fished owners in
# owner_fishery_year), and the rebuilt mean is checked against the saved one,
# so the count is the mean's true denominator.
fleet_stats_owner <- as.data.table(owner_fishery_year)[
  fished == TRUE & !is.na(revenue),
  .(fleet_mean_rebuilt = mean(revenue), n_active = .N),
  by = .(Batch.Year, Fishery)
]
fleet_stats_owner <- merge(
  fleet_stats_owner,
  as.data.table(fleet_mean_revenue_owner)[, .(Batch.Year, Fishery, fleet_mean_revenue)],
  by = c("Batch.Year", "Fishery"), all = TRUE
)
fleet_rebuild_gap <- fleet_stats_owner[, max(abs(fleet_mean_rebuilt - fleet_mean_revenue) / fleet_mean_revenue)]
cat("Max relative gap between the rebuilt and saved owner fleet mean (should be about 0)",
    signif(fleet_rebuild_gap, 3), "\n")
stopifnot(is.finite(fleet_rebuild_gap), fleet_rebuild_gap < 1e-8)
fleet_stats_owner <- fleet_stats_owner[, .(Batch.Year, Fishery, fleet_mean_revenue, n_active)]

# ============================================================================
# 2. The decomposition, for any unit (owner or owner-window)
# ============================================================================

# Placebo check (Section 7). Starts from every multi-fishery unit that fished
# every fishery in every one of its n active years, so its owner's normal level
# in each fishery is known from all n years. For each of its fisheries, each
# stretch length k < n and each start year, it builds a pseudo-unit that fished
# that fishery only in those k consecutive years (its revenue there is set to 0
# in the other years) and computes the swapped CV two ways.
#
#   fitted   the fleet series in the k years is scaled to the owner's mean over
#            those k years, which is what the split does
#   oracle   it is scaled to the owner's mean over all n years, so the owner's
#            luck over the k years stays out of the swap
#
# Everything else is the same in both (the other fisheries are scaled to their
# own n-year means, as the split does for them). The gap in the log owner's own
# factor, log(CV_swap fitted / CV_swap oracle), is the luck the split moved into
# the pattern factor. Divided by the shortened fishery's revenue share, it gives
# the bias per unit of revenue weight for a fishery fished k of n years.
placebo_short_stretches <- function(grid, units, unit_cols) {
  nogap <- units[no.gaps & n.fisheries > 1 & n.years >= 3, c(unit_cols, "n.years"), with = FALSE]
  if (!nrow(nogap)) return(NULL)
  g <- merge(grid[, c(unit_cols, "Fishery", "Batch.Year", "revenue", "fishery.series"), with = FALSE],
             nogap, by = unit_cols)
  g[, uid := .GRP, by = unit_cols]
  g[, pos := frank(Batch.Year, ties.method = "dense"), by = uid]
  g[, scale.full := mean(revenue) / mean(fishery.series), by = .(uid, Fishery)]

  # One pseudo-unit per unit, shortened fishery, stretch length k and start year
  combos <- unique(g[, .(uid, short = Fishery, n.years)])
  combos <- combos[, {
    ks <- seq_len(n.years - 1)
    .(k = rep(ks, times = n.years - ks + 1), start = unlist(lapply(ks, function(k) seq_len(n.years - k + 1))))
  }, by = .(uid, short, n.years)]
  combos[, pid := .I]

  p <- merge(combos, g[, .(uid, Fishery, Batch.Year, pos, revenue, fishery.series, scale.full)],
             by = "uid", allow.cartesian = TRUE)
  p[, is.short := Fishery == short]
  p[, in.stretch := pos >= start & pos < start + k]
  p[is.short & !in.stretch, revenue := 0]
  p[is.short & in.stretch, scale.fit := mean(revenue) / mean(fishery.series), by = pid]
  p[, `:=`(
    swap.fit = fifelse(is.short, fifelse(in.stretch, fishery.series * scale.fit, 0), fishery.series * scale.full),
    swap.orc = fifelse(is.short & !in.stretch, 0, fishery.series * scale.full)
  )]
  pu <- p[, .(R = sum(revenue), P.fit = sum(swap.fit), P.orc = sum(swap.orc), y.short = sum(revenue[is.short])),
          by = .(pid, Batch.Year)][
    , .(CV = sd(R) / mean(R), CV.fit = sd(P.fit) / mean(P.fit), CV.orc = sd(P.orc) / mean(P.orc),
        omega.short = sum(y.short) / sum(R)), by = pid]
  pu <- merge(pu, combos[, .(pid, n.years, k)], by = "pid")
  pu[, loss := log(CV.fit / CV.orc)]
  pu <- pu[is.finite(loss) & is.finite(CV)]

  table <- pu[, .(
    n.pseudo      = .N,
    geo.own.split = exp(mean(log(CV / CV.fit))),
    geo.own.true  = exp(mean(log(CV / CV.orc))),
    mean.loss     = mean(loss),
    mean.omega    = mean(omega.short),
    loss.per.weight = mean(loss) / mean(omega.short)
  ), by = .(n.years, k)]
  setorder(table, n.years, k)
  # Lookup for every stretch length a unit can have. A fishery fished in all n
  # years has no bias, and one fished in no year carries no revenue weight.
  lookup <- rbindlist(lapply(sort(unique(units$n.years)), function(n) data.table(n.years = n, k = 0:n)))
  lookup <- merge(lookup, table[, .(n.years, k, loss.per.weight)], by = c("n.years", "k"), all.x = TRUE)
  lookup[k == 0 | k == n.years, loss.per.weight := 0]
  list(table = table, lookup = lookup)
}

cv_decompose_owner <- function(unit_years, unit_cols, label, placebo = FALSE) {
  unit_years <- as.data.table(unit_years)[, c(unit_cols, "Batch.Year", "owner.year.rev"), with = FALSE]

  # Every fishery the unit has nonzero revenue in during its own active years
  own <- merge(unit_years[, c(unit_cols, "Batch.Year"), with = FALSE], fishery_revenue_rows_owner,
               by = c("File.Number", "Batch.Year"), allow.cartesian = TRUE)
  portfolio <- unique(own[, c(unit_cols, "Fishery"), with = FALSE])

  # One row per unit, portfolio fishery and active year, zero-filled
  grid <- merge(portfolio, unit_years, by = unit_cols, allow.cartesian = TRUE)
  grid <- merge(grid, own[, c(unit_cols, "Batch.Year", "Fishery", "revenue", "fished"), with = FALSE],
                by = c(unit_cols, "Batch.Year", "Fishery"), all.x = TRUE)
  grid[is.na(revenue), `:=`(revenue = 0, fished = FALSE)]

  # Fleet series, built exactly as in 14_ Section 2 (closures as 0,
  # leave-one-out when the owner fished j alongside others, the full mean when
  # it was the only one)
  grid <- merge(grid, fleet_stats_owner, by = c("Batch.Year", "Fishery"), all.x = TRUE)
  grid[, loo.fallback := fished & !is.na(n_active) & n_active == 1]
  grid[, fishery.series := fcase(
    is.na(fleet_mean_revenue), 0,
    fished & n_active > 1, (fleet_mean_revenue * n_active - revenue) / (n_active - 1),
    default = fleet_mean_revenue
  )]

  # The fishery rows must add up to R_it in every unit-year
  year_check <- grid[, .(sum.y = sum(revenue), R = owner.year.rev[1]), by = c(unit_cols, "Batch.Year")]
  max_rel_gap <- year_check[, max(abs(sum.y - R) / R)]

  by_fishery <- grid[, .(
    mean.y     = mean(revenue),
    mean.f     = mean(fishery.series),
    sd.f       = sd(fishery.series),
    n.fallback = sum(loo.fallback),
    n.years    = .N
  ), by = c(unit_cols, "Fishery")]
  fished_years <- grid[fished == TRUE, .(
    n.fished     = .N,
    mean.y.a     = mean(revenue),
    mean.f.a     = mean(fishery.series),
    log.n.active = mean(log(n_active))
  ), by = c(unit_cols, "Fishery")]
  by_fishery <- merge(by_fishery, fished_years, by = c(unit_cols, "Fishery"), all.x = TRUE)
  by_fishery[is.na(n.fished), n.fished := 0L]

  totals <- unit_years[, .(mean.R = mean(owner.year.rev), sd.R = sd(owner.year.rev), n.years = .N),
                       by = unit_cols]
  by_fishery <- merge(by_fishery, totals[, c(unit_cols, "mean.R"), with = FALSE], by = unit_cols)
  # Dividing the top and bottom of omega by the number of years turns the
  # ratio of sums into this ratio of means
  by_fishery[, omega.pos := pmax(mean.y, 0) / mean.R]
  by_fishery[, `:=`(
    fleet.term      = fifelse(omega.pos > 0, omega.pos * sd.f / mean.f, 0),
    fallback.weight = omega.pos * n.fallback / n.years
  )]

  units <- by_fishery[, .(
    U.fleet         = sum(fleet.term),
    weight.1yr      = sum(omega.pos[n.fished == 1]),
    weight.2yr      = sum(omega.pos[n.fished == 2]),
    weight.3yr      = sum(omega.pos[n.fished == 3]),
    no.gaps         = all(n.fished == n.years),
    n.fisheries     = .N,
    fallback.weight = sum(fallback.weight)
  ), by = unit_cols]

  # Fleet-swapped series. In each year the unit fished j, its revenue there is
  # replaced by the fleet series, scaled so that its mean over those years is
  # the unit's own. Every other row is kept as it is.
  swap <- merge(grid[, c(unit_cols, "Batch.Year", "Fishery", "revenue", "fished", "fishery.series"), with = FALSE],
                fished_years[, c(unit_cols, "Fishery", "mean.y.a", "mean.f.a"), with = FALSE],
                by = c(unit_cols, "Fishery"), all.x = TRUE)
  swap[, can.swap := fished & !is.na(mean.f.a) & mean.f.a > 0]
  swap[, revenue.swap := fifelse(can.swap, fishery.series * mean.y.a / mean.f.a, revenue)]
  n_not_swapped <- swap[fished & !can.swap, .N]
  swap_units <- swap[, .(R.swap = sum(revenue.swap), R = sum(revenue)), by = c(unit_cols, "Batch.Year")][
    , .(CV.swap = sd(R.swap) / mean(R.swap), swap.mean.gap = abs(mean(R.swap) / mean(R) - 1)),
    by = unit_cols]

  # Fleet size behind the unit's fleet series (Section 9), the revenue-weighted
  # mean over its fisheries of the log number of active owners in the years it
  # fished each one (the owner itself included)
  fleet_size <- by_fishery[n.fished > 0 & omega.pos > 0,
                           .(log.fleet.size = sum(omega.pos * log.n.active) / sum(omega.pos)),
                           by = unit_cols]

  units <- merge(totals, units, by = unit_cols)
  units <- merge(units, swap_units, by = unit_cols, all.x = TRUE)
  units <- merge(units, fleet_size, by = unit_cols, all.x = TRUE)
  units[, CV := sd.R / mean.R]

  # Placebo check and the bias it predicts for each unit, the sum over the
  # unit's fisheries of revenue weight times the placebo bias per unit of
  # weight for that fishery's stretch length
  placebo_out <- NULL
  units[, own.loss.pred := NA_real_]
  if (placebo) {
    placebo_out <- placebo_short_stretches(grid, units, unit_cols)
  }
  if (!is.null(placebo_out)) {
    pred <- merge(by_fishery[omega.pos > 0, c(unit_cols, "n.years", "n.fished", "omega.pos"), with = FALSE],
                  placebo_out$lookup, by.x = c("n.years", "n.fished"), by.y = c("n.years", "k"), all.x = TRUE)
    pred <- pred[, .(own.loss.pred = sum(omega.pos * loss.per.weight)), by = unit_cols]
    units[, own.loss.pred := NULL]
    units <- merge(units, pred, by = unit_cols, all.x = TRUE)
  }

  out <- as_tibble(units) %>%
    mutate(
      log.cv    = log(CV),
      p.fishery = log(U.fleet),
      p.pattern = log(CV.swap / U.fleet),
      p.own     = log(CV / CV.swap)
    ) %>%
    select(all_of(unit_cols), n.years, n.fisheries, CV, U.fleet, CV.swap, log.cv, all_of(names(PIECES)),
           weight.1yr, weight.2yr, weight.3yr, no.gaps, fallback.weight, log.fleet.size, own.loss.pred)

  nogap_multi <- out %>% filter(no.gaps, n.fisheries > 1)
  cat("\n===== CV decomposition,", label, "=====\n")
  cat("Units", nrow(units), " unit-fishery rows", nrow(by_fishery), "\n")
  cat("Max relative gap between summed fishery revenue and owner.year.rev (should be about 0)",
      signif(max_rel_gap, 3), "\n")
  cat("Fleet-swapped series, max relative gap between its mean and the unit's own (should be about 0)",
      signif(max(units$swap.mean.gap, na.rm = TRUE), 3),
      " fished unit-fishery-years left unswapped because the fleet mean was not positive", n_not_swapped, "\n")
  cat("Max pattern factor among multi-fishery units with no gaps (must not exceed 1)",
      signif(if (nrow(nogap_multi)) max(exp(nogap_multi$p.pattern), na.rm = TRUE) else NA, 6),
      " units", nrow(nogap_multi), "\n")
  cat("Mean revenue weight on fisheries fished in one year", round(mean(units$weight.1yr), 4),
      " in two years", round(mean(units$weight.2yr), 4), " in three years", round(mean(units$weight.3yr), 4), "\n")
  cat("Mean revenue weight on fishery-years where the owner was the only participant",
      "(leave-one-out fallback)", round(mean(units$fallback.weight), 4),
      " share of units with any", round(mean(units$fallback.weight > 0), 4), "\n")

  list(units = out, placebo = if (is.null(placebo_out)) NULL else placebo_out$table)
}

# Keeps a unit only if every piece is finite, and counts what went, for all
# units and for multi-fishery units alone
keep_finite_units <- function(df, specialist_col, grain) {
  df <- df %>% mutate(ok = is.finite(log.cv) & is.finite(p.fishery) & is.finite(p.pattern) & is.finite(p.own))
  dropped <- bind_rows(
    df %>% mutate(subset = "all"),
    df %>% filter(!.data[[specialist_col]]) %>% mutate(subset = "multi")
  ) %>%
    group_by(subset) %>%
    summarise(n.units.before = n(), n.dropped = sum(!ok), .groups = "drop") %>%
    mutate(grain = grain)
  cat(grain, "units dropped for a non-finite piece\n")
  print(dropped)
  list(data = df %>% filter(ok) %>% select(-ok), dropped = dropped)
}

# ============================================================================
# 3. Lifetime grain, the same sample as Table 4 (owner)
# ============================================================================

active_owner_years <- owner_year %>%
  filter(owner.year.rev > 0) %>%
  select(File.Number, Batch.Year, owner.year.rev)

n_fisheries_fished_owner <- owner_mean_share %>%
  count(File.Number, name = "n.fisheries.fished")

owner_analysis <- owner_summary %>%
  filter(meets.min.years, is.finite(rev.cv), !is.na(prime.fishery)) %>%
  left_join(n_fisheries_fished_owner, by = "File.Number") %>%
  mutate(is.specialist = n.fisheries.fished == 1) %>%
  select(File.Number, rev.cv, H_LR, Phi, is.specialist, prime.fishery)

cv_decomp_owner_lifetime <- cv_decompose_owner(
  active_owner_years %>% semi_join(owner_analysis, by = "File.Number"),
  "File.Number", "owner lifetime"
)$units %>%
  inner_join(owner_analysis, by = "File.Number")

cat("Max |CV - rev.cv| against owner_summary (should be about 0)",
    signif(max(abs(cv_decomp_owner_lifetime$CV - cv_decomp_owner_lifetime$rev.cv)), 3), "\n")
cat("Specialists with a pattern factor of 1 (should be about 1)",
    round(mean(abs(cv_decomp_owner_lifetime$p.pattern[cv_decomp_owner_lifetime$is.specialist]) < 1e-9), 4), "\n")

lifetime_kept <- keep_finite_units(cv_decomp_owner_lifetime, "is.specialist", "lifetime")
cv_decomp_owner_lifetime <- lifetime_kept$data

# ============================================================================
# 4. Rolling grain, the same sample as Table 4-rolling (owner)
# ============================================================================

owner_analysis.rolling <- owner_window_summary.rolling %>%
  filter(is.finite(rev.cv)) %>%
  select(File.Number, window.start, rev.cv, H_LR, Phi, is.specialist.window, prime.fishery.window)

rolling_raw_owner <- cv_decompose_owner(
  owner_year_window_eligible.rolling %>%
    semi_join(owner_analysis.rolling, by = c("File.Number", "window.start")),
  c("File.Number", "window.start"), "owner rolling", placebo = TRUE
)
placebo_tbl_owner <- rolling_raw_owner$placebo
cv_decomp_owner.rolling <- rolling_raw_owner$units %>%
  inner_join(owner_analysis.rolling, by = c("File.Number", "window.start"))
rm(rolling_raw_owner)

cat("Max |CV - rev.cv| against owner_window_summary.rolling (should be about 0)",
    signif(max(abs(cv_decomp_owner.rolling$CV - cv_decomp_owner.rolling$rev.cv)), 3), "\n")
cat("Window specialists with a pattern factor of 1 (should be about 1)",
    round(mean(abs(cv_decomp_owner.rolling$p.pattern[cv_decomp_owner.rolling$is.specialist.window]) < 1e-9), 4),
    "\n")

rolling_kept <- keep_finite_units(cv_decomp_owner.rolling, "is.specialist.window", "rolling")
cv_decomp_owner.rolling <- rolling_kept$data

dropped_tbl_owner <- bind_rows(lifetime_kept$dropped, rolling_kept$dropped)

# ============================================================================
# 5. Variance shares and typical sizes
# ============================================================================
#
# The same five columns as 14_, with an owner fixed effect in place of the
# vessel one. Each piece is regressed on log CV alone, so the three slopes
# add up to 1.

variance_shares <- function(data, column, fe, vcov_spec) {
  rhs <- if (is.null(fe)) "log.cv" else paste("log.cv |", fe)
  map_dfr(names(PIECES), function(p) {
    m <- feols(as.formula(paste(p, "~", rhs)), data = data, vcov = vcov_spec)
    tibble(column = column, piece = p, piece.label = PIECES[[p]],
           share = unname(coef(m)["log.cv"]), se = unname(se(m)["log.cv"]), n = nobs(m))
  })
}

lifetime_multi_owner <- cv_decomp_owner_lifetime %>% filter(!is.specialist)
rolling_multi_owner  <- cv_decomp_owner.rolling %>% filter(!is.specialist.window)
twoway_cluster_owner <- ~File.Number + window.start

decomp_columns <- list(
  list(column = "Lifetime, multi", data = lifetime_multi_owner, fe = NULL,
       vcov = "hetero", fe.label = "None", grain = "lifetime", subset = "multi"),
  list(column = "Lifetime, all", data = cv_decomp_owner_lifetime, fe = NULL,
       vcov = "hetero", fe.label = "None", grain = "lifetime", subset = "all"),
  list(column = "Rolling, multi", data = rolling_multi_owner, fe = "window.start",
       vcov = twoway_cluster_owner, fe.label = "Window", grain = "rolling", subset = "multi"),
  list(column = "Rolling, all", data = cv_decomp_owner.rolling, fe = "window.start",
       vcov = twoway_cluster_owner, fe.label = "Window", grain = "rolling", subset = "all"),
  list(column = "Rolling, multi, owner FE", data = rolling_multi_owner, fe = "File.Number + window.start",
       vcov = twoway_cluster_owner, fe.label = "Owner and window", grain = "rolling", subset = "multi")
)

shares_tbl_owner <- map_dfr(decomp_columns, ~ variance_shares(.x$data, .x$column, .x$fe, .x$vcov))

# Typical size of each factor. The geometric means multiply out to the
# geometric mean of realized CV exactly, because the logs add. Specialists sit
# at a pattern factor of exactly 1, which rounding can put on either side of 1,
# so "above 1" and "below 1" use a small tolerance.
geo_means_tbl_owner <- map_dfr(decomp_columns, function(cl) {
  cl$data %>%
    summarise(
      geo.cv                 = exp(mean(log.cv)),
      geo.U.fleet            = exp(mean(p.fishery)),
      geo.pattern            = exp(mean(p.pattern)),
      geo.own                = exp(mean(p.own)),
      share.pattern.above.1  = mean(p.pattern > 1e-9),
      share.own.below.1      = mean(p.own < -1e-9)
    ) %>%
    mutate(column = cl$column, fixed.effects = cl$fe.label)
})

print(shares_tbl_owner %>% select(column, piece.label, share, se, n), n = Inf, width = Inf)
cat("Sum of the shares by column (must be 1)\n")
print(shares_tbl_owner %>% group_by(column) %>% summarise(sum.share = sum(share), .groups = "drop"))
print(geo_means_tbl_owner, width = Inf)

write.csv(shares_tbl_owner %>% left_join(geo_means_tbl_owner, by = "column"),
          file.path(table_dir, "cv_decomposition_shares_owner.csv"), row.names = FALSE)
cat("Wrote cv_decomposition_shares_owner.csv\n")

# ============================================================================
# 6. LaTeX table
# ============================================================================

column_order <- map_chr(decomp_columns, "column")

cv_decomp_table_owner <- bind_rows(
  shares_tbl_owner %>%
    transmute(column, Statistic = paste0("Share, ", tolower(substr(piece.label, 1, 1)), substring(piece.label, 2)),
              cell = sprintf("%.3f (%.3f)", share, se)),
  shares_tbl_owner %>%
    group_by(column) %>%
    summarise(cell = sprintf("%.3f", sum(share)), .groups = "drop") %>%
    mutate(Statistic = "Sum of shares"),
  geo_means_tbl_owner %>%
    transmute(
      column,
      `Geometric mean, realized CV`               = sprintf("%.3f", geo.cv),
      `Geometric mean, fishery riskiness`         = sprintf("%.3f", geo.U.fleet),
      `Geometric mean, pattern of active years`   = sprintf("%.3f", geo.pattern),
      `Geometric mean, owner's own volatility`    = sprintf("%.3f", geo.own),
      `Share with the pattern factor above 1`     = sprintf("%.3f", share.pattern.above.1),
      `Share with the owner's own factor below 1` = sprintf("%.3f", share.own.below.1),
      `Fixed effects`                              = fixed.effects
    ) %>%
    pivot_longer(-column, names_to = "Statistic", values_to = "cell"),
  shares_tbl_owner %>%
    distinct(column, n) %>%
    transmute(column, Statistic = "Observations", cell = formatC(n, format = "d", big.mark = ","))
) %>%
  mutate(Statistic = factor(Statistic, levels = unique(Statistic))) %>%
  pivot_wider(names_from = column, values_from = cell) %>%
  mutate(Statistic = as.character(Statistic)) %>%
  select(Statistic, all_of(column_order))

print(xtable(
  cv_decomp_table_owner,
  caption = paste(
    "Owner revenue CV as the product of fishery riskiness, the pattern of active years and the",
    "owner's own volatility. The share rows give each factor's share of the variance in log CV",
    "after removing the listed fixed effects, with standard errors in parentheses",
    "(heteroskedasticity-robust for lifetime, clustered on owner and window for rolling). The",
    "geometric means multiply to the geometric mean of realized CV."
  ),
  label = "tab:ch3-cv-decomposition-owner",
  align = c("l", "l", rep("r", length(column_order)))
),
file = file.path(table_dir, "table_cv_decomposition_owner.tex"),
include.rownames = FALSE, size = "\\small")

cat("Wrote table_cv_decomposition_owner.tex\n")

# ============================================================================
# 7. Placebo check for luck that lasts a whole stretch
# ============================================================================
#
# placebo_tbl_owner (rolling grain) gives, by window length n and stretch
# length k, the owner's own factor as the split measures it and as it would be
# with the owner's normal level known (geometric means over pseudo-units), the
# gap in logs (mean.loss) and that gap per unit of the shortened fishery's
# revenue weight. Applying the last to each owner-window's real stretch lengths
# gives own.loss.pred, the part of its log owner's own factor that the split is
# likely to have moved into the pattern factor. Section 8 adds it back by Phi
# bin.

cat("\n===== Placebo check, pseudo-units built from rolling multi-fishery owner-windows with no gaps =====\n")
if (is.null(placebo_tbl_owner)) {
  cat("No multi-fishery owner-window fished every fishery in every year, so there is no placebo\n")
} else {
  print(placebo_tbl_owner, nrows = Inf)
  write.csv(placebo_tbl_owner, file.path(table_dir, "cv_decomposition_placebo_owner.csv"), row.names = FALSE)
  cat("Wrote cv_decomposition_placebo_owner.csv\n")
  pl <- rolling_multi_owner %>% filter(is.finite(own.loss.pred))
  cat("Rolling multi-fishery owner-windows with a predicted bias", nrow(pl), "of", nrow(rolling_multi_owner), "\n")
  cat("Geometric mean owner's own factor, as measured", round(exp(mean(pl$p.own)), 3),
      " with the predicted bias added back", round(exp(mean(pl$p.own + pl$own.loss.pred)), 3), "\n")
  cat("Geometric mean pattern factor, as measured", round(exp(mean(pl$p.pattern)), 3),
      " with the predicted bias taken out", round(exp(mean(pl$p.pattern - pl$own.loss.pred)), 3), "\n")
}

# ============================================================================
# 8. The factors by Phi bin
# ============================================================================
#
# Same binning and two-stage averaging as 14_ Section 6, with owners in place
# of vessels. The rolling grain also carries the placebo bias and the revenue
# weight on fisheries fished in one, two and three years.

N_DECOMP_BINS <- 8
decomp_vars <- c("log.cv", names(PIECES))

two_stage_piece_summary <- function(df, vars = decomp_vars) {
  owner_means <- df %>%
    group_by(File.Number) %>%
    summarise(across(all_of(vars), mean), .groups = "drop")
  out <- tibble(n = nrow(df), n.owners = nrow(owner_means), mean.Phi = mean(df$Phi))
  for (v in vars) {
    out[[paste0(v, ".mean")]] <- mean(owner_means[[v]])
    out[[paste0(v, ".se")]]   <- sd(owner_means[[v]]) / sqrt(nrow(owner_means))
  }
  out
}

pieces_by_phi <- function(data, specialist_col, grain, vars) {
  data <- data %>% filter(if_all(all_of(vars), is.finite))
  specialists <- data %>%
    filter(.data[[specialist_col]]) %>%
    two_stage_piece_summary(vars) %>%
    mutate(bin.label = "Specialists", bin.order = 0)
  multi <- data %>%
    filter(!.data[[specialist_col]]) %>%
    mutate(phi.bin = ntile(Phi, N_DECOMP_BINS)) %>%
    group_by(phi.bin) %>%
    group_modify(~ two_stage_piece_summary(.x, vars)) %>%
    ungroup() %>%
    mutate(bin.label = paste0("Q", phi.bin), bin.order = phi.bin) %>%
    select(-phi.bin)
  bind_rows(specialists, multi) %>%
    mutate(grain = grain) %>%
    relocate(grain, bin.label, bin.order)
}

rolling_phi_vars <- c(decomp_vars, "weight.1yr", "weight.2yr", "weight.3yr")
if (!is.null(placebo_tbl_owner)) rolling_phi_vars <- c(rolling_phi_vars, "own.loss.pred")

cv_decomp_owner_by_phi <- bind_rows(
  pieces_by_phi(cv_decomp_owner_lifetime, "is.specialist", "lifetime", decomp_vars),
  pieces_by_phi(cv_decomp_owner.rolling, "is.specialist.window", "rolling", rolling_phi_vars)
)

print(cv_decomp_owner_by_phi %>%
        mutate(across(all_of(paste0(decomp_vars, ".mean")), exp, .names = "geo.{.col}")) %>%
        select(grain, bin.label, n, mean.Phi, starts_with("geo.")),
      n = Inf, width = Inf)

if ("own.loss.pred.mean" %in% names(cv_decomp_owner_by_phi)) {
  cat("Rolling bins, revenue weight in short stretches and the factors with the placebo bias moved back\n")
  print(cv_decomp_owner_by_phi %>%
          filter(grain == "rolling") %>%
          transmute(bin.label, weight.1yr = weight.1yr.mean, weight.2yr = weight.2yr.mean,
                    weight.3yr = weight.3yr.mean,
                    geo.pattern = exp(p.pattern.mean), geo.pattern.adj = exp(p.pattern.mean - own.loss.pred.mean),
                    geo.own = exp(p.own.mean), geo.own.adj = exp(p.own.mean + own.loss.pred.mean)),
        n = Inf, width = Inf)
}

write.csv(cv_decomp_owner_by_phi, file.path(table_dir, "cv_decomposition_by_phi_owner.csv"), row.names = FALSE)
cat("Wrote cv_decomposition_by_phi_owner.csv\n")

# Figure, rolling grain, one panel per quantity. The dashed line at 1 marks
# no effect for the two ratio factors.

# Plotmath strings, parsed by label_parsed in facet_wrap below, so the panel
# titles use the writeup's notation (U^fleet, CV^scaled)
FACET_LABELS <- c(
  "Realized~CV",
  "Fishery~riskiness~(italic(U)^fleet)",
  "Pattern~of~active~years~(CV^scaled/italic(U)^fleet)",
  "Owner*\"'s\"~own~volatility~(CV/CV^scaled)"
)

fig_decomp_data <- cv_decomp_owner_by_phi %>%
  filter(grain == "rolling") %>%
  select(bin.label, bin.order, all_of(paste0(decomp_vars, ".mean")), all_of(paste0(decomp_vars, ".se"))) %>%
  pivot_longer(-c(bin.label, bin.order), names_to = c("quantity", ".value"),
               names_pattern = "(.*)\\.(mean|se)$") %>%
  mutate(
    geo = exp(mean),
    lo  = exp(mean - 1.96 * se),
    hi  = exp(mean + 1.96 * se),
    quantity = factor(quantity, levels = decomp_vars, labels = FACET_LABELS),
    bin.label = factor(bin.label, levels = c("Specialists", paste0("Q", seq_len(N_DECOMP_BINS))),
                       labels = c("Specialists", paste0("Q", seq_len(N_DECOMP_BINS)))),
    is.specialist.bin = bin.order == 0
  )

ref_lines <- tibble(quantity = factor(FACET_LABELS[3:4], levels = FACET_LABELS), y = 1)

figure_cv_decomp_owner <- fig_decomp_data %>%
  ggplot(aes(x = bin.label, y = geo)) +
  geom_hline(data = ref_lines, aes(yintercept = y), linetype = "dashed", color = "gray60",
             inherit.aes = FALSE) +
  geom_line(data = fig_decomp_data %>% filter(!is.specialist.bin), aes(group = 1), color = "#2a78d6") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, color = "#2a78d6") +
  geom_point(size = 2.2, color = "#2a78d6") +
  # The line layer has no specialists and would otherwise set the x order,
  # pushing the specialist point to the far right
  scale_x_discrete(limits = levels(fig_decomp_data$bin.label)) +
  facet_wrap(~quantity, ncol = 2, scales = "free_y", labeller = label_parsed) +
  labs(
    title = expression("Realized CV and its three factors, by bin of" ~ Phi),
    subtitle = "Rolling owner-windows, geometric means with two-stage owner-clustered 95% CIs",
    x = expression("Share instability" ~ (Phi) * ", specialists" ~ (Phi == 0) ~ "then increasing bins"),
    y = "Geometric mean"
  ) +
  theme_minimal()

ggsave(file.path(figure_dir, "figure_cv_decomposition_by_phi_rolling_owner.png"),
       figure_cv_decomp_owner, width = 10, height = 7, dpi = 300)

cat("Wrote figure_cv_decomposition_by_phi_rolling_owner.png\n")

# ============================================================================
# 9. Fleet size
# ============================================================================
#
# log.fleet.size is the revenue-weighted mean log number of active owners
# behind the unit's fleet series. An average over few owners moves more, which
# raises fishery riskiness and could lower the owner's own factor for reasons
# that have nothing to do with the owner.

fs <- rolling_multi_owner %>% filter(is.finite(log.fleet.size))
cat("\n===== Fleet size, rolling multi-fishery owner-windows =====\n")
cat("Correlation of log fleet size with fishery riskiness", round(cor(fs$log.fleet.size, fs$p.fishery), 3),
    " with the pattern factor", round(cor(fs$log.fleet.size, fs$p.pattern), 3),
    " with the owner's own factor", round(cor(fs$log.fleet.size, fs$p.own), 3), "\n")
fleet_size_tbl_owner <- fs %>%
  mutate(size.bin = ntile(log.fleet.size, 5)) %>%
  group_by(size.bin) %>%
  summarise(
    n               = n(),
    geo.fleet.size  = exp(mean(log.fleet.size)),
    geo.cv          = exp(mean(log.cv)),
    geo.U.fleet     = exp(mean(p.fishery)),
    geo.pattern     = exp(mean(p.pattern)),
    geo.own         = exp(mean(p.own)),
    .groups = "drop"
  )
print(fleet_size_tbl_owner, width = Inf)
write.csv(fleet_size_tbl_owner, file.path(table_dir, "cv_decomposition_fleet_size_owner.csv"), row.names = FALSE)
cat("Wrote cv_decomposition_fleet_size_owner.csv\n")

# ============================================================================
# 10. Save
# ============================================================================

cv_decomp_owner_path <- file.path(intermediate_dir, "ch3_cv_decomposition_owner.rdata")
save(cv_decomp_owner_lifetime, cv_decomp_owner.rolling, shares_tbl_owner, geo_means_tbl_owner,
     dropped_tbl_owner, cv_decomp_owner_by_phi, placebo_tbl_owner, fleet_size_tbl_owner,
     file = cv_decomp_owner_path)
cat("Saved owner CV decomposition objects to", cv_decomp_owner_path, "\n")
