# Chapter 3 empirical pipeline, Table 4-rolling with Phi split into the part
# that comes from shocks to a fixed portfolio and the part that comes from
# the vessel moving its days, vessel grain
#
# THE QUESTION. Table 4-rolling finds that CV moves about three times as much
# with Phi as with H_LR per unit, and that Phi carries about two-fifths of the
# conventional slope by the FWL split (00_setup.R, fwl_point). Phi is built
# from revenue shares, and a revenue share can move for two reasons. The
# vessel can move days between fisheries, or a fishery's revenue per day can
# rise or fall while the days stay put (prices, catch rates, season length).
# Chapter 2 shows that the second channel alone can give Phi a large
# coefficient with no reallocation at all (phi_share_check.py in the repo
# root). So the Phi coefficient by itself does not tell the two apart. This script splits Phi
# two ways and asks which piece carries the coefficient.
#
# PANEL A, PREDICTED BUY-AND-HOLD SPLIT. 12c_ builds Phi.BH, the Phi a vessel
# would have had if it kept its window-average days in each fishery of its
# fixed portfolio J* and earned the fleet's per-day rate (times its own usual
# ratio to the fleet) in each year. It also builds Phi.matched, realized Phi
# on exactly the same fishery-year cells. Realized Phi then splits into three
# parts that add up exactly,
#
#   Phi = Phi.BH + Phi.gap.matched + Phi.outside
#
#   Phi.BH           fleet per-day shocks passing through fixed days
#   Phi.gap.matched  Phi.matched - Phi.BH, what the vessel's own days and its
#                    own per-day luck against the fleet add on the same cells
#   Phi.outside      Phi - Phi.matched, fisheries outside J* (fished in fewer
#                    than 3 window years) and years that fail 12c_'s
#                    coverage floor
#
# Only vessel-windows with at least two J* fisheries are used, because a
# single J* fishery forces Phi.BH to 0 (the same filter 13c_ uses).
#
# PANEL B, DAYS-FISHED SPLIT. For each vessel-window, revenue in fishery j and
# year t is replaced by days_ijt times the vessel's own window-average revenue
# per day in j (total window revenue in j over total window days in j).
# Shares built from that only move when days move. Phi.days is the Phi of
# those shares and Phi.rate = Phi.clean - Phi.days is what changes in revenue
# per day add on top, where Phi.clean is Phi rebuilt from 12c_'s cleaned
# revenue on the same cells (how closely it tracks Table 4's Phi is printed).
# Phi.rate can be negative, for example when a vessel needs more days to fill
# a quota in a year of low catch rates, so its days share rises while its
# revenue share does not. The season-adjusted version divides days by the
# fleet's mean days per active vessel in that fishery and year (leaving the
# vessel out, with at least PHI_CH_MIN_OTHER_VESSELS others), so a season that
# is shorter for everyone does not count as the vessel moving effort. A
# fishery-window with any year below that floor keeps raw days. Both versions
# keep each fishery's window revenue total and only change how that total is
# spread across the years.
#
# THE MODELS. Multi-fishery vessel-windows with a finite revenue CV, Table
# 4-rolling's fixed effects (primary fishery and window start year) and its
# two-way clustering (vessel and window start year).
#   Panel A (at least two J* fisheries, Phi.BH and Phi.matched defined)
#     (1) H_LR + Phi, Table 4's model on this sample
#     (2) H_LR + Phi.BH + Phi.gap.matched + Phi.outside
#     (3) and (4) the same on windows where J* covers at least
#         PHI_CH_MIN_COVERAGE of realized revenue (coverage.BH), so
#         Phi.outside is small
#   Panel B (Phi rebuilt from days and cleaned revenue)
#     (5) H_LR + Phi, both rebuilt from cleaned revenue
#     (6) H_LR + Phi.days + Phi.rate, raw days
#     (7) the same with season-adjusted days
# Each split column also reports a test that its two main pieces have the
# same coefficient (Phi.BH against Phi.gap.matched, Phi.days against
# Phi.rate). Standardized coefficients go to the console and the summary CSV
# as per-SD comparisons only. Their ratio is not a share of anything. The FWL
# split of the Phi coefficient across the parts is in
# table4_phi_channels_fwl_rolling.csv.
#
# HOW TO READ IT. If the coefficient sits mostly on Phi.gap.matched and
# Phi.days, the "reallocation adds instability" reading of Table 4 holds. If
# it sits on Phi.BH and Phi.rate, the Table 4 Phi result is mostly shocks
# passing through a portfolio that did not move. Equal coefficients mean
# Table 4 cannot tell the channels apart. There are three limits. First,
# Phi.gap.matched still includes the vessel's own per-day luck. Second, days
# respond to catch rates in quota fisheries, so not every change in days is
# a choice to move between fisheries. Third, get.trip() counts a trip's full
# length toward every fishery landed on that trip (12b_ Section 1), so days
# overstate effort in fisheries that share trips.
#
# Vessel grain only, because 12c_ is vessel grain only. Reads intermediate
# data/ch3_rolling.rdata (01b_) and intermediate
# data/ch3_predicted_bh_phi.rdata (12c_, run after the change that also saves
# vessel_fishery_year_bh.rolling). Writes table4_phi_channels_rolling.tex and
# table4_phi_channels_summary_rolling.csv (coefficients only, safe to bring
# off the server).

source("code/empirical_pipeline/00_setup.R")
source("code/empirical_pipeline/rolling_periods/00b_rolling_periods.R")

load(file.path(intermediate_dir, "ch3_rolling.rdata"))
load(file.path(intermediate_dir, "ch3_predicted_bh_phi.rdata"))
if (!exists("vessel_fishery_year_bh.rolling")) {
  stop("intermediate data/ch3_predicted_bh_phi.rdata has no vessel_fishery_year_bh.rolling. ",
       "Rerun 12c_predicted_bh_phi_rolling.R (it now saves that table), then this script.")
}

# Same leave-one-out floor as 12c_'s BH_MIN_OTHER_ACTIVE_VESSELS
PHI_CH_MIN_OTHER_VESSELS <- 5
# Panel A subsample where J* covers nearly all realized revenue
PHI_CH_MIN_COVERAGE <- 0.9

keys <- c("Vessel.ADFG.Number", "window.start")

# Table 4-rolling's own main-text sample (05b_ Section 1)
table4_sample <- vessel_window_summary.rolling %>%
  filter(is.finite(rev.cv), !is.specialist.window) %>%
  select(all_of(keys), rev.cv, H_LR, Phi, prime.fishery.window)
cat("Multi-fishery vessel-windows in Table 4-rolling -", nrow(table4_sample), "\n")

# ============================================================================
# 1. Panel A, the predicted buy-and-hold split
# ============================================================================

panel_a <- table4_sample %>%
  inner_join(predicted_bh_phi_vessel_window.rolling %>%
               select(all_of(keys), n.fisheries.J.star, Phi.BH, Phi.matched, coverage.BH),
             by = keys) %>%
  filter(n.fisheries.J.star >= 2, is.finite(Phi.BH), is.finite(Phi.matched)) %>%
  mutate(Phi.gap.matched = Phi.matched - Phi.BH,
         Phi.outside     = Phi - Phi.matched)
panel_a_cov <- panel_a %>% filter(coverage.BH >= PHI_CH_MIN_COVERAGE)

describe_split <- function(d, pieces, total, label) {
  cat("\n", label, "- vessel-windows", nrow(d), "\n")
  means <- sapply(c(total, pieces), function(v) mean(d[[v]]))
  cat("  Means -", paste(names(means), round(means, 4), sep = " ", collapse = ", "), "\n")
  cat("  Each piece's mean as a share of mean", total, "-",
      paste(pieces, round(means[pieces] / means[[total]], 3), sep = " ", collapse = ", "), "\n")
  cat("  Correlations among H_LR, the total and the pieces\n")
  print(round(cor(d[, c("H_LR", total, pieces)]), 3))
}

cat("\n===== Panel A, predicted buy-and-hold split =====\n")
cat("Kept from Table 4-rolling's sample (at least two J* fisheries, Phi.BH and Phi.matched defined) -",
    nrow(panel_a), "of", nrow(table4_sample), "\n")
describe_split(panel_a, c("Phi.BH", "Phi.gap.matched", "Phi.outside"), "Phi", "All panel A windows")
describe_split(panel_a_cov, c("Phi.BH", "Phi.gap.matched", "Phi.outside"), "Phi",
               paste("Windows with coverage.BH >=", PHI_CH_MIN_COVERAGE))

# ============================================================================
# 2. Panel B, Phi rebuilt from days fished
# ============================================================================
#
# Built on the same active years as 01b_'s H_bar and H_LR
# (vessel_year_window_eligible.rolling) and with the same shortcut (H_bar is
# the mean over those years of the yearly sum of squared shares, H_LR squares
# each fishery's summed share over the number of years). A function so the
# construction can be checked on made-up data off the server.

phi_from_days <- function(fishery_years, window_years, min_other) {
  vfy <- fishery_years %>%
    transmute(Vessel.ADFG.Number, Batch.Year, Fishery,
              days = fishing.days, rev = pmax(revenue.clean, 0))

  # The fleet's mean days per active vessel, leaving the vessel out
  fleet_days <- vfy %>%
    filter(days > 0) %>%
    group_by(Fishery, Batch.Year) %>%
    summarise(fleet.days = sum(days), fleet.n = n(), .groups = "drop")

  cells <- vfy %>%
    filter(days > 0 | rev > 0) %>%
    inner_join(window_years %>% select(Vessel.ADFG.Number, Batch.Year, window.start),
               by = c("Vessel.ADFG.Number", "Batch.Year"), relationship = "many-to-many")

  # Revenue with no days cannot be valued by days, so it is dropped from
  # both the revenue and the days shares (12c_ prints how rare these are)
  no_days <- cells %>% filter(days == 0)
  cat("Vessel-window-fishery-year cells with revenue but no days, dropped -", nrow(no_days), "of",
      nrow(cells), ", carrying", round(100 * sum(no_days$rev) / sum(cells$rev), 3), "% of revenue\n")
  cells <- cells %>% filter(days > 0)

  cells <- cells %>%
    left_join(fleet_days, by = c("Fishery", "Batch.Year")) %>%
    mutate(fleet.days.loo = if_else(fleet.n - 1 >= min_other,
                                    (fleet.days - days) / (fleet.n - 1), NA_real_)) %>%
    group_by(Vessel.ADFG.Number, window.start, Fishery) %>%
    mutate(
      season.ok = all(is.finite(fleet.days.loo) & fleet.days.loo > 0),
      effort    = if (season.ok[1]) days / fleet.days.loo else days,
      # Each fishery's window revenue total is kept, only its spread over the
      # years changes. A fishery with no revenue all window gets 0 everywhere.
      alloc     = if (sum(rev) > 0) days * sum(rev) / sum(days) else 0,
      season    = if (sum(rev) > 0) effort * sum(rev) / sum(effort) else 0
    ) %>%
    ungroup()

  fallback <- cells %>%
    group_by(Vessel.ADFG.Number, window.start, Fishery) %>%
    summarise(season.ok = season.ok[1], rev = sum(rev), .groups = "drop")
  cat("Fishery-windows keeping raw days in the season-adjusted version (fleet too thin in some year) -",
      sum(!fallback$season.ok), "of", nrow(fallback), ", carrying",
      round(100 * sum(fallback$rev[!fallback$season.ok]) / sum(fallback$rev), 3), "% of revenue\n")

  year_tot <- cells %>%
    group_by(Vessel.ADFG.Number, window.start, Batch.Year) %>%
    summarise(rev.tot = sum(rev), alloc.tot = sum(alloc), season.tot = sum(season), .groups = "drop")
  kept_years <- year_tot %>% filter(rev.tot > 0, alloc.tot > 0, season.tot > 0)
  cat("Vessel-window-years dropped because a share total is 0 -",
      nrow(year_tot) - nrow(kept_years), "of", nrow(year_tot), "\n")

  shares <- cells %>%
    inner_join(kept_years, by = c("Vessel.ADFG.Number", "window.start", "Batch.Year")) %>%
    mutate(s.clean = rev / rev.tot, s.days = alloc / alloc.tot, s.season = season / season.tot)
  n_years <- kept_years %>% count(Vessel.ADFG.Number, window.start, name = "n.years.days")

  h_bar <- shares %>%
    group_by(Vessel.ADFG.Number, window.start, Batch.Year) %>%
    summarise(across(c(s.clean, s.days, s.season), ~ sum(.x^2)), .groups = "drop") %>%
    group_by(Vessel.ADFG.Number, window.start) %>%
    summarise(across(c(s.clean, s.days, s.season), mean), .groups = "drop") %>%
    rename(H_bar.clean = s.clean, H_bar.days = s.days, H_bar.season = s.season)

  h_lr <- shares %>%
    group_by(Vessel.ADFG.Number, window.start, Fishery) %>%
    summarise(across(c(s.clean, s.days, s.season), sum), .groups = "drop") %>%
    left_join(n_years, by = c("Vessel.ADFG.Number", "window.start")) %>%
    group_by(Vessel.ADFG.Number, window.start) %>%
    summarise(across(c(s.clean, s.days, s.season), ~ sum((.x / n.years.days)^2)), .groups = "drop") %>%
    rename(H_LR.clean = s.clean, H_LR.days = s.days, H_LR.season = s.season)

  h_bar %>%
    inner_join(h_lr, by = c("Vessel.ADFG.Number", "window.start")) %>%
    left_join(n_years, by = c("Vessel.ADFG.Number", "window.start")) %>%
    mutate(
      Phi.clean       = H_bar.clean - H_LR.clean,
      Phi.days        = H_bar.days - H_LR.days,
      Phi.days.season = H_bar.season - H_LR.season,
      Phi.rate        = Phi.clean - Phi.days,
      Phi.rate.season = Phi.clean - Phi.days.season
    )
}

cat("\n===== Panel B, Phi rebuilt from days fished =====\n")
phi_days.rolling <- phi_from_days(vessel_fishery_year_bh.rolling, vessel_year_window_eligible.rolling,
                                  PHI_CH_MIN_OTHER_VESSELS)

panel_b <- table4_sample %>%
  inner_join(phi_days.rolling, by = keys) %>%
  filter(is.finite(Phi.clean), is.finite(Phi.days), is.finite(Phi.days.season))
cat("Kept from Table 4-rolling's sample -", nrow(panel_b), "of", nrow(table4_sample), "\n")
cat("Rebuilt from cleaned revenue against Table 4's own, correlation of Phi -",
    round(cor(panel_b$Phi.clean, panel_b$Phi), 4), ", of H_LR -",
    round(cor(panel_b$H_LR.clean, panel_b$H_LR), 4), ", mean absolute gap in Phi -",
    round(mean(abs(panel_b$Phi.clean - panel_b$Phi)), 5), "\n")
cat("Windows where the rebuilt year count differs from n.years.window -",
    sum(panel_b$n.years.days != vessel_window_summary.rolling$n.years.window[
      match(paste(panel_b$Vessel.ADFG.Number, panel_b$window.start),
            paste(vessel_window_summary.rolling$Vessel.ADFG.Number, vessel_window_summary.rolling$window.start))]),
    "\n")
describe_split(panel_b %>% mutate(Phi = Phi.clean), c("Phi.days", "Phi.rate"), "Phi", "Raw days")
describe_split(panel_b %>% mutate(Phi = Phi.clean), c("Phi.days.season", "Phi.rate.season"), "Phi",
               "Season-adjusted days")
cat("Share of windows with negative Phi.rate, raw days -", round(mean(panel_b$Phi.rate < 0), 3),
    ", season-adjusted -", round(mean(panel_b$Phi.rate.season < 0), 3), "\n")

# ============================================================================
# 3. Models, table and summary
# ============================================================================

cl <- ~ Vessel.ADFG.Number + window.start
fe <- "prime.fishery.window + window.start"
fit <- function(rhs, d) feols(as.formula(paste("rev.cv ~", rhs, "|", fe)), data = d, cluster = cl)

# Every variable (the outcome too) standardized within the estimation sample,
# for per-SD comparisons only (these are not shares, see phi_part_split below)
fit_z <- function(rhs, d) {
  vars <- c("rev.cv", trimws(strsplit(rhs, "+", fixed = TRUE)[[1]]))
  fit(rhs, d %>% mutate(across(all_of(vars), ~ as.numeric(scale(.x)))))
}

# Two-sided test that two coefficients are equal, with the same t degrees of
# freedom fixest uses for the coefficient p-values
equal_test <- function(m, a, b) {
  V <- vcov(m)
  d <- unname(coef(m)[a] - coef(m)[b])
  se <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  c(diff = d, se = se, p = 2 * pt(-abs(d / se), df = degrees_freedom(m, "t")))
}

# Panel B is fit with its rebuilt H_LR and Phi under Table 4's names, and the
# season-adjusted pieces under the raw-days names, so the table lines them up
# in the same rows
panel_b_reg <- panel_b %>%
  transmute(across(all_of(keys)), rev.cv, prime.fishery.window,
            H_LR = H_LR.clean, Phi = Phi.clean, Phi.days, Phi.rate)
panel_b_season_reg <- panel_b %>%
  transmute(across(all_of(keys)), rev.cv, prime.fishery.window,
            H_LR = H_LR.clean, Phi = Phi.clean, Phi.days = Phi.days.season, Phi.rate = Phi.rate.season)

split_a <- "H_LR + Phi.BH + Phi.gap.matched + Phi.outside"
split_b <- "H_LR + Phi.days + Phi.rate"
cov_header <- paste0("Coverage $\\geq ", PHI_CH_MIN_COVERAGE, "$")
specs <- list(
  a1 = list(rhs = "H_LR + Phi", data = panel_a,            header = "All windows"),
  a2 = list(rhs = split_a,      data = panel_a,            header = "All windows",
            test = c("Phi.BH", "Phi.gap.matched")),
  a3 = list(rhs = "H_LR + Phi", data = panel_a_cov,        header = cov_header),
  a4 = list(rhs = split_a,      data = panel_a_cov,        header = cov_header,
            test = c("Phi.BH", "Phi.gap.matched")),
  b1 = list(rhs = "H_LR + Phi", data = panel_b_reg,        header = "Cleaned revenue"),
  b2 = list(rhs = split_b,      data = panel_b_reg,        header = "Raw days",
            test = c("Phi.days", "Phi.rate")),
  b3 = list(rhs = split_b,      data = panel_b_season_reg, header = "Season-adjusted days",
            test = c("Phi.days", "Phi.rate"))
)

models   <- lapply(specs, function(s) fit(s$rhs, s$data))
models_z <- lapply(specs, function(s) fit_z(s$rhs, s$data))
tests    <- lapply(names(specs), function(k) {
  if (is.null(specs[[k]]$test)) NULL else equal_test(models[[k]], specs[[k]]$test[1], specs[[k]]$test[2])
})
names(tests) <- names(specs)
test_p <- sapply(tests, function(t) {
  if (is.null(t)) "" else if (t[["p"]] < 0.001) "$<$0.001" else sprintf("%.3f", t[["p"]])
})

dict_tex <- c(
  TABLE4_DICT,
  Phi.BH          = "$\\Phi^{BH}$",
  Phi.gap.matched = "$\\Phi^{\\text{matched}} - \\Phi^{BH}$",
  Phi.outside     = "$\\Phi - \\Phi^{\\text{matched}}$",
  Phi.days        = "$\\Phi^{\\text{days}}$",
  Phi.rate        = "$\\Phi - \\Phi^{\\text{days}}$"
)
headers_tex <- list(
  ":_:Split" = list("Predicted buy-and-hold" = 4, "Days fished" = 3),
  "Variant"  = unname(sapply(specs, `[[`, "header"))
)
etable(models, headers = headers_tex, dict = dict_tex, tex = TRUE,
       extralines = list("_Equal coefficients on the two main pieces, $p$-value" = unname(test_p)),
       file = file.path(table_dir, "table4_phi_channels_rolling.tex"), replace = TRUE)
cat("\nWrote table4_phi_channels_rolling.tex\n")

# Same star cutoffs as the LaTeX table (1, 5 and 10 percent)
cat("\n===== Levels =====\n")
console_headers <- gsub("$", "", gsub("$\\geq", ">=", sapply(specs, `[[`, "header"), fixed = TRUE), fixed = TRUE)
print(etable(models, headers = console_headers,
             extralines = list("Equal main pieces, p" = gsub("$", "", unname(test_p), fixed = TRUE)),
             signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))
cat("\n===== Standardized (outcome and regressors scaled within each sample) =====\n")
print(etable(models_z, signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))

# Table 4's FWL split of the conventional slope on each sample, to compare
# with 05b_'s headline (fwl_point() in 00_setup.R). The old printout here was
# the standardized ratio z.Phi / (z.H_LR + z.Phi), which is not a
# decomposition of the conventional slope and was dropped. H_bar is rebuilt
# as H_LR + Phi, which is exact on both panels.
for (k in c("a1", "a3", "b1")) {
  fp <- fwl_point(specs[[k]]$data %>% mutate(H_bar = H_LR + Phi) %>%
                    filter(is.finite(rev.cv), is.finite(H_LR), is.finite(Phi)), fe)
  cat("FWL split in", k, "(", specs[[k]]$header, ") - zeta1", round(fp[["zeta1"]], 4),
      ", lambda.phi", round(fp[["lambda.phi"]], 4), ", Phi share of zeta1", round(fp[["share.phi"]], 3), "\n")
}

# FWL split of the Phi coefficient across the parts of each split. The parts
# add up to Phi, so g2 from rev.cv ~ H_LR + Phi equals sum_k c_k * lambda_k,
# where c_k is part k's coefficient in the split model and lambda_k is the
# coefficient on Phi from part_k ~ H_LR + Phi (same rows, same fixed
# effects), and the lambda_k add to 1. c_k * lambda_k / g2 is then part k's
# share of the Phi coefficient. Standardized coefficients of the parts are
# per-SD comparisons only and do not add up to anything.
phi_part_split <- function(k) {
  s <- specs[[k]]
  parts <- setdiff(trimws(strsplit(s$rhs, "+", fixed = TRUE)[[1]]), "H_LR")
  m_whole <- fit("H_LR + Phi", s$data)
  m_split <- fit(s$rhs, s$data)
  if (!identical(obs(m_whole), obs(m_split))) stop("phi_part_split: different rows in ", k)
  d_used <- s$data[obs(m_whole), ]
  lam <- sapply(parts, function(part) {
    coef(feols(as.formula(paste(part, "~ H_LR + Phi |", fe)), data = d_used))[["Phi"]]
  })
  c_k <- coef(m_split)[parts]
  g2 <- coef(m_whole)[["Phi"]]
  if (abs(sum(c_k * lam) - g2) > 1e-6 * max(1, abs(g2))) {
    warning("phi_part_split: contributions do not add up to g2 in ", k, " (do the parts sum to Phi?)")
  }
  tibble(model = k, header = s$header, part = parts, coef = unname(c_k), lambda = unname(lam),
         contrib = unname(c_k * lam), g2 = g2, share.of.g2 = unname(c_k * lam) / g2)
}
phi_parts <- bind_rows(lapply(c("a2", "a4", "b2", "b3"), phi_part_split))
print(phi_parts, n = Inf)
write.csv(phi_parts, file.path(table_dir, "table4_phi_channels_fwl_rolling.csv"), row.names = FALSE)
cat("Wrote table4_phi_channels_fwl_rolling.csv\n")
for (k in names(tests)) {
  if (!is.null(tests[[k]])) {
    cat("Equal coefficients in", k, "-", paste(specs[[k]]$test, collapse = " vs "),
        ", difference", round(tests[[k]][["diff"]], 4), "( se", round(tests[[k]][["se"]], 4),
        "), p", signif(tests[[k]][["p"]], 3), "\n")
  }
}

summary_tbl <- map_dfr(names(specs), function(k) {
  m <- models[[k]]
  z <- coef(models_z[[k]])
  out <- tibble(
    model = k, header = specs[[k]]$header, n = nobs(m), term = names(coef(m)),
    coef = unname(coef(m)), se = unname(se(m)), p = unname(pvalue(m)),
    z.coef = unname(z[names(coef(m))])
  )
  if (!is.null(tests[[k]])) {
    out <- bind_rows(out, tibble(
      model = k, header = specs[[k]]$header, n = nobs(m),
      term = paste("equal", paste(specs[[k]]$test, collapse = " vs ")),
      coef = tests[[k]][["diff"]], se = tests[[k]][["se"]], p = tests[[k]][["p"]], z.coef = NA_real_
    ))
  }
  out
})

write.csv(summary_tbl, file.path(table_dir, "table4_phi_channels_summary_rolling.csv"), row.names = FALSE)
cat("Wrote table4_phi_channels_summary_rolling.csv\n")
