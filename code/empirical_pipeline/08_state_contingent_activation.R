# Chapter 3 empirical pipeline, Chapter3_outline.md Section 7
#
# Table 10.  Activation probability on the leave-one-out quantity shock to
#            the predetermined primary fishery, vessel and fishery-year
#            fixed effects.
# Figure 10. Predicted activation probability against shock magnitude.
# Table 11.  Placebo on a future primary-fishery shock, required rather than
#            maybe since it is what distinguishes a state-contingent
#            response from a spurious correlation.
# Table 10b. Table 10 split by the CFEC entry status of the held fishery
#            (limited entry, non-limited halibut and sablefish, other not
#            limited), Section 5b, with a printed placebo and shape check
#            by group and a summary CSV.
#
# Skips Table 12 [maybe] (interaction with the Figure 3 return correlation
# and the Section 5 cross-fishery distance measure), which this pipeline
# does not build (see 06_within_season_reallocation.R's header).
#
# Follows chapter3_plan.md Section 9.3's "R4, expanded and relabeled" spec,
# the resolved version that supersedes the earlier R4/R5(a) draft in
# Section 4. Three things that draft got wrong and this corrects, per
# Section 9.2's critique.
#
#   1. "Held set" and "primary fishery" must be PREDETERMINED relative to
#      the year being explained, not contemporaneous. A vessel that acquires
#      permit j only after a bad primary-fishery year, or whose "primary"
#      fishery is defined using data from the very year the shock hits,
#      would make the design partly circular. Held set here is LAGGED (held
#      in t-1), primary fishery is fixed once from each vessel's own FIRST
#      HALF of active years (reusing the exact split-sample idea Table 8
#      already uses), and the regression sample is restricted to each
#      vessel's SECOND HALF of years, so primary is genuinely predetermined
#      relative to every year it is applied to.
#   2. The shock is built from QUANTITY (Pounds..Detail.), not revenue, to
#      strip the common salmon price channel that a revenue-based shock
#      would share with every other fishery the vessel could activate into.
#   3. The finding is state-contingent EXERCISE of an already-held option,
#      not the value of access, since permits never held are excluded from
#      the sample by construction (chapter3_plan.md Section 9.2's
#      "risk-set problem"). Framed that way in every label and comment
#      below rather than as an access-value result.
#
# Reads intermediate data/ch3_panel.rdata (vessel_fishery_year, vessel_year,
# vessel_share_panel) AND reloads the raw catch_data_temp.rdata ticket file
# directly for Pounds..Detail., which is not carried into the saved panel.

source("code/empirical_pipeline/00_setup.R")

if (!exists("vessel_fishery_year") || !exists("vessel_share_panel") || !exists("vessel_year")) load(panel_path)

# ============================================================================
# 1. Predetermined primary fishery and predetermined held set
# ============================================================================
#
# Reuses Table 8's exact first-half/second-half split (07_behavioral_heterogeneity.R),
# rebuilt here rather than shared, since this script is meant to be
# runnable on its own the same way every other script in this folder is.

vessel_year_ordinal <- vessel_share_panel %>%
  distinct(Vessel.ADFG.Number, Batch.Year) %>%
  arrange(Vessel.ADFG.Number, Batch.Year) %>%
  group_by(Vessel.ADFG.Number) %>%
  mutate(
    year.rank = row_number(),
    n.years   = n(),
    half      = if_else(year.rank <= ceiling(n.years / 2), "first", "second")
  ) %>%
  ungroup()

first_half_years  <- vessel_year_ordinal %>% filter(half == "first")  %>% select(Vessel.ADFG.Number, Batch.Year)
second_half_years_raw <- vessel_year_ordinal %>% filter(half == "second") %>% select(Vessel.ADFG.Number, Batch.Year)

# MIN_PRIMARY_YEARS and MIN_SECOND_HALF_YEARS mirror
# 07_behavioral_heterogeneity.R's MIN_SECOND_HALF_YEARS = 3, a floor this
# script did not otherwise have. Without it a vessel with a single
# first-half fished year could define a "predetermined primary" off that
# one year, and a vessel with a single second-half year could still enter
# the activation sample. Neither is circular (the split-sample logic still
# holds), just noisy, so the fix is the same minimum-years floor the rest
# of the pipeline already applies rather than anything structural.
MIN_PRIMARY_YEARS <- 3
MIN_SECOND_HALF_YEARS <- 3

n_first_half_fished_years <- vessel_fishery_year %>%
  filter(fished) %>%
  semi_join(first_half_years, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
  distinct(Vessel.ADFG.Number, Batch.Year) %>%
  count(Vessel.ADFG.Number, name = "n.first.half.fished.years")

n_second_half_years <- second_half_years_raw %>%
  count(Vessel.ADFG.Number, name = "n.second.half.years")

second_half_years <- second_half_years_raw %>%
  semi_join(n_second_half_years %>% filter(n.second.half.years >= MIN_SECOND_HALF_YEARS),
            by = "Vessel.ADFG.Number")

cat("Vessels meeting the second-half-years floor (>=", MIN_SECOND_HALF_YEARS, "):",
    n_distinct(second_half_years$Vessel.ADFG.Number), "of", n_distinct(second_half_years_raw$Vessel.ADFG.Number), "\n")

# Ranked on summed revenue within the first half only, same reasoning
# 01_build_panel.R Section 6 already uses for the whole-panel prime.fishery,
# revenue is comparable across years, shares are not.
predetermined_primary <- vessel_fishery_year %>%
  filter(fished) %>%
  semi_join(first_half_years, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
  group_by(Vessel.ADFG.Number, Fishery) %>%
  summarise(total.rev = sum(revenue), .groups = "drop") %>%
  group_by(Vessel.ADFG.Number) %>%
  slice_max(total.rev, n = 1, with_ties = FALSE) %>%
  select(Vessel.ADFG.Number, primary.fishery = Fishery) %>%
  semi_join(n_first_half_fished_years %>% filter(n.first.half.fished.years >= MIN_PRIMARY_YEARS),
            by = "Vessel.ADFG.Number")

# held.lag = TRUE means fishery j was held in year (Batch.Year - 1), which
# is what a row's own Batch.Year now represents after the shift below. This
# operationalizes "held set as of the start of t" as "held in t-1," one of
# the two options chapter3_plan.md Section 9.3 names explicitly.
held_prior_year <- vessel_fishery_year %>%
  filter(held) %>%
  distinct(Vessel.ADFG.Number, Batch.Year, Fishery) %>%
  mutate(Batch.Year = Batch.Year + 1, held.lag = TRUE)

# Base population for the activation sample. Starting from held_prior_year
# rather than vessel_fishery_year's own rows for year t matters, a permit
# held in t-1 but let lapse by t (not held AND not fished in t) still has to
# enter as a fished = FALSE observation, and it would otherwise have no row
# at all in vessel_fishery_year for year t to inner_join against.
activation_candidates <- held_prior_year %>%
  inner_join(second_half_years, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
  inner_join(predetermined_primary, by = "Vessel.ADFG.Number") %>%
  filter(Fishery != primary.fishery) %>%
  left_join(
    vessel_fishery_year %>% filter(fished) %>% distinct(Vessel.ADFG.Number, Batch.Year, Fishery) %>%
      mutate(activated = TRUE),
    by = c("Vessel.ADFG.Number", "Batch.Year", "Fishery")
  ) %>%
  mutate(activated = replace_na(activated, FALSE)) %>%
  select(Vessel.ADFG.Number, Batch.Year, Fishery, primary.fishery, activated)

cat("Vessel x fishery x year activation candidates (held in t-1, not the predetermined primary fishery):",
    nrow(activation_candidates), ", mean activation rate:", round(mean(activation_candidates$activated), 4), "\n")

# ============================================================================
# 2. Leave-one-out quantity shock to the predetermined primary fishery
# ============================================================================
#
# Reloads catch_data_temp for Pounds..Detail., not carried into the saved
# panel. Same cleaning steps as 01_build_panel.R Section 2 and
# 06_within_season_reallocation.R Section 1, duplicated for the same reason
# given there, this is the only other script that needs ticket-level
# granularity. CHECK Pounds..Detail. is the right weight field once run
# against real headers, chapter3_plan.md Section 1 lists
# Whole.Pounds..Detail. and CFEC.Whole.Pounds..Detail. as alternatives.

load(file.path(intermediate_dir, "catch_data_temp.rdata"))

catch_data_temp$Vessel.ADFG.Number[catch_data_temp$Vessel.ADFG.Number == 62.39] <- 62339
catch_data_temp <- catch_data_temp %>% filter(!(Vessel.ADFG.Number %in% BAD_VESSEL_IDS))
catch_data_temp$Vessel.ADFG.Number <- as.integer(catch_data_temp$Vessel.ADFG.Number)

# Pounds..Detail. loads as an R integer. This script only ever sums it within
# a single (Fishery, Batch.Year) or (Vessel.ADFG.Number, Fishery, Batch.Year)
# cell, not cumsum()-ed across a whole season the way Figure 6 does in
# 06_within_season_reallocation.R, so the overflow risk is smaller here, but
# the same 32-bit ceiling still applies to any one cell's sum and the fix is
# the same one line applied there and in 09_seasonal_overlap.R, coerce before
# anything sums it.
catch_data_temp[["Pounds..Detail."]] <- as.numeric(catch_data_temp[["Pounds..Detail."]])

catch_data_temp <- catch_data_temp %>%
  filter(Batch.Year >= MIN_YEAR, Batch.Year <= MAX_YEAR) %>%
  mutate(Fishery = strip_fishery_space(CFEC.Permit.Fishery)) %>%
  filter(Fishery != "")

fishery_year_quantity <- catch_data_temp %>%
  group_by(Fishery, Batch.Year) %>%
  summarise(total.pounds = sum(Pounds..Detail., na.rm = TRUE), n.vessels = n_distinct(Vessel.ADFG.Number),
            .groups = "drop")

vessel_fishery_year_quantity <- catch_data_temp %>%
  group_by(Vessel.ADFG.Number, Fishery, Batch.Year) %>%
  summarise(own.pounds = sum(Pounds..Detail., na.rm = TRUE), .groups = "drop")

# Standardization reference is the FULL fleet-mean-pounds time series for
# that fishery (all years, not leave-one-out), a stable per-fishery
# baseline. The leave-one-out adjustment only ever changes the NUMERATOR
# below, subtracting one vessel's own landings barely moves a fishery's own
# multi-year mean/sd, using a per-vessel leave-one-out reference for the
# standardization itself would mean every vessel is on a very slightly
# different scale for no real gain. Fisheries with fewer than 5 years of
# data get no reference (sd is not meaningful on that little data) and drop
# out of the shock series entirely.
fishery_quantity_stats <- fishery_year_quantity %>%
  mutate(fleet.mean.pounds = total.pounds / pmax(n.vessels, 1)) %>%
  group_by(Fishery) %>%
  summarise(ref.mean = mean(fleet.mean.pounds), ref.sd = sd(fleet.mean.pounds), n.years.fishery = n(), .groups = "drop") %>%
  filter(n.years.fishery >= 5, ref.sd > 0)

vessel_year_shock <- second_half_years %>%
  inner_join(predetermined_primary, by = "Vessel.ADFG.Number") %>%
  left_join(fishery_year_quantity, by = c("primary.fishery" = "Fishery", "Batch.Year")) %>%
  left_join(
    vessel_fishery_year_quantity %>% rename(own.pounds.primary = own.pounds),
    by = c("Vessel.ADFG.Number", "primary.fishery" = "Fishery", "Batch.Year")
  ) %>%
  mutate(
    own.pounds.primary  = replace_na(own.pounds.primary, 0),
    contributed         = own.pounds.primary > 0,
    n.remaining.vessels = replace_na(n.vessels, 0) - as.integer(contributed),
    # A vessel that is the SOLE lander of its own primary fishery that year
    # has no "everyone else" to average, the leave-one-out mean is
    # undefined there, not zero. Flooring the denominator at 1 turned this
    # into loo.mean.pounds = 0 (since total.pounds - own.pounds.primary is
    # exactly 0 whenever the vessel is the only lander), which standardizes
    # to a fabricated large-negative shock, a spurious "bad year" that is
    # really just an undefined leave-one-out. NA here instead, dropped by
    # the is.finite(shock) filters already downstream.
    loo.mean.pounds     = if_else(
      n.remaining.vessels >= 1,
      (replace_na(total.pounds, 0) - own.pounds.primary) / n.remaining.vessels,
      NA_real_
    )
  ) %>%
  left_join(fishery_quantity_stats, by = c("primary.fishery" = "Fishery")) %>%
  mutate(shock = (loo.mean.pounds - ref.mean) / ref.sd) %>%
  select(Vessel.ADFG.Number, Batch.Year, primary.fishery, shock, n.remaining.vessels)

cat("Vessel x year shocks dropped as an undefined leave-one-out (sole lander of its own primary fishery):",
    sum(vessel_year_shock$n.remaining.vessels < 1, na.rm = TRUE), "\n")

cat("Vessel x year shock observations with a computable value:",
    sum(is.finite(vessel_year_shock$shock)), "of", nrow(vessel_year_shock), "\n")

# ============================================================================
# 3. Table 10. Activation on the current-year shock
# ============================================================================
#
# A NEGATIVE coefficient is the predicted sign, a bad year in the primary
# fishery (shock below its own long-run mean) raising the probability that
# an already-held, non-primary permit gets fished that year, exactly the
# state-contingent-insurance pattern Chapter 2 predicts an unused option
# could carry even though it changes nothing on average.

activation_data <- activation_candidates %>%
  left_join(vessel_year_shock %>% select(-primary.fishery), by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
  filter(is.finite(shock)) %>%
  mutate(fishery.year = paste(Fishery, Batch.Year, sep = "_"))

cat("Activation regression sample:", nrow(activation_data), "\n")
cat("Mean activation rate:", round(mean(activation_data$activated), 3), "\n")

# cluster = ~primary.fishery, not ~Vessel.ADFG.Number. shock is a
# leave-one-out FLEET-WIDE mean for a given (primary.fishery, year), so any
# two vessels sharing the same primary fishery in the same year carry
# nearly the same shock value, they differ only by the leave-one-out
# adjustment, small whenever the fishery has more than a handful of
# vessels. Clustering on Vessel.ADFG.Number does not address that, a
# vessel-clustered SE treats each vessel as an independent draw even when
# dozens of vessels are really repeating the same underlying (fishery,
# year) data point, a textbook Moulton (1990) problem. Checked directly
# (diagnostic_primary_fishery_clustering.R), two-way clustering on
# Vessel.ADFG.Number + primary.fishery gives numerically identical SEs to
# primary.fishery alone in every model in this file, which is expected,
# each vessel's primary fishery is fixed, so the vessel cluster is nested
# inside the primary.fishery cluster and the Cameron-Gelbach-Miller
# two-way variance (Var_vessel + Var_primary - Var_intersection, with
# Var_intersection = Var_vessel here) collapses algebraically to
# Var_primary alone, so primary.fishery alone is used throughout rather
# than carrying the redundant two-way form. Earlier vcov = "hetero"/IID
# history for this table is unaffected by this switch, IID was the
# separate, already-fixed problem of leaving vcov unset entirely.
model_activation <- feols(activated ~ shock | Vessel.ADFG.Number + fishery.year, data = activation_data,
                           cluster = ~primary.fishery)

etable(
  model_activation,
  dict = ACTIVATION_DICT,
  tex = TRUE,
  file = file.path(table_dir, "table10_activation_on_primary_fishery_shock.tex"),
  replace = TRUE
)

print(etable(model_activation))

cat("Wrote table10_activation_on_primary_fishery_shock.tex\n")

# ----------------------------------------------------------------------------
# 3a. Check. The same model with the shock built on whole weight
# ----------------------------------------------------------------------------
# Added 2026-12-08. Pounds..Detail. is weight as delivered. For halibut it
# falls to about 0.8 of Whole.Pounds..Detail. from 2009 on (the BIT benchmark
# work, diagnostic_b06b_disposition.R). A change in reporting basis puts a step
# into a fishery's pounds series, and the shock standardizes against the whole
# series, so the step would read as a run of good years before it and bad years
# after it. This block rebuilds the shock the same way from whole weight, refits
# Table 10 on the rows where both shocks exist, and writes the two coefficients
# side by side. It overwrites nothing.
#
# Whole weight may be missing for some tickets or years. A fishery-year with
# missing whole weight must not be summed as if it were zero, because that
# reads as a very bad year and also shifts the fishery's mean and SD. So the
# block first reports coverage, then keeps only fishery-years where at most
# MAX_MISSING_WHOLE of ticket rows lack whole weight, and builds the reference
# mean and SD from those years only. Fishery-years that fail the test get no
# whole-weight shock and drop out of both fits below, so the comparison is on
# complete years only.
#
# Reading the result. If the coefficients differ by more than about one
# standard error on these common rows, and the coverage table shows good
# whole-weight coverage, the main shock should move to whole weight.
MAX_MISSING_WHOLE <- 0.01
if ("Whole.Pounds..Detail." %in% names(catch_data_temp)) {
  # Strip commas in case the field is stored as text, as
  # diagnostic_b06b_disposition.R does when it reads the raw ticket files
  w_raw <- catch_data_temp[["Whole.Pounds..Detail."]]
  w_num <- if (is.numeric(w_raw)) as.numeric(w_raw) else as.numeric(gsub(",", "", as.character(w_raw)))
  cw <- catch_data_temp %>%
    select(Vessel.ADFG.Number, Fishery, Batch.Year, Pounds..Detail.) %>%
    mutate(w.pounds = w_num)
  rm(w_raw, w_num)

  coverage_by_year <- cw %>%
    group_by(Batch.Year) %>%
    summarise(share.rows.missing.whole = mean(is.na(w.pounds)),
              ratio.whole.to.delivered = sum(w.pounds, na.rm = TRUE) /
                pmax(sum(Pounds..Detail.[!is.na(w.pounds)], na.rm = TRUE), 1),
              .groups = "drop")
  cat("\n===== Whole-weight coverage by year (all fisheries) =====\n")
  print(coverage_by_year, n = Inf)
  write.csv(coverage_by_year, file.path(table_dir, "table10_shock_weight_field_coverage_by_year.csv"),
            row.names = FALSE)

  fy_w <- cw %>%
    group_by(Fishery, Batch.Year) %>%
    summarise(total.pounds  = sum(w.pounds, na.rm = TRUE),
              n.vessels     = n_distinct(Vessel.ADFG.Number),
              share.missing = mean(is.na(w.pounds)),
              .groups = "drop") %>%
    mutate(complete.whole = share.missing <= MAX_MISSING_WHOLE,
           total.pounds   = if_else(complete.whole, total.pounds, NA_real_))
  cat("Fishery-years with more than", MAX_MISSING_WHOLE, "of rows missing whole weight (no whole-weight shock):",
      sum(!fy_w$complete.whole), "of", nrow(fy_w), "\n")
  vfy_w <- cw %>%
    group_by(Vessel.ADFG.Number, Fishery, Batch.Year) %>%
    summarise(own.pounds = sum(w.pounds, na.rm = TRUE), .groups = "drop")
  ref_w <- fy_w %>%
    filter(complete.whole) %>%
    mutate(fleet.mean.pounds = total.pounds / pmax(n.vessels, 1)) %>%
    group_by(Fishery) %>%
    summarise(ref.mean = mean(fleet.mean.pounds), ref.sd = sd(fleet.mean.pounds), n.years.fishery = n(),
              .groups = "drop") %>%
    filter(n.years.fishery >= 5, ref.sd > 0)
  shock_w <- second_half_years %>%
    inner_join(predetermined_primary, by = "Vessel.ADFG.Number") %>%
    left_join(fy_w, by = c("primary.fishery" = "Fishery", "Batch.Year")) %>%
    left_join(vfy_w %>% rename(own.pounds.primary = own.pounds),
              by = c("Vessel.ADFG.Number", "primary.fishery" = "Fishery", "Batch.Year")) %>%
    mutate(
      own.pounds.primary  = replace_na(own.pounds.primary, 0),
      n.remaining.vessels = replace_na(n.vessels, 0) - as.integer(own.pounds.primary > 0),
      # NA, not zero, when the fishery-year is missing or fails the coverage test
      loo.mean.pounds     = if_else(n.remaining.vessels >= 1 & complete.whole %in% TRUE,
                                    (total.pounds - own.pounds.primary) / n.remaining.vessels,
                                    NA_real_)
    ) %>%
    left_join(ref_w, by = c("primary.fishery" = "Fishery")) %>%
    transmute(Vessel.ADFG.Number, Batch.Year, shock.whole = (loo.mean.pounds - ref.mean) / ref.sd)
  d_w <- activation_data %>%
    left_join(shock_w, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
    filter(is.finite(shock.whole))
  m_same_rows <- feols(activated ~ shock | Vessel.ADFG.Number + fishery.year, data = d_w,
                       cluster = ~primary.fishery)
  m_whole <- feols(activated ~ shock.whole | Vessel.ADFG.Number + fishery.year, data = d_w,
                   cluster = ~primary.fishery)
  if (nobs(m_same_rows) != nobs(m_whole)) stop("Weight-field check fits used different rows")
  shock_field_check <- tibble(
    shock.field = c("Pounds..Detail.", "Whole.Pounds..Detail."),
    estimate    = c(coef(m_same_rows)[["shock"]], coef(m_whole)[["shock.whole"]]),
    se          = c(se(m_same_rows)[["shock"]], se(m_whole)[["shock.whole"]]),
    n           = c(nobs(m_same_rows), nobs(m_whole)),
    n.table10   = nobs(model_activation),
    corr.shocks = cor(d_w$shock, d_w$shock.whole),
    fishery.years.dropped.coverage = sum(!fy_w$complete.whole)
  )
  print(shock_field_check)
  write.csv(shock_field_check, file.path(table_dir, "table10_shock_weight_field_check.csv"), row.names = FALSE)
  cat("Wrote table10_shock_weight_field_check.csv and table10_shock_weight_field_coverage_by_year.csv\n")
  rm(cw, fy_w, vfy_w, ref_w, shock_w, d_w, coverage_by_year)
} else {
  cat("Whole.Pounds..Detail. is not in catch_data_temp, so the shock weight-field check was skipped.\n")
}

# The shock varies only at (vessel, year), via each vessel's fixed primary
# fishery, so it is identified off WITHIN-fishery.year variation in shock
# across vessels with DIFFERENT primary fisheries. A fishery.year cell
# where every candidate vessel shares the same primary (or where only one
# vessel appears) contributes nothing to that coefficient, fixest absorbs
# it silently. Reported here so a reader can see whether the estimate rests
# on a broad base or a thin sliver, not left implicit.
identification_check <- activation_data %>%
  group_by(fishery.year) %>%
  summarise(n.distinct.primary = n_distinct(primary.fishery), n.obs = n(), .groups = "drop")

identifying_cells <- identification_check %>% filter(n.distinct.primary > 1)

cat("Table 10 identification, fishery-year cells with more than one distinct primary fishery:",
    nrow(identifying_cells), "of", nrow(identification_check),
    ", covering", sum(identifying_cells$n.obs), "of", nrow(activation_data), "observations\n")

# ============================================================================
# 4. Figure 10. Activation probability against shock magnitude
# ============================================================================
#
# FE-residualized binned scatter, not a raw unconditional one. Table 10
# identifies the shock coefficient WITHIN vessel and WITHIN fishery-year, a
# raw bin of activated against shock ignores both fixed effects and can
# show a different pattern than the table, even a different sign, if
# vessels or fishery-years with systematically different activation rates
# also happen to have systematically different shocks (a Simpson's-paradox
# risk with two-way FE). Partialling both activated and shock out of the
# same Vessel.ADFG.Number + fishery.year structure first (via two auxiliary
# feols fits and their residuals, the Frisch-Waugh-Lovell decomposition)
# reproduces exactly the variation the Table 10 coefficient is estimated
# from, so this figure and that table cannot visually contradict each
# other.

resid_activated <- resid(feols(activated ~ 1 | Vessel.ADFG.Number + fishery.year, data = activation_data))
resid_shock     <- resid(feols(shock ~ 1 | Vessel.ADFG.Number + fishery.year, data = activation_data))

figure10_data <- tibble(resid.shock = resid_shock, resid.activated = resid_activated) %>%
  mutate(shock.bin = ntile(resid.shock, 10)) %>%
  group_by(shock.bin) %>%
  summarise(
    mean.resid.shock     = mean(resid.shock),
    mean.resid.activated = mean(resid.activated),
    se = sd(resid.activated) / sqrt(n()),
    n  = n(),
    .groups = "drop"
  )

figure10 <- figure10_data %>%
  ggplot(aes(x = mean.resid.shock, y = mean.resid.activated)) +
  geom_errorbar(aes(ymin = mean.resid.activated - 1.96 * se, ymax = mean.resid.activated + 1.96 * se),
                width = 0.02, color = "steelblue") +
  geom_point(size = 2, color = "steelblue") +
  geom_smooth(method = "lm", se = FALSE, color = "firebrick", linetype = "dashed") +
  labs(
    # Why residualized (matches Table 10's fixed effects) rather than a raw
    # binscatter belongs in the caption, not this subtitle.
    title = "Activation versus the shock to the primary fishery",
    subtitle = "Binned scatter, residualized on vessel and fishery-year FE",
    x = "Standardized leave-one-out quantity shock (residualized)",
    y = "Activation of a held-in-t-1, non-primary permit (residualized)"
  ) +
  theme_minimal()

ggsave(file.path(figure_dir, "figure10_activation_vs_shock.png"),
       figure10, width = 7, height = 5, dpi = 300)

cat("Wrote figure10_activation_vs_shock.png\n")

# ============================================================================
# 5. Table 11. Placebo, a FUTURE primary-fishery shock should not add
#    anything BEYOND what the current shock already explains
# ============================================================================
#
# Required rather than maybe, chapter3_outline.md Section 7, "this is what
# distinguishes a state-contingent response from a spurious correlation."
#
# An earlier version of this placebo just replaced shock with shock.future
# and compared coefficients across two separately-fit models. Two problems
# with that, caught in review. First, the shock is a fish-stock quantity
# series and is autocorrelated (a good year tends to follow a good year),
# so shock at t+1 correlates with shock at t even under a perfectly valid
# design, a "significant" coefficient on shock.future alone is not evidence
# of contamination, it could just be persistence. Second, model_activation
# was fit on the full activation_data while the placebo model was fit on a
# smaller future-shock-available sample, so a coefficient difference could
# reflect the sample change rather than the timing change.
#
# Both are fixed by putting shock and shock.future in ONE regression on the
# SAME sample and reading the test off shock.future's coefficient
# CONDITIONAL ON shock already being in the model, which asks whether next
# year's shock adds anything beyond what this year's shock explains, a
# question simple persistence cannot answer by itself. The "current shock"
# column here is the exact same activated ~ shock model, refit on this
# placebo sample (not on the full activation_data), so only the regressor
# set changes across columns, never the row set.

vessel_year_shock_future <- vessel_year_shock %>%
  transmute(Vessel.ADFG.Number, Batch.Year = Batch.Year - 1, shock.future = shock)

activation_data_placebo <- activation_data %>%
  left_join(vessel_year_shock_future, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
  filter(is.finite(shock.future))

cat("Placebo regression sample (current and future shock both available):", nrow(activation_data_placebo), "\n")

# cluster = ~primary.fishery on both, same reasoning as Table 10 above.
model_activation_placebo_sample <- feols(activated ~ shock | Vessel.ADFG.Number + fishery.year,
                                          data = activation_data_placebo, cluster = ~primary.fishery)
model_placebo_joint <- feols(activated ~ shock + shock.future | Vessel.ADFG.Number + fishery.year,
                              data = activation_data_placebo, cluster = ~primary.fishery)

etable(
  model_activation_placebo_sample, model_placebo_joint,
  headers = c("Current shock only", "Current + future shock"),
  dict = ACTIVATION_DICT,
  tex = TRUE,
  file = file.path(table_dir, "table11_placebo_future_shock.tex"),
  replace = TRUE
)

print(etable(model_activation_placebo_sample, model_placebo_joint))

cat("Wrote table11_placebo_future_shock.tex\n")

# ----------------------------------------------------------------------
# Supplementary. A leads-and-lags event-study version (shock at t-1, t,
# and t+1 together), printed only, not written as its own table. If the
# design is sound the effect should load on shock (and possibly
# shock.lag, a delayed response is plausible), not on shock.future once
# both shock and shock.lag already sit in the same model.
# ----------------------------------------------------------------------

vessel_year_shock_lag <- vessel_year_shock %>%
  transmute(Vessel.ADFG.Number, Batch.Year = Batch.Year + 1, shock.lag = shock)

activation_data_event <- activation_data_placebo %>%
  left_join(vessel_year_shock_lag, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
  filter(is.finite(shock.lag))

cat("Event-study sample (lagged, current, and future shock all available):", nrow(activation_data_event), "\n")

if (nrow(activation_data_event) > 0) {
  model_event_study <- feols(activated ~ shock.lag + shock + shock.future | Vessel.ADFG.Number + fishery.year,
                              data = activation_data_event, cluster = ~primary.fishery)
  print(etable(model_event_study, headers = "Leads/lags (supplementary)"))
}

# ============================================================================
# 5b. Table 10b. Activation split by the entry status of the held fishery
# ============================================================================
#
# Added chat 2026-12-05. Holding an interim-use card in t-1 gives a vessel no
# access it could not buy again in t, so exercising a held option fits a
# limited-entry permit much better than an interim-use one, and pooling the
# two could water down Table 10's coefficient. Each held fishery j is classed
# by its CFEC entry status in year t (cfec_limited_status.csv, the same
# source and filter as 01_build_panel.R and 04e_, a code with no status
# counts as not limited). No code changes status inside the panel, so using
# t rather than t-1 makes no difference.
#
# The three-way version takes the halibut and sablefish codes CFEC does not
# class as limited (species letters B and C, the federal IFQ fisheries) out
# of the non-limited group, because for those the real option is the quota
# rather than the CFEC card. The state sablefish codes CFEC does class as
# limited stay in the limited group. The rest of the non-limited group is
# other not limited, interim-use cards for fisheries anyone can enter.
#
# Each group gets its own shock slope (the shock times a group dummy), so
# each coefficient reads directly as that group's response. The group main
# effects are absorbed by the fishery-year fixed effect, because entry status
# is fixed within a fishery-year. Same fixed effects, sample and clustering
# as Table 10, so column (1) is Table 10 itself.
#
# The sample is vessel-level, so permits with no vessel attached never enter
# it. Section 3 of the chapter shows those hold more of the idle
# limited-entry access than of the idle non-limited access, so this split
# sees less of the limited group than the owner-level counts do.

limited_status <- read.csv(file.path(intermediate_dir, "cfec_limited_status.csv"),
                           stringsAsFactors = FALSE) %>%
  filter(source != "historical-outside-range") %>%
  transmute(Fishery, Batch.Year = as.integer(Batch.Year), limited = as.logical(limited))

ENTRY_GROUP_LABELS <- c(limited = "Limited entry", halsab = "Halibut and sablefish (not limited)",
                        other = "Other not limited")

add_entry_group <- function(d) {
  d %>%
    left_join(limited_status, by = c("Fishery", "Batch.Year")) %>%
    mutate(
      limited     = replace_na(limited, FALSE),
      entry.group = case_when(
        limited                                ~ "limited",
        substr(Fishery, 1, 1) %in% c("B", "C") ~ "halsab",
        TRUE                                   ~ "other"
      ),
      shock.lim    = shock * as.numeric(limited),
      shock.nonlim = shock * as.numeric(!limited),
      shock.halsab = shock * as.numeric(entry.group == "halsab"),
      shock.other  = shock * as.numeric(entry.group == "other")
    )
}

activation_data_entry <- add_entry_group(activation_data)
stopifnot(nrow(activation_data_entry) == nrow(activation_data))

cat("\n===== Table 10b, activation sample by entry status of the held fishery =====\n")
entry_sample_summary <- activation_data_entry %>%
  group_by(entry.group) %>%
  summarise(
    n.obs          = n(),
    n.vessels      = n_distinct(Vessel.ADFG.Number),
    n.fisheries    = n_distinct(Fishery),
    mean.activated = mean(activated),
    .groups = "drop"
  ) %>%
  mutate(share.obs = n.obs / sum(n.obs), label = ENTRY_GROUP_LABELS[entry.group])
print(entry_sample_summary, width = Inf)

cat("\nMost common held fisheries in each group (top 8 by observations)\n")
print(activation_data_entry %>% count(entry.group, Fishery, sort = TRUE) %>%
        group_by(entry.group) %>% slice_head(n = 8) %>% ungroup(), n = Inf)

# Same identification check as Table 10, by group. A group whose
# observations sit mostly in fishery-year cells with a single primary
# fishery has little to identify its slope from.
cat("\nTable 10b identification by group, observations in fishery-year cells with more than one distinct primary fishery\n")
print(activation_data_entry %>%
        group_by(fishery.year) %>% mutate(n.distinct.primary = n_distinct(primary.fishery)) %>% ungroup() %>%
        group_by(entry.group) %>%
        summarise(n.obs = n(), n.obs.identifying = sum(n.distinct.primary > 1),
                  share.identifying = mean(n.distinct.primary > 1), .groups = "drop"))

model_entry_2 <- feols(activated ~ shock.lim + shock.nonlim | Vessel.ADFG.Number + fishery.year,
                       data = activation_data_entry, cluster = ~primary.fishery)
model_entry_3 <- feols(activated ~ shock.lim + shock.halsab + shock.other | Vessel.ADFG.Number + fishery.year,
                       data = activation_data_entry, cluster = ~primary.fishery)

# Two-sided test that two coefficients are equal, with the same t degrees of
# freedom fixest uses for the coefficient p-values (as in
# rolling_periods/05d_table4_phi_channels_rolling.R)
equal_test <- function(m, a, b) {
  V <- vcov(m)
  d <- unname(coef(m)[a] - coef(m)[b])
  se <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  c(diff = d, se = se, p = 2 * pt(-abs(d / se), df = degrees_freedom(m, "t")))
}
fmt_p <- function(p) if (p < 0.001) "$<$0.001" else sprintf("%.3f", p)

test_lim_nonlim   <- equal_test(model_entry_2, "shock.lim", "shock.nonlim")
test_lim_other    <- equal_test(model_entry_3, "shock.lim", "shock.other")
test_lim_halsab   <- equal_test(model_entry_3, "shock.lim", "shock.halsab")
test_halsab_other <- equal_test(model_entry_3, "shock.halsab", "shock.other")

n_by_group <- setNames(entry_sample_summary$n.obs, entry_sample_summary$entry.group)
n_or_zero <- function(g) if (is.na(n_by_group[g])) 0L else unname(n_by_group[g])

etable(
  model_activation, model_entry_2, model_entry_3,
  headers = c("Pooled", "Limited vs not", "Three groups"),
  dict = ACTIVATION_DICT,
  extralines = list(
    "_Observations, limited entry"                  = rep(format(n_or_zero("limited"), big.mark = ","), 3),
    "_Observations, halibut and sablefish"          = rep(format(n_or_zero("halsab"), big.mark = ","), 3),
    "_Observations, other not limited"              = rep(format(n_or_zero("other"), big.mark = ","), 3),
    "_Equal slopes, limited and not limited, $p$"   = c("", fmt_p(test_lim_nonlim[["p"]]), ""),
    "_Equal slopes, limited and other, $p$"         = c("", "", fmt_p(test_lim_other[["p"]])),
    "_Equal slopes, limited and halibut-sablefish, $p$" = c("", "", fmt_p(test_lim_halsab[["p"]]))
  ),
  tex = TRUE,
  file = file.path(table_dir, "table10b_activation_by_entry_status.tex"),
  replace = TRUE
)
cat("\nWrote table10b_activation_by_entry_status.tex\n")

print(etable(model_activation, model_entry_2, model_entry_3,
             headers = c("Pooled", "Limited vs not", "Three groups"),
             signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))
for (tst in list(list("limited vs not limited", test_lim_nonlim), list("limited vs other", test_lim_other),
                 list("limited vs halibut-sablefish", test_lim_halsab),
                 list("halibut-sablefish vs other", test_halsab_other))) {
  cat("Equal slopes,", tst[[1]], "- difference", round(tst[[2]][["diff"]], 4), "( se",
      round(tst[[2]][["se"]], 4), "), p", signif(tst[[2]][["p"]], 3), "\n")
}

# Printed only. The Table 11 placebo by group, so a group-specific slope can
# be checked against that group's own future shock without another server
# run. Same sample as Table 11.
activation_data_placebo_entry <- add_entry_group(activation_data_placebo) %>%
  mutate(shock.future.lim    = shock.future * as.numeric(limited),
         shock.future.nonlim = shock.future * as.numeric(!limited))
model_placebo_entry <- feols(activated ~ shock.lim + shock.nonlim + shock.future.lim + shock.future.nonlim |
                               Vessel.ADFG.Number + fishery.year,
                             data = activation_data_placebo_entry, cluster = ~primary.fishery)
cat("\n----- Table 11 placebo split by entry status (printed only) -----\n")
print(etable(model_placebo_entry, signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))

# Printed only. The shape behind each group's slope, as in Figure 10 but in
# quintiles within each group. Both variables are residualized on the full
# sample's vessel and fishery-year fixed effects (as Figure 10 does) and then
# binned within the group. obs() maps the residuals back to their rows in case
# fixest drops any observation.
fe_resid <- function(var) {
  m <- feols(as.formula(paste(var, "~ 1 | Vessel.ADFG.Number + fishery.year")), data = activation_data_entry)
  out <- rep(NA_real_, nrow(activation_data_entry))
  out[obs(m)] <- resid(m)
  out
}
cat("\n----- Residualized activation by shock quintile within each entry group (printed only) -----\n")
print(activation_data_entry %>%
        mutate(resid.activated = fe_resid("activated"), resid.shock = fe_resid("shock")) %>%
        filter(is.finite(resid.activated), is.finite(resid.shock)) %>%
        group_by(entry.group) %>%
        mutate(shock.quintile = ntile(resid.shock, 5)) %>%
        group_by(entry.group, shock.quintile) %>%
        summarise(mean.resid.shock = mean(resid.shock), mean.resid.activated = mean(resid.activated),
                  se = sd(resid.activated) / sqrt(n()), n = n(), .groups = "drop"), n = Inf)

# Plain numbers for bringing off the server
entry_summary_csv <- bind_rows(
  map_dfr(list(pooled = model_activation, two = model_entry_2, three = model_entry_3), function(m) {
    tibble(term = names(coef(m)), coef = unname(coef(m)), se = unname(se(m)), p = unname(pvalue(m)),
           n = nobs(m))
  }, .id = "model"),
  tibble(model = c("two", "three", "three", "three"),
         term = c("equal lim vs nonlim", "equal lim vs other", "equal lim vs halsab", "equal halsab vs other"),
         coef = c(test_lim_nonlim[["diff"]], test_lim_other[["diff"]], test_lim_halsab[["diff"]],
                  test_halsab_other[["diff"]]),
         se = c(test_lim_nonlim[["se"]], test_lim_other[["se"]], test_lim_halsab[["se"]],
                test_halsab_other[["se"]]),
         p = c(test_lim_nonlim[["p"]], test_lim_other[["p"]], test_lim_halsab[["p"]], test_halsab_other[["p"]]),
         n = nobs(model_entry_3)),
  entry_sample_summary %>% transmute(model = "sample", term = paste("n.obs", entry.group), coef = n.obs,
                                     se = NA_real_, p = NA_real_, n = mean.activated)
)
write.csv(entry_summary_csv, file.path(table_dir, "table10b_activation_by_entry_status_summary.csv"),
          row.names = FALSE)
cat("Wrote table10b_activation_by_entry_status_summary.csv (in the sample rows, coef is the observation",
    "count and n is the mean activation rate)\n")

# ============================================================================
# 5c. Table 10c. Correlated risk between the primary and the held fishery
# ============================================================================
#
# Added 2026-12-08 after a committee reader (JNS) asked whether the small
# response in Table 10 could come from correlated risk. A held permit is a
# poor hedge if its fishery tends to have bad years at the same time as the
# vessel's primary fishery, so a vessel would have little reason to fish it
# after a bad primary year. If that explains the small average response, the
# shock coefficient should be more negative for held fisheries whose
# fleet-level landings move independently of (or against) the primary
# fishery's, and close to zero where the two move together. That is a
# POSITIVE shock x correlation interaction.
#
# The correlation is between the two fisheries' fleet-mean landed pounds per
# vessel (the series the shock is standardized on), over every panel year in
# which both fisheries have landings, kept only for pairs with at least
# MIN_PAIR_YEARS shared years. It describes the fishery pair, so neither the
# vessel nor the fishery-year fixed effect absorbs it, and its main effect is
# estimated. It uses the whole panel rather than a leave-one-out series, the
# same choice as the seasonal-overlap measure in 09_seasonal_overlap.R. The
# shock is itself built from the primary fishery's fleet series, so a high
# correlation also means the held fishery's own landings were likely low in
# the same bad year, which is the correlated-risk story being tested and not
# a separate confound.
#
# A correlation in levels over about thirty years can be driven by common
# trends (two fisheries that both grew over the panel) rather than by shared
# bad years. So the table also reports the correlation of year-to-year changes
# (first differences over consecutive shared years), which removes a common
# trend. All columns use the rows where both correlations exist, so they share
# one sample.

MIN_PAIR_YEARS <- 10

safe_cor <- function(x, y, min_n) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) >= min_n && sd(x[ok]) > 0 && sd(y[ok]) > 0) cor(x[ok], y[ok]) else NA_real_
}

fleet_mean_pounds <- fishery_year_quantity %>%
  mutate(fleet.mean.pounds = total.pounds / pmax(n.vessels, 1)) %>%
  select(Fishery, Batch.Year, fleet.mean.pounds)

pair_correlation <- activation_data %>%
  distinct(primary.fishery, Fishery) %>%
  inner_join(fleet_mean_pounds %>% rename(pounds.primary = fleet.mean.pounds),
             by = c("primary.fishery" = "Fishery"), relationship = "many-to-many") %>%
  inner_join(fleet_mean_pounds %>% rename(pounds.held = fleet.mean.pounds),
             by = c("Fishery", "Batch.Year")) %>%
  arrange(primary.fishery, Fishery, Batch.Year) %>%
  group_by(primary.fishery, Fishery) %>%
  mutate(
    consecutive = (Batch.Year - lag(Batch.Year)) == 1,
    d.primary   = if_else(consecutive %in% TRUE, pounds.primary - lag(pounds.primary), NA_real_),
    d.held      = if_else(consecutive %in% TRUE, pounds.held - lag(pounds.held), NA_real_)
  ) %>%
  summarise(
    n.pair.years   = n(),
    pair.corr      = safe_cor(pounds.primary, pounds.held, MIN_PAIR_YEARS),
    n.diff.years   = sum(is.finite(d.primary) & is.finite(d.held)),
    pair.corr.diff = safe_cor(d.primary, d.held, MIN_PAIR_YEARS - 1),
    .groups = "drop"
  )

activation_corr <- activation_data %>%
  left_join(pair_correlation, by = c("primary.fishery", "Fishery")) %>%
  filter(is.finite(pair.corr), is.finite(pair.corr.diff)) %>%
  mutate(corr.tercile = ntile(pair.corr, 3))

cat("\n===== Table 10c, correlated risk =====\n")
cat("Activation rows with both pair correlations:", nrow(activation_corr), "of", nrow(activation_data),
    "( pairs with a levels correlation:", sum(is.finite(pair_correlation$pair.corr)),
    ", with both:", sum(is.finite(pair_correlation$pair.corr) & is.finite(pair_correlation$pair.corr.diff)),
    "of", nrow(pair_correlation), ")\n")
print(summary(activation_corr$pair.corr))
print(summary(activation_corr$pair.corr.diff))
cat("Correlation between the levels and first-difference measures, across activation rows:",
    round(cor(activation_corr$pair.corr, activation_corr$pair.corr.diff), 3), "\n")
print(activation_corr %>% group_by(corr.tercile) %>%
        summarise(min.corr = min(pair.corr), max.corr = max(pair.corr), n = n(),
                  mean.activated = mean(activated), .groups = "drop"))

# Column 1 repeats Table 10 on the rows with a pair correlation, so any change
# in columns 2 and 3 is not a change of sample
model_corr_base <- feols(activated ~ shock | Vessel.ADFG.Number + fishery.year,
                         data = activation_corr, cluster = ~primary.fishery)
model_corr_lin  <- feols(activated ~ shock + pair.corr + shock:pair.corr | Vessel.ADFG.Number + fishery.year,
                         data = activation_corr, cluster = ~primary.fishery)
model_corr_bins <- feols(activated ~ i(corr.tercile, shock) + i(corr.tercile, ref = 1) |
                           Vessel.ADFG.Number + fishery.year,
                         data = activation_corr, cluster = ~primary.fishery)
model_corr_diff <- feols(activated ~ shock + pair.corr.diff + shock:pair.corr.diff | Vessel.ADFG.Number + fishery.year,
                         data = activation_corr, cluster = ~primary.fishery)

etable(
  model_corr_base, model_corr_lin, model_corr_bins, model_corr_diff,
  dict = c(ACTIVATION_DICT, pair.corr = "Correlation with primary",
           "shock:pair.corr" = "Shock $\\times$ correlation with primary",
           pair.corr.diff = "Correlation with primary, changes",
           "shock:pair.corr.diff" = "Shock $\\times$ correlation with primary, changes",
           corr.tercile = "Correlation tercile"),
  tex = TRUE,
  file = file.path(table_dir, "table10c_activation_by_pair_correlation.tex"),
  replace = TRUE
)
print(etable(model_corr_base, model_corr_lin, model_corr_bins, model_corr_diff))
cat("Wrote table10c_activation_by_pair_correlation.tex\n")

# ============================================================================
# 6. Save
# ============================================================================
#
# activation_data (Vessel.ADFG.Number, Batch.Year, Fishery, primary.fishery,
# activated, shock, fishery.year) is exactly what 09_seasonal_overlap.R
# needs to build Table 12, saved here rather than making that script
# re-derive the predetermined-primary/lagged-held-set/leave-one-out-shock
# machinery a second time.

activation_path <- file.path(intermediate_dir, "ch3_activation.rdata")
# vessel_year_shock added alongside activation_data (purely additive, does
# not touch activation_data's own construction) so 06c_tau_shock_validation.R
# can reuse this section's own leave-one-out shock without re-deriving the
# predetermined-primary/second-half machinery a third time. One row per
# (Vessel.ADFG.Number, Batch.Year), broader than activation_data (which is
# restricted to held-non-primary candidate rows), so it directly supports a
# vessel-year-level outcome like switching rather than an activation outcome.
save(activation_data, vessel_year_shock, file = activation_path)
cat("Saved activation panel to", activation_path, "\n")
