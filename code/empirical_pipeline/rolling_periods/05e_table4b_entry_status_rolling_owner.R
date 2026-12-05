# Chapter 3 empirical pipeline, Table 4b-rolling (owner) with the unfished
# held count split by CFEC entry status
#
# THE QUESTION. Table 4b-rolling (05b_ Section 7) finds that, net of H_LR and
# Phi, an owner-window's average count of held-but-unfished fisheries goes
# with a higher revenue CV. The writeup reads part of that as capital and
# scale, because a limited-entry permit is a costly, tradeable asset. But the
# unfished count mixes limited-entry permits with interim-use cards, which
# cost little to hold and have no market value, so the coefficient could come
# from either. This script splits the unfished count by entry status and asks
# which part carries it.
#
# THE SPLIT. For each active owner-year, the held count n.held.fishery.sec4
# (01_build_panel.R Section 7) splits into a limited-entry part and the rest,
# and the ticket-based fished count of 01b_ Section 6b splits the same way by
# the fished fisheries' own codes. Each part's unfished count is floored at
# zero at the year level, exactly as 01b_ floors the total, and then averaged
# over the window's eligible active years. The three-way version takes the
# halibut and sablefish codes CFEC does not class as limited (species letters
# B and C, the federal IFQ fisheries, where the CFEC card gives no access
# without quota) out of the rest, which leaves other not limited as the
# remaining interim-use cards (some of them, such as federal groundfish, are
# still restricted by federal licenses, as the writeup notes). Entry status comes from
# cfec_limited_status.csv, the same source and filter as Figure 1, Table 3 by
# residency and 08_'s Table 10b, and a code with no status counts as not
# limited.
#
# Because each part is floored on its own, the parts can add up to slightly
# more than 01b_'s floored total (a year where one group's fished count runs
# above its held count no longer cancels against the other group). How often
# that happens is printed.
#
# THE MODELS. Same sample as Table 4b-rolling (the pooled owner-windows,
# specialists included, finite revenue CV), same fixed effects (primary
# fishery and window start year) and same two-way clustering (owner and
# window start year).
#   (1) Table 4b-rolling column 3, unsplit, which should reproduce 05b_
#   (2) unfished split into limited and not limited
#   (3) (2) standardized
#   (4) (2) with an owner fixed effect in place of the primary fishery
#   (5) (2) with Phi squared, as in Table 4b-rolling column 6
#   (6) unfished split three ways (limited, halibut and sablefish, other)
# The fished count is left whole, as in 05b_. The split columns report a test
# that the limited and non-limited unfished coefficients are equal. The
# stride-6 phase check is not run, because this is a robustness split rather
# than a headline model.
#
# HOW TO READ IT. If the positive unfished coefficient sits on the limited
# part, the capital-and-scale reading in the writeup fits. If it sits on the
# non-limited part, and in particular on other not limited, it more likely
# reflects cheap cards held by owners whose revenue is more volatile for
# other reasons.
#
# The counts are by fishery, so a second permit in a fishery the owner
# already holds is not counted, the same as in 05b_.
#
# Reads intermediate data/ch3_rolling_owner.rdata (01b_) and intermediate
# data/ch3_panel.rdata, which must come from a 01_build_panel.R run after the
# change that adds n.held.fishery.sec4.limited and n.held.fishery.sec4.halsab
# to owner_year. Neither 01b_ nor 05b_ has to be rerun. Writes
# table4b_entry_status_rolling_owner.tex and
# table4b_entry_status_summary_rolling_owner.csv, plus
# table4b_entry_status_halsab_types_rolling_owner.csv from Section 4 (a
# printed-only check of whether the halibut-sablefish coefficient comes from
# on-and-off participation). Owner grain only.
#
# THIS CANNOT BE RUN LOCALLY, same as everything else here, see 00_setup.R.

source("code/empirical_pipeline/00_setup.R")
source("code/empirical_pipeline/rolling_periods/00b_rolling_periods.R")

load(file.path(intermediate_dir, "ch3_rolling_owner.rdata"))
load(panel_path)

if (!all(c("n.held.fishery.sec4.limited", "n.held.fishery.sec4.halsab") %in% names(owner_year))) {
  stop("owner_year in ch3_panel.rdata has no entry-status held counts. ",
       "Rerun 01_build_panel.R (it now adds them), then this script.")
}

limited_status <- read.csv(file.path(intermediate_dir, "cfec_limited_status.csv"),
                           stringsAsFactors = FALSE) %>%
  filter(source != "historical-outside-range") %>%
  transmute(Fishery, Batch.Year = as.integer(Batch.Year), limited = as.logical(limited))

# ============================================================================
# 1. Owner-year held, fished and unfished counts by entry status
# ============================================================================

# Fished side, the same ticket-based count 01b_ uses (owner_share_panel rows
# with a positive share, one row per fishery-year), split by each fished
# fishery's own entry status.
fished_entry_owner_year <- owner_share_panel %>%
  filter(share > 0) %>%
  left_join(limited_status, by = c("Fishery", "Batch.Year")) %>%
  mutate(limited = replace_na(limited, FALSE),
         halsab  = !limited & substr(Fishery, 1, 1) %in% c("B", "C")) %>%
  group_by(File.Number, Batch.Year) %>%
  summarise(n.fished.fishery.year = n(), n.fished.lim = sum(limited), n.fished.halsab = sum(halsab),
            .groups = "drop")

# Starts from active_owner_years.rolling, as 01b_'s held_vs_fished_check does
entry_owner_year <- active_owner_years.rolling %>%
  select(File.Number, Batch.Year) %>%
  left_join(owner_year %>% select(File.Number, Batch.Year, n.held.fishery.sec4,
                                  n.held.fishery.sec4.limited, n.held.fishery.sec4.halsab),
            by = c("File.Number", "Batch.Year")) %>%
  left_join(fished_entry_owner_year, by = c("File.Number", "Batch.Year")) %>%
  mutate(
    across(c(n.held.fishery.sec4, n.held.fishery.sec4.limited, n.held.fishery.sec4.halsab,
             n.fished.fishery.year, n.fished.lim, n.fished.halsab), ~ replace_na(.x, 0)),
    n.held.lim        = n.held.fishery.sec4.limited,
    n.held.halsab     = n.held.fishery.sec4.halsab,
    n.held.nonlim     = n.held.fishery.sec4 - n.held.lim,
    n.held.other      = n.held.nonlim - n.held.halsab,
    n.fished.nonlim   = n.fished.fishery.year - n.fished.lim,
    n.fished.other    = n.fished.nonlim - n.fished.halsab,
    n.unfished.total  = pmax(0, n.held.fishery.sec4 - n.fished.fishery.year),
    n.unfished.lim    = pmax(0, n.held.lim - n.fished.lim),
    n.unfished.nonlim = pmax(0, n.held.nonlim - n.fished.nonlim),
    n.unfished.halsab = pmax(0, n.held.halsab - n.fished.halsab),
    n.unfished.other  = pmax(0, n.held.other - n.fished.other)
  )

cat("\n===== Active owner-years, mean held, fished and unfished fisheries by entry status =====\n")
print(entry_owner_year %>%
        summarise(across(c(n.held.fishery.sec4, n.held.lim, n.held.halsab, n.held.other,
                           n.fished.fishery.year, n.fished.lim, n.fished.halsab, n.fished.other,
                           n.unfished.total, n.unfished.lim, n.unfished.halsab, n.unfished.other), mean)) %>%
        pivot_longer(everything(), names_to = "count", values_to = "mean.per.owner.year") %>%
        mutate(mean.per.owner.year = round(mean.per.owner.year, 4)), n = Inf)

cat("\nActive owner-years where a group's fished count runs above its held count (the floor binds) -",
    "total", sum(entry_owner_year$n.fished.fishery.year > entry_owner_year$n.held.fishery.sec4),
    ", limited", sum(entry_owner_year$n.fished.lim > entry_owner_year$n.held.lim),
    ", halibut-sablefish", sum(entry_owner_year$n.fished.halsab > entry_owner_year$n.held.halsab),
    ", other", sum(entry_owner_year$n.fished.other > entry_owner_year$n.held.other),
    ", of", nrow(entry_owner_year), "\n")

# ============================================================================
# 2. Window averages and the Table 4b-rolling sample
# ============================================================================

entry_window <- entry_owner_year %>%
  inner_join(owner_year_window_eligible.rolling %>% select(File.Number, Batch.Year, window.start),
             by = c("File.Number", "Batch.Year"), relationship = "many-to-many") %>%
  group_by(File.Number, window.start) %>%
  summarise(across(c(n.unfished.total, n.unfished.lim, n.unfished.nonlim, n.unfished.halsab,
                     n.unfished.other, n.held.lim, n.held.nonlim),
                   ~ mean(.x), .names = "{.col}.avg"),
            .groups = "drop")

# Same filters as 05b_'s owner_analysis.rolling and owner_extmargin.rolling
owner_entry.rolling <- owner_window_summary.rolling %>%
  filter(is.finite(rev.cv), !is.na(n.held.avg), !is.na(n.fished.avg), !is.na(n.unfished.avg))
n_before_join <- nrow(owner_entry.rolling)
owner_entry.rolling <- owner_entry.rolling %>%
  inner_join(entry_window, by = c("File.Number", "window.start")) %>%
  mutate(Phi_sq = Phi^2)

cat("\nTable 4b-rolling (owner) sample -", n_before_join, "owner-windows,",
    nrow(owner_entry.rolling), "after joining the entry-status counts (should be the same)\n")

# The rebuilt total should reproduce 01b_'s n.unfished.avg exactly. If it
# does not, the panel and the rolling panel come from different builds, or
# this script's count differs from 01b_'s, and the split should not be
# trusted until that is sorted out.
max_total_diff <- max(abs(owner_entry.rolling$n.unfished.total.avg - owner_entry.rolling$n.unfished.avg))
cat("Largest gap between the rebuilt unfished total and 01b_'s n.unfished.avg -", signif(max_total_diff, 3),
    if (max_total_diff > 1e-8) " *** should be 0, inspect before trusting the split ***" else "", "\n")

parts_excess <- owner_entry.rolling$n.unfished.lim.avg + owner_entry.rolling$n.unfished.nonlim.avg -
  owner_entry.rolling$n.unfished.avg
cat("Owner-windows where limited plus non-limited unfished exceeds the total (separate floors) -",
    sum(parts_excess > 1e-8), "of", nrow(owner_entry.rolling), ", mean excess among them -",
    round(mean(parts_excess[parts_excess > 1e-8]), 4), "\n")

cat("\n===== Table 4b-rolling (owner) sample, unfished counts by entry status =====\n")
entry_vars <- c("n.unfished.avg", "n.unfished.lim.avg", "n.unfished.nonlim.avg",
                "n.unfished.halsab.avg", "n.unfished.other.avg")
print(map_dfr(entry_vars, function(v) {
  x <- owner_entry.rolling[[v]]
  tibble(variable = v, mean = round(mean(x), 4), sd = round(sd(x), 4), share.above.zero = round(mean(x > 0), 4))
}), n = Inf)

cat("\nCorrelations among the split regressors and Table 4b's other regressors (Pearson)\n")
print(round(cor(owner_entry.rolling %>%
                  select(n.unfished.lim.avg, n.unfished.halsab.avg, n.unfished.other.avg,
                         n.fished.avg, H_LR, Phi)), 3))

# ============================================================================
# 3. Models, table and summary
# ============================================================================

cl <- ~ File.Number + window.start
fe_prime <- "prime.fishery.window + window.start"
fe_owner <- "File.Number + window.start"
fit <- function(rhs, fe = fe_prime, d = owner_entry.rolling) {
  feols(as.formula(paste("rev.cv ~", rhs, "|", fe)), data = d, cluster = cl)
}

# Every variable (the outcome too) standardized within the estimation sample,
# as 05b_ does for its standardized column
fit_z <- function(rhs, fe = fe_prime) {
  vars <- c("rev.cv", trimws(strsplit(rhs, "+", fixed = TRUE)[[1]]))
  fit(rhs, fe, owner_entry.rolling %>% mutate(across(all_of(vars), ~ as.numeric(scale(.x)))))
}

# Two-sided test that two coefficients are equal, with the same t degrees of
# freedom fixest uses for the coefficient p-values (as in 05d_)
equal_test <- function(m, a, b) {
  V <- vcov(m)
  d <- unname(coef(m)[a] - coef(m)[b])
  se <- sqrt(V[a, a] + V[b, b] - 2 * V[a, b])
  c(diff = d, se = se, p = 2 * pt(-abs(d / se), df = degrees_freedom(m, "t")))
}
fmt_p <- function(t) if (is.null(t)) "" else if (t[["p"]] < 0.001) "$<$0.001" else sprintf("%.3f", t[["p"]])

base_rhs <- "n.unfished.avg + n.fished.avg + H_LR + Phi"
split2   <- "n.unfished.lim.avg + n.unfished.nonlim.avg + n.fished.avg + H_LR + Phi"
split3   <- "n.unfished.lim.avg + n.unfished.halsab.avg + n.unfished.other.avg + n.fished.avg + H_LR + Phi"

models <- list(
  unsplit   = fit(base_rhs),
  split     = fit(split2),
  split_z   = fit_z(split2),
  split_ofe = fit(split2, fe_owner),
  split_sq  = fit(paste(split2, "+ Phi_sq")),
  three     = fit(split3)
)
model_headers <- c("Unsplit", "Split", "Split (z)", "Split (owner FE)", "Split ($\\Phi^2$)", "Three-way")

tests_lim_nonlim <- list(NULL, equal_test(models$split, "n.unfished.lim.avg", "n.unfished.nonlim.avg"), NULL,
                         equal_test(models$split_ofe, "n.unfished.lim.avg", "n.unfished.nonlim.avg"),
                         equal_test(models$split_sq, "n.unfished.lim.avg", "n.unfished.nonlim.avg"), NULL)
test_lim_other    <- equal_test(models$three, "n.unfished.lim.avg", "n.unfished.other.avg")
test_lim_halsab   <- equal_test(models$three, "n.unfished.lim.avg", "n.unfished.halsab.avg")
test_halsab_other <- equal_test(models$three, "n.unfished.halsab.avg", "n.unfished.other.avg")

dict_tex <- c(
  TABLE4_DICT,
  n.unfished.lim.avg    = "Held count, unfished, limited entry",
  n.unfished.nonlim.avg = "Held count, unfished, not limited",
  n.unfished.halsab.avg = "Held count, unfished, halibut and sablefish",
  n.unfished.other.avg  = "Held count, unfished, other not limited"
)
blank_but_last <- function(x) c(rep("", length(models) - 1), x)

# The split rows sit together at the top, then the rows every column shares.
# The "%" prefix matches the original variable names, not the dict labels.
row_order <- c("%^n.unfished.avg$", "%^n.unfished.lim.avg$", "%^n.unfished.nonlim.avg$",
               "%^n.unfished.halsab.avg$", "%^n.unfished.other.avg$", "%^n.fished.avg$",
               "%^H_LR$", "%^Phi$", "%^Phi_sq$")

etable(
  models,
  headers = model_headers,
  dict = dict_tex,
  order = row_order,
  extralines = list(
    "_Equal unfished coefficients, limited and not limited, $p$" = sapply(tests_lim_nonlim, fmt_p),
    "_Equal unfished coefficients, limited and other, $p$"       = blank_but_last(fmt_p(test_lim_other)),
    "_Equal unfished coefficients, limited and halibut-sablefish, $p$" = blank_but_last(fmt_p(test_lim_halsab))
  ),
  tex = TRUE,
  file = file.path(table_dir, "table4b_entry_status_rolling_owner.tex"),
  replace = TRUE
)
cat("\nWrote table4b_entry_status_rolling_owner.tex\n")

cat("\n===== Table 4b-rolling (owner), unfished count split by entry status =====\n")
print(etable(models, headers = gsub("$\\Phi^2$", "Phi^2", model_headers, fixed = TRUE), order = row_order,
             signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))

cat("\nUnsplit unfished coefficient (column 1) -", round(coef(models$unsplit)[["n.unfished.avg"]], 4),
    ", compare with Table 4b-rolling column 3 from 05b_, the two should match\n")
for (k in c(2, 4, 5)) {
  t <- tests_lim_nonlim[[k]]
  cat("Equal limited and non-limited unfished coefficients,", names(models)[k], "- difference",
      round(t[["diff"]], 4), "( se", round(t[["se"]], 4), "), p", signif(t[["p"]], 3), "\n")
}
for (tst in list(list("limited vs other", test_lim_other), list("limited vs halibut-sablefish", test_lim_halsab),
                 list("halibut-sablefish vs other", test_halsab_other))) {
  cat("Three-way, equal unfished coefficients,", tst[[1]], "- difference", round(tst[[2]][["diff"]], 4),
      "( se", round(tst[[2]][["se"]], 4), "), p", signif(tst[[2]][["p"]], 3), "\n")
}

# Standardized three-way model, printed only, so the size of each group's
# coefficient can be read per standard deviation of its own count
model_three_z <- fit_z(split3)
cat("\n----- Three-way split, standardized (printed only) -----\n")
print(etable(model_three_z, signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))

summary_tbl <- bind_rows(
  map_dfr(names(models), function(k) {
    m <- models[[k]]
    tibble(model = k, n = nobs(m), term = names(coef(m)), coef = unname(coef(m)),
           se = unname(se(m)), p = unname(pvalue(m)))
  }),
  tibble(model = "three_z", n = nobs(model_three_z), term = names(coef(model_three_z)),
         coef = unname(coef(model_three_z)), se = unname(se(model_three_z)), p = unname(pvalue(model_three_z))),
  map_dfr(c(2, 4, 5), function(k) {
    t <- tests_lim_nonlim[[k]]
    tibble(model = names(models)[k], n = nobs(models[[k]]), term = "equal lim vs nonlim",
           coef = t[["diff"]], se = t[["se"]], p = t[["p"]])
  }),
  tibble(model = "three", n = nobs(models$three),
         term = c("equal lim vs other", "equal lim vs halsab", "equal halsab vs other"),
         coef = c(test_lim_other[["diff"]], test_lim_halsab[["diff"]], test_halsab_other[["diff"]]),
         se = c(test_lim_other[["se"]], test_lim_halsab[["se"]], test_halsab_other[["se"]]),
         p = c(test_lim_other[["p"]], test_lim_halsab[["p"]], test_halsab_other[["p"]]))
)
write.csv(summary_tbl, file.path(table_dir, "table4b_entry_status_summary_rolling_owner.csv"), row.names = FALSE)
cat("Wrote table4b_entry_status_summary_rolling_owner.csv\n")

# ============================================================================
# 4. Halibut and sablefish, on-and-off participation check (printed only)
# ============================================================================
# The three-way column puts the whole positive unfished coefficient on the
# halibut and sablefish cards. A card with no quota behind it gives no
# access, so an unfished card may mark a year in which an owner who usually
# fishes halibut or sablefish did not. Such years are low-revenue years
# almost by construction, which would raise CV directly (Phi only partly
# absorbs it, because Phi tracks shares and not the revenue level). This
# check sorts the owner-windows with any unfished halibut-sablefish card by
# how the group was used across the window's eligible years.
#   never fished   no halibut-sablefish landings in any year of the window
#   on and off     at least one year with the group held but none of it
#                  fished, and at least one year with some of it fished
#   every year     some of it fished in every year it was held, so the
#                  unfished count comes only from extra cards (for example
#                  a sablefish card held next to a fished halibut card)
# and interacts the halibut-sablefish unfished count with each type. If the
# coefficient sits on the on-and-off windows, the mechanical reading fits
# better than one about idle backup capacity.

halsab_window <- entry_owner_year %>%
  inner_join(owner_year_window_eligible.rolling %>% select(File.Number, Batch.Year, window.start),
             by = c("File.Number", "Batch.Year"), relationship = "many-to-many") %>%
  group_by(File.Number, window.start) %>%
  summarise(yrs.halsab.idle   = sum(n.held.halsab > 0 & n.fished.halsab == 0),
            yrs.halsab.fished = sum(n.fished.halsab > 0),
            .groups = "drop")

owner_halsab.rolling <- owner_entry.rolling %>%
  inner_join(halsab_window, by = c("File.Number", "window.start")) %>%
  mutate(
    halsab.type = case_when(
      n.unfished.halsab.avg == 0                  ~ "none",
      yrs.halsab.fished == 0                      ~ "never fished",
      yrs.halsab.idle > 0                         ~ "on and off",
      TRUE                                        ~ "every year"
    ),
    d.halsab.never  = as.numeric(halsab.type == "never fished"),
    d.halsab.onoff  = as.numeric(halsab.type == "on and off"),
    d.halsab.every  = as.numeric(halsab.type == "every year"),
    u.halsab.never  = n.unfished.halsab.avg * d.halsab.never,
    u.halsab.onoff  = n.unfished.halsab.avg * d.halsab.onoff,
    u.halsab.every  = n.unfished.halsab.avg * d.halsab.every
  )
stopifnot(nrow(owner_halsab.rolling) == nrow(owner_entry.rolling))

cat("\n===== Halibut-sablefish unfished count by how the group was used in the window =====\n")
halsab_types <- owner_halsab.rolling %>%
  group_by(halsab.type) %>%
  summarise(n.windows = n(),
            mean.unfished.halsab = mean(n.unfished.halsab.avg),
            share.of.halsab.unfished = sum(n.unfished.halsab.avg) / sum(owner_halsab.rolling$n.unfished.halsab.avg),
            mean.rev.cv = mean(rev.cv), mean.Phi = mean(Phi),
            .groups = "drop") %>%
  mutate(across(where(is.double), ~ round(.x, 4)))
print(halsab_types, n = Inf)

rhs_types <- paste("n.unfished.lim.avg + n.unfished.other.avg + u.halsab.never + u.halsab.onoff +",
                   "u.halsab.every + n.fished.avg + H_LR + Phi")
model_types   <- fit(rhs_types, d = owner_halsab.rolling)
model_types_d <- fit(paste(rhs_types, "+ d.halsab.never + d.halsab.onoff + d.halsab.every"),
                     d = owner_halsab.rolling)
cat("\n----- Three-way split, halibut-sablefish part by window type (printed only) -----\n")
print(etable(models$three, model_types, model_types_d,
             headers = c("Three-way", "By type", "By type + dummies"),
             signif.code = c("***" = 0.01, "**" = 0.05, "*" = 0.10)))
test_onoff_never <- equal_test(model_types_d, "u.halsab.onoff", "u.halsab.never")
cat("Equal on-and-off and never-fished coefficients, with dummies - difference",
    round(test_onoff_never[["diff"]], 4), "( se", round(test_onoff_never[["se"]], 4), "), p",
    signif(test_onoff_never[["p"]], 3), "\n")

write.csv(bind_rows(
  halsab_types %>% mutate(model = "types", term = paste("sample", halsab.type)) %>%
    transmute(model, term, n = n.windows, coef = mean.unfished.halsab, se = NA_real_, p = NA_real_),
  map_dfr(list(types = model_types, types_d = model_types_d), function(m) {
    tibble(n = nobs(m), term = names(coef(m)), coef = unname(coef(m)), se = unname(se(m)), p = unname(pvalue(m)))
  }, .id = "model"),
  tibble(model = "types_d", term = "equal onoff vs never", n = nobs(model_types_d),
         coef = test_onoff_never[["diff"]], se = test_onoff_never[["se"]], p = test_onoff_never[["p"]])
), file.path(table_dir, "table4b_entry_status_halsab_types_rolling_owner.csv"), row.names = FALSE)
cat("Wrote table4b_entry_status_halsab_types_rolling_owner.csv (in the sample rows, coef is the mean",
    "halibut-sablefish unfished count)\n")
