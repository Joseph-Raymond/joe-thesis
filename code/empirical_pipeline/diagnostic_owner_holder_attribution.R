# Chapter 3 empirical pipeline, one-off diagnostic, NOT part of run_all.R.
# Run standalone on the server, from the repo root like the other scripts.
#
# Added 2026-12-08 after a review of the chapter revision.
#
# THE ISSUE. 01_build_panel.R (around line 643) builds
# fished_vessel_fishery_year at vessel x year x fishery and keeps
#     File.Number = first(CFEC.Permit.Holder.Filing.Number)
# and fished_owner_fishery_year (around line 1359) groups that object by
# File.Number. So when two or more permit holders land in the same fishery
# from one vessel in one year (Bristol Bay drift gillnet dual permits, several
# quota holders on one halibut or sablefish boat, dive or herring crews), only
# the holder on the first ticket row counts as having fished, and that holder
# is credited with the whole vessel's revenue in the fishery. The others read
# as held but unfished and earn nothing there. Every owner-level measure is
# built from owner_fishery_year (the fished flag, owner revenue, shares, HHI,
# Phi, CV and the CV decomposition), so all of them may be affected. The
# vessel-level panel is not, because it is keyed on the vessel.
#
# A sign that this matters. Owner-level unused shares by fishery are close to
# CFEC's permit-serial counts where one holder usually fishes one boat (S05B,
# S01K, M06B), and well above them where several holders often land from one
# boat (B06B is 52 percent unused by owner-year against 24 percent by serial,
# S03T 25 against 16).
#
# THIS SCRIPT
#   A. Counts vessel x year x fishery cells with more than one holder filing
#      number on their tickets, overall and by fishery, with their revenue share.
#   B. Rebuilds the owner-level fished side two ways from the same cleaned
#      tickets, the current first()-per-vessel version and a version grouped
#      by the holder's own filing number (the proposed fix).
#   C. Checks that the first() rebuild reproduces the saved owner_fishery_year,
#      then compares the two versions on the held fisheries (unused share by
#      fishery and overall) and on owner-years (revenue and number of fisheries
#      fished).
#   D. Rebuilds the lifetime owner sample of 05_table4_figure3_owner.R under
#      both versions and runs the FWL split (fwl_split in 00_setup.R) on each,
#      after checking that the saved owner_summary gives the same answer as the
#      first() rebuild. This shows whether the chapter's owner-level split
#      moves, without another trip to the server. The rolling owner windows are
#      not rebuilt here, so the lifetime split is a guide to how they move.
#
# Writes to table_dir
#   diagnostic_owner_holder_attribution_by_fishery.csv (unused shares by fishery)
#   diagnostic_owner_holder_attribution_summary.csv (the headline numbers below)
#   diagnostic_owner_holder_attribution_fwl_lifetime.csv (part D)
#
# DECISION RULE. Switch 01_build_panel.R to the by-holder version if either
#   (a) the B06B unused share by holder moves well toward the serial-level 24
#       percent (for example, below 40 percent from 52), or
#   (b) in part D, g1, g2 or Phi's share of the slope moves by more than about
#       one bootstrap standard error between the two versions.
# To switch, replace the fished_owner_fishery_year block in 01_build_panel.R
# with fished_owner_fishery_year_by_holder below, then rerun 01_build_panel.R
# and every owner-level script (02_, 04_, 04b_ to 04g_, 05_ owner,
# rolling_periods/01b_ owner, 05b_ owner, 05e_, 14_) and update the chapter's
# owner-level numbers. Do the FWL reruns on the current panel first, so their
# point estimates can be checked against v3's Table 5.

source("code/empirical_pipeline/00_setup.R")

if (!exists("owner_fishery_year") || !exists("owner_summary") || !exists("MAX_YEAR")) load(panel_path)
deflator <- load_deflator()
load(file.path(intermediate_dir, "catch_data_temp.rdata"))

# Same cleaning as 01_build_panel.R Section 2, in the same order
catch_data_temp$Vessel.ADFG.Number[catch_data_temp$Vessel.ADFG.Number == 62.39] <- 62339
catch_data_temp <- catch_data_temp %>% filter(!(Vessel.ADFG.Number %in% BAD_VESSEL_IDS))
catch_data_temp$Vessel.ADFG.Number <- as.integer(catch_data_temp$Vessel.ADFG.Number)
catch_data_temp[["CFEC.Value..Detail."]][is.na(catch_data_temp[["CFEC.Value..Detail."]])] <- 0
catch_data_temp <- catch_data_temp %>%
  filter(Batch.Year >= MIN_YEAR, Batch.Year <= MAX_YEAR) %>%
  mutate(Fishery = strip_fishery_space(CFEC.Permit.Fishery)) %>%
  filter(Fishery != "")

# ============================================================================
# A. How often more than one holder lands from one vessel in one fishery-year
# ============================================================================
cells <- catch_data_temp %>%
  group_by(Vessel.ADFG.Number, Batch.Year, Fishery) %>%
  summarise(n.holders = n_distinct(CFEC.Permit.Holder.Filing.Number, na.rm = TRUE),
            revenue   = sum(CFEC.Value..Detail., na.rm = TRUE), .groups = "drop")

cat("\n===== A. Vessel-fishery-years with more than one holder filing number =====\n")
cat("Cells:", nrow(cells), ", with more than one holder:", sum(cells$n.holders > 1),
    "(", round(100 * mean(cells$n.holders > 1), 2), "percent ), carrying",
    round(100 * sum(cells$revenue[cells$n.holders > 1]) / sum(cells$revenue), 2), "percent of revenue\n")

multi_by_fishery <- cells %>%
  group_by(Fishery) %>%
  summarise(n.cells             = n(),
            share.multi.holder  = mean(n.holders > 1),
            revenue.share.multi = sum(revenue[n.holders > 1]) / pmax(sum(revenue), 1),
            .groups = "drop")

# ============================================================================
# B. The fished side two ways
# ============================================================================
# Current construction (01_build_panel.R), one holder per vessel-fishery-year
fished_owner_fishery_year_first <- cells %>%
  select(Vessel.ADFG.Number, Batch.Year, Fishery, revenue) %>%
  left_join(
    catch_data_temp %>%
      group_by(Vessel.ADFG.Number, Batch.Year, Fishery) %>%
      summarise(File.Number = first(CFEC.Permit.Holder.Filing.Number), .groups = "drop"),
    by = c("Vessel.ADFG.Number", "Batch.Year", "Fishery")
  ) %>%
  filter(!is.na(File.Number)) %>%
  group_by(File.Number, Batch.Year, Fishery) %>%
  summarise(revenue = sum(revenue, na.rm = TRUE), .groups = "drop")

# Proposed fix, each holder credited with the landings made under their own
# filing number, whatever vessel they were made from
fished_owner_fishery_year_by_holder <- catch_data_temp %>%
  filter(!is.na(CFEC.Permit.Holder.Filing.Number)) %>%
  group_by(File.Number = CFEC.Permit.Holder.Filing.Number, Batch.Year, Fishery) %>%
  summarise(revenue = sum(CFEC.Value..Detail., na.rm = TRUE), .groups = "drop")

cat("\nTotal nominal revenue, first() version", round(sum(fished_owner_fishery_year_first$revenue)),
    ", by-holder version", round(sum(fished_owner_fishery_year_by_holder$revenue)),
    "(these should be approximately equal, the fix moves revenue between holders, and tickets with no",
    "holder filing number are dropped slightly differently by the two versions)\n")

# ============================================================================
# C. Comparisons on the held side and on owner-years
# ============================================================================
held_rows <- owner_fishery_year %>%
  filter(held) %>%
  select(File.Number, Batch.Year, Fishery, fished.saved = fished)

cmp <- held_rows %>%
  left_join(fished_owner_fishery_year_first %>% transmute(File.Number, Batch.Year, Fishery,
                                                          fished.first = revenue > 0),
            by = c("File.Number", "Batch.Year", "Fishery")) %>%
  left_join(fished_owner_fishery_year_by_holder %>% transmute(File.Number, Batch.Year, Fishery,
                                                              fished.holder = revenue > 0),
            by = c("File.Number", "Batch.Year", "Fishery")) %>%
  mutate(fished.first = replace_na(fished.first, FALSE), fished.holder = replace_na(fished.holder, FALSE))

cat("\n===== C. Held owner-fishery-years =====\n")
cat("Agreement of the first() rebuild with the saved owner_fishery_year fished flag:",
    round(mean(cmp$fished.first == cmp$fished.saved), 4),
    "(should be 1 or very close, otherwise the cleaning above does not match 01_)\n")
cat("Unused share of held owner-fishery-years, current", round(mean(!cmp$fished.first), 4),
    ", by holder", round(mean(!cmp$fished.holder), 4), "\n")
cat("Held rows that switch from unfished to fished under the fix:",
    sum(!cmp$fished.first & cmp$fished.holder), ", from fished to unfished:",
    sum(cmp$fished.first & !cmp$fished.holder), "\n")

by_fishery <- cmp %>%
  group_by(Fishery) %>%
  summarise(n.held           = n(),
            unused.current   = mean(!fished.first),
            unused.by.holder = mean(!fished.holder),
            .groups = "drop") %>%
  left_join(multi_by_fishery, by = "Fishery") %>%
  mutate(change = unused.by.holder - unused.current) %>%
  arrange(desc(n.held))

print(by_fishery %>% head(30), width = Inf)
write.csv(by_fishery, file.path(table_dir, "diagnostic_owner_holder_attribution_by_fishery.csv"),
          row.names = FALSE)
cat("Wrote diagnostic_owner_holder_attribution_by_fishery.csv\n")

owner_years <- full_join(
  fished_owner_fishery_year_first %>% filter(revenue > 0) %>%
    group_by(File.Number, Batch.Year) %>%
    summarise(rev.first = sum(revenue), n.fished.first = n(), .groups = "drop"),
  fished_owner_fishery_year_by_holder %>% filter(revenue > 0) %>%
    group_by(File.Number, Batch.Year) %>%
    summarise(rev.holder = sum(revenue), n.fished.holder = n(), .groups = "drop"),
  by = c("File.Number", "Batch.Year")
) %>%
  mutate(across(c(rev.first, rev.holder), ~ replace_na(.x, 0)),
         across(c(n.fished.first, n.fished.holder), ~ replace_na(.x, 0L)))

cat("\n===== C. Owner-years with positive revenue =====\n")
cat("Owner-years, current", sum(owner_years$rev.first > 0), ", by holder", sum(owner_years$rev.holder > 0), "\n")
cat("Share of owner-years whose revenue differs by more than 10 percent:",
    round(mean(abs(owner_years$rev.first - owner_years$rev.holder) > 0.1 * pmax(owner_years$rev.holder, 1)), 4), "\n")
cat("Share of owner-years whose number of fished fisheries differs:",
    round(mean(owner_years$n.fished.first != owner_years$n.fished.holder), 4), "\n")
cat("Multi-fishery owner-years, current", sum(owner_years$n.fished.first >= 2),
    ", by holder", sum(owner_years$n.fished.holder >= 2), "\n")

b06b <- by_fishery %>% filter(Fishery == "B06B")
summary_out <- tibble(
  measure = c("cells.share.multi.holder", "cells.revenue.share.multi.holder",
              "agreement.first.rebuild.vs.saved", "unused.share.held.current", "unused.share.held.by.holder",
              "held.rows.unfished.to.fished", "held.rows.fished.to.unfished",
              "owner.years.positive.revenue.current", "owner.years.positive.revenue.by.holder",
              "share.owner.years.revenue.differs.10pct", "share.owner.years.n.fished.differs",
              "multi.fishery.owner.years.current", "multi.fishery.owner.years.by.holder",
              "B06B.unused.current", "B06B.unused.by.holder"),
  value = c(mean(cells$n.holders > 1), sum(cells$revenue[cells$n.holders > 1]) / sum(cells$revenue),
            mean(cmp$fished.first == cmp$fished.saved), mean(!cmp$fished.first), mean(!cmp$fished.holder),
            sum(!cmp$fished.first & cmp$fished.holder), sum(cmp$fished.first & !cmp$fished.holder),
            sum(owner_years$rev.first > 0), sum(owner_years$rev.holder > 0),
            mean(abs(owner_years$rev.first - owner_years$rev.holder) > 0.1 * pmax(owner_years$rev.holder, 1)),
            mean(owner_years$n.fished.first != owner_years$n.fished.holder),
            sum(owner_years$n.fished.first >= 2), sum(owner_years$n.fished.holder >= 2),
            if (nrow(b06b) == 1) b06b$unused.current else NA_real_,
            if (nrow(b06b) == 1) b06b$unused.by.holder else NA_real_)
)
write.csv(summary_out, file.path(table_dir, "diagnostic_owner_holder_attribution_summary.csv"), row.names = FALSE)
cat("Wrote diagnostic_owner_holder_attribution_summary.csv\n")

# ============================================================================
# D. Lifetime owner FWL split under both versions
# ============================================================================
# Mirrors 01_build_panel.R Section 7 (owner_year, owner_share_panel,
# owner_mean_share, owner_summary, prime_fishery_owner) and the sample rules
# of 05_table4_figure3_owner.R (meets.min.years, finite rev.cv, a prime
# fishery, multi-fishery owners only, primary-fishery fixed effect, clustered
# on the owner). Revenue is deflated with the same deflator as 01.
build_owner_lifetime <- function(fofy) {
  ofy <- fofy %>% filter(revenue > 0) %>% deflate("revenue", deflator)
  oy  <- ofy %>% group_by(File.Number, Batch.Year) %>%
    summarise(owner.year.rev = sum(revenue), .groups = "drop") %>%
    filter(owner.year.rev > 0)
  panel <- ofy %>%
    inner_join(oy, by = c("File.Number", "Batch.Year")) %>%
    transmute(File.Number, Batch.Year, Fishery, share = revenue / owner.year.rev) %>%
    group_by(File.Number) %>%
    complete(Fishery, Batch.Year, fill = list(share = 0)) %>%
    ungroup() %>%
    semi_join(oy, by = c("File.Number", "Batch.Year"))
  ms <- panel %>% group_by(File.Number, Fishery) %>%
    summarise(mean.share.fishery = mean(share), .groups = "drop")
  prime <- ofy %>% group_by(File.Number, Fishery) %>%
    summarise(total.rev = sum(revenue), .groups = "drop") %>%
    group_by(File.Number) %>% slice_max(total.rev, n = 1, with_ties = FALSE) %>% ungroup() %>%
    select(File.Number, prime.fishery = Fishery)
  panel %>%
    left_join(ms, by = c("File.Number", "Fishery")) %>%
    group_by(File.Number) %>%
    summarise(n.years = n_distinct(Batch.Year),
              H_bar   = mean(tapply(share, Batch.Year, function(s) sum(s^2))),
              H_LR    = sum(mean.share.fishery[!duplicated(Fishery)]^2),
              .groups = "drop") %>%
    mutate(Phi = H_bar - H_LR) %>%
    left_join(oy %>% group_by(File.Number) %>%
                summarise(rev.cv = sd(owner.year.rev) / mean(owner.year.rev), .groups = "drop"),
              by = "File.Number") %>%
    left_join(prime, by = "File.Number") %>%
    left_join(ms %>% count(File.Number, name = "n.fisheries.fished"), by = "File.Number") %>%
    filter(n.years >= MIN_ACTIVE_YEARS, is.finite(rev.cv), !is.na(prime.fishery), n.fisheries.fished > 1)
}

saved_multi <- owner_summary %>%
  filter(meets.min.years, is.finite(rev.cv), !is.na(prime.fishery)) %>%
  left_join(owner_mean_share %>% count(File.Number, name = "n.fisheries.fished"), by = "File.Number") %>%
  filter(n.fisheries.fished > 1)
rebuilt_first  <- build_owner_lifetime(fished_owner_fishery_year_first)
rebuilt_holder <- build_owner_lifetime(fished_owner_fishery_year_by_holder)

cat("\n===== D. Lifetime multi-fishery owners =====\n")
cat("Owners, saved", nrow(saved_multi), ", first() rebuild", nrow(rebuilt_first),
    ", by holder", nrow(rebuilt_holder), "\n")

fwl_lifetime <- bind_rows(
  fwl_split(saved_multi,    "prime.fishery", "File.Number", label = "saved owner_summary"),
  fwl_split(rebuilt_first,  "prime.fishery", "File.Number", label = "first() rebuild"),
  fwl_split(rebuilt_holder, "prime.fishery", "File.Number", label = "by holder")
)
print(fwl_lifetime %>% filter(stat %in% c("zeta1", "g1", "g2", "lambda.phi", "share.phi")) %>%
        select(label, n, stat, estimate, boot.se), n = Inf)
cat("The saved and first() rows should match closely (the v3 lifetime owner row has lambda.phi 0.168",
    "and share.phi 0.302). If they do not, the rebuild differs from 01 and the by-holder row is not",
    "a like-for-like comparison.\n")
write.csv(fwl_lifetime, file.path(table_dir, "diagnostic_owner_holder_attribution_fwl_lifetime.csv"),
          row.names = FALSE)
cat("Wrote diagnostic_owner_holder_attribution_fwl_lifetime.csv\n")
