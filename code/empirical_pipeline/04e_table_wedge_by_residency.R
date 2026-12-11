# Chapter 3 empirical pipeline, companion to Table 3 (Chapter3_outline.md Section 3)
#
# The held-versus-fished wedge, split by the owner's residency
# (CFEC.Permit.Holder.Residency, File.Number level). chapter3_plan.md flags
# this as an optional heterogeneity cut, and also flags a confound, permits
# that fail to match a vessel already skew out-of-state (Section 6), so a
# raw residency gap in the wedge could just be reading permit-match quality
# rather than real behavioral heterogeneity. This table reports both the
# with-unmatched and without-unmatched wedge by residency group side by
# side, so a reader can see directly how much of any residency gap survives
# dropping the vessel-unmatched permits. 01_build_panel.R's own Section 7
# prints the match-rate-by-residency number this comparison is checked
# against.
#
# residency is only observable on fish-ticket rows (01_build_panel.R
# Section 2, the permit register carries no residency field), and is
# attached at the File.Number level as the MODAL value across that owner's
# entire ticket history, not year by year, so it covers owner-years with no
# tickets too (held but entirely unfished that year) as long as the same
# File.Number fished in some OTHER year of the panel. An owner who never
# generated a single ticket across the whole 1991-2021 panel (held-only,
# every year) has no residency observation at all and is dropped from this
# table rather than assigned a value. See owner_residency_lookup's own
# construction in 01_build_panel.R Section 2 for the mover/noise diagnostic
# on how often a File.Number's ticket rows carry more than one residency
# value.
#
# Reads intermediate data/ch3_panel.rdata built by 01_build_panel.R.
#
# The table has two panels (chat 2026-12-04, to match Figure 1's two panels).
# Panel A uses every held permit, as before. Panel B keeps only permits in
# fisheries CFEC classes as limited entry that year (cfec_limited_status.csv,
# the same source and the same "historical-outside-range" filter as
# 01_build_panel.R Section 5). Panel B is built here from owner_fishery_year
# with the same formulas owner_year uses (01_build_panel.R Section 7), so the
# panel itself does not need to be rebuilt. An owner-year enters panel B only
# if it holds at least one limited-entry permit.

source("code/empirical_pipeline/00_setup.R")

if (!exists("owner_year") || !exists("owner_fishery_year")) load(panel_path)

owner_year_valid <- owner_year %>% filter(n.held.fishery > 0)

limited_status <- read.csv(file.path(intermediate_dir, "cfec_limited_status.csv"),
                           stringsAsFactors = FALSE) %>%
  filter(source != "historical-outside-range") %>%
  transmute(Fishery, Batch.Year = as.integer(Batch.Year), limited = as.logical(limited))

# Every summed quantity in owner_year is conditioned on held, so filtering to
# held rows first gives the same numbers on the limited subset. residency is
# constant within File.Number (owner_residency_lookup), so grouping on it
# only carries it through.
owner_year_limited <- owner_fishery_year %>%
  filter(held) %>%
  left_join(limited_status, by = c("Fishery", "Batch.Year")) %>%
  filter(replace_na(limited, FALSE)) %>%
  group_by(File.Number, Batch.Year, residency) %>%
  summarise(
    n.held.fishery             = n(),
    n.unfished.fishery         = sum(!fished),
    fished.value               = sum(revenue[fished], na.rm = TRUE),
    forgone.value              = sum(replace_na(fleet_mean_revenue[!fished], 0)),
    n.held.fishery.matched     = sum(held.vessel.matched),
    n.unfished.fishery.matched = sum(held.vessel.matched & !fished),
    .groups = "drop"
  ) %>%
  mutate(
    unused.count.share = n.unfished.fishery / n.held.fishery,
    unused.count.share.matched = if_else(n.held.fishery.matched > 0,
                                          n.unfished.fishery.matched / n.held.fishery.matched, NA_real_),
    unused.value.share = if_else((forgone.value + fished.value) > 0,
                                  forgone.value / (forgone.value + fished.value), NA_real_)
  )

cat("\n===== Limited-entry owner-years (at least one held limited-entry permit) =====\n")
cat("Owner-years:", nrow(owner_year_limited), "of", nrow(owner_year_valid), "with any held permit (",
    round(100 * nrow(owner_year_limited) / nrow(owner_year_valid), 1), "% )\n")
cat("Limited-entry permits held, share of all held fishery-years:",
    round(sum(owner_year_limited$n.held.fishery) / sum(owner_year_valid$n.held.fishery), 4), "\n")

cat("\n===== Residency coverage, owner-years with n.held.fishery > 0 =====\n")
cat("Non-missing residency:", sum(!is.na(owner_year_valid$residency)), "of", nrow(owner_year_valid),
    "(", round(100 * mean(!is.na(owner_year_valid$residency)), 1), "% )\n")
cat("Distinct residency values seen (CHECK these against the real category labels",
    "before writing anything about them, not yet confirmed from inside this script):\n")
print(owner_year_valid %>% count(residency, sort = TRUE), n = Inf)

# A residency category held by only a handful of owner-years would show a
# noisy mean off a tiny denominator, same reasoning as 04b_'s
# MIN_HELD_FOR_RANKING. Floor is on owner-years, not distinct owners.
MIN_OWNER_YEARS_FOR_RESIDENCY_TABLE <- 30

# Same row order in both panels (R, N, U, then anything else by size), so
# the two panels line up when read side by side.
RESIDENCY_ORDER <- c("R", "N", "U")

summarise_residency_wedge <- function(owner_years) {
  owner_years %>%
    filter(!is.na(residency)) %>%
    group_by(residency) %>%
    summarise(
      n.owner.years               = n(),
      n.distinct.owners           = n_distinct(File.Number),
      unused.count.share.with     = mean(unused.count.share, na.rm = TRUE),
      unused.count.share.without  = mean(unused.count.share.matched, na.rm = TRUE),
      unused.value.share.with     = mean(unused.value.share, na.rm = TRUE),
      n.held.fishery.mean         = mean(n.held.fishery, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(n.owner.years >= MIN_OWNER_YEARS_FOR_RESIDENCY_TABLE) %>%
    arrange(factor(residency, levels = RESIDENCY_ORDER), desc(n.owner.years)) %>%
    # How much of a residency group's "with unmatched" wedge survives
    # dropping the vessel-unmatched permits, directly checking the confound
    # this table's own header comment describes.
    mutate(gap.from.unmatched = unused.count.share.with - unused.count.share.without)
}

residency_wedge         <- summarise_residency_wedge(owner_year_valid)
residency_wedge_limited <- summarise_residency_wedge(owner_year_limited)

print_residency_wedge <- function(wedge, label) {
  cat("\n===== Held-versus-fished wedge by residency,", label,
      "(floor", MIN_OWNER_YEARS_FOR_RESIDENCY_TABLE, "owner-years) =====\n")
  print(wedge %>%
          mutate(across(c(unused.count.share.with, unused.count.share.without,
                          unused.value.share.with, n.held.fishery.mean, gap.from.unmatched),
                        ~round(.x, 4))),
        n = Inf, width = Inf)
}
print_residency_wedge(residency_wedge, "panel A, all fisheries")
print_residency_wedge(residency_wedge_limited, "panel B, limited-entry fisheries only")

# The tabular is written by hand rather than through xtable, because the two
# panel header rows are easier to place this way. floating is still off and
# caption and label live in chapter3_writeup.tex's own table wrapper, so the
# writeup can keep wrapping it in resizebox. shortstack (core LaTeX) wraps
# the four wordy headers onto two lines so the table fits the page width.
residency_table_headers <- c(
  "Residency",
  "Owner-years",
  "\\shortstack{Unused count share\\\\with unmatched}",
  "\\shortstack{Unused count share\\\\without unmatched}",
  "\\shortstack{Unused value share\\\\with unmatched}",
  "\\shortstack{Permits held\\\\per owner-year}"
)

# Residency codes written out in the table (a committee member asked for
# this on the v4 PDF, 2026-12-10). A code not in this list prints as is.
RESIDENCY_LABELS <- c(R = "Resident", N = "Nonresident", U = "Unknown")

residency_table_rows <- function(wedge) {
  sprintf("%s & %s & %.4f & %.4f & %.4f & %.4f \\\\",
          coalesce(unname(RESIDENCY_LABELS[wedge$residency]), wedge$residency),
          formatC(wedge$n.owner.years, big.mark = ",", format = "d"),
          wedge$unused.count.share.with,
          wedge$unused.count.share.without,
          wedge$unused.value.share.with,
          wedge$n.held.fishery.mean)
}

n_cols <- length(residency_table_headers)
# Each panel title is followed by an empty row so it reads as a title rather
# than as the first row of the panel (chat 2026-12-04)
panel_header <- function(text) c(
  sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", n_cols, text),
  sprintf("\\multicolumn{%d}{l}{} \\\\", n_cols)
)

table3_lines <- c(
  paste0("% Written by 04e_table_wedge_by_residency.R on ", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "\\begin{tabular}{lrrrrr}",
  "\\hline",
  paste0(paste(residency_table_headers, collapse = " & "), " \\\\"),
  "\\hline",
  panel_header("A. All fisheries"),
  residency_table_rows(residency_wedge),
  "\\hline",
  panel_header("B. Limited-entry fisheries only"),
  residency_table_rows(residency_wedge_limited),
  "\\hline",
  "\\end{tabular}"
)

writeLines(table3_lines, file.path(table_dir, "table3_wedge_by_residency.tex"))
cat(table3_lines, sep = "\n")
cat("Wrote table3_wedge_by_residency.tex to", table_dir, "\n")
