# Chapter 3 empirical pipeline, Chapter3_outline.md Section 3
#
# Figure 1. Fleet-wide time series of the mean unused share (count, value,
#           and a permit-serial-level count that is stacking-aware).
# Figure 2. Distribution of the unused share across vessels, by gear class
#           and vessel length.
#
# Figure 2 needs the CFEC vessel register for gear and length, which
# vessel_year alone does not carry. Path below matches chapter3_plan.md
# Section 0.2 ("~/JoeData/clean_data/vessels_clean_1978_2022.csv"). CHECK this
# path and the gear dummy column names once run on the server, they are
# inferred from vessel_clean.R and have not been checked against real headers.

source("code/empirical_pipeline/00_setup.R")

if (!exists("vessel_year")) load(panel_path)

# ============================================================================
# Figure 1. Fleet-wide unused share over time (count and value)
# ============================================================================

# Count share (fishery-class) vs count share (permit-serial) is the direct
# comparison for the permit-stacking decision, see NOTES_prior_prototype.md.
# The fishery-class version collapses a vessel's stacked permits within one
# Fishery code (e.g. two "S03T" serials) into a single held/fished fact, so
# it reads unused.count.share.permit >= unused.count.share whenever stacking
# is present, since the permit-serial version can see an idle second serial
# that the fishery-class version cannot.
if (!exists("vessel_year_limited")) load(panel_path)

# Left panel uses every fishery, right panel only fisheries CFEC labels
# Limited (vessel_year_limited, 01_build_panel.R Section 5). Same three
# measures and same vessel-year averaging in both panels.
fig1_all <- vessel_year %>%
  filter(n.held.fishery > 0) %>%
  group_by(Batch.Year) %>%
  summarise(
    `Count share (fishery-class)` = mean(unused.count.share, na.rm = TRUE),
    `Count share (permit-serial)` = mean(unused.count.share.permit, na.rm = TRUE),
    `Value share`                 = mean(unused.value.share, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(panel = "All fisheries")

fig1_limited <- vessel_year_limited %>%
  filter(n.held.lim > 0) %>%
  group_by(Batch.Year) %>%
  summarise(
    `Count share (fishery-class)` = mean(unused.count.share.lim, na.rm = TRUE),
    `Count share (permit-serial)` = mean(unused.count.share.permit.lim, na.rm = TRUE),
    `Value share`                 = mean(unused.value.share.lim, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(panel = "Limited-entry fisheries only")

fig1_data <- bind_rows(fig1_all, fig1_limited) %>%
  pivot_longer(c(`Count share (fishery-class)`, `Count share (permit-serial)`, `Value share`),
               names_to = "measure", values_to = "mean_unused_share") %>%
  mutate(panel = factor(panel, levels = c("All fisheries", "Limited-entry fisheries only")))

# Values behind both panels, written out so the numbers quoted in the
# writeup can be checked without reading them off the figure.
fig1_wide <- fig1_data %>%
  pivot_wider(names_from = measure, values_from = mean_unused_share) %>%
  arrange(panel, Batch.Year)
write.csv(fig1_wide, file.path(table_dir, "figure1_unused_share_timeseries.csv"), row.names = FALSE)
cat("Wrote figure1_unused_share_timeseries.csv to", table_dir, "\n")

# Years shaded in Figure 1. Compared with CFEC's published permit counts
# (diagnostic_external_benchmark_bit.R), our tickets record about 9 percent
# fewer fished permits in 1991 to 1995 and about 4 percent fewer in 1996 to
# 1999, while held counts match. From 2000 on the fished counts match too.
# Missing tickets make held permits look unfished, so the shaded unused shares
# are likely too high. Added 2026-12-08 for the committee revision.
FIG1_SHORT_TICKET_YEARS <- c(1991, 1999)

figure1 <- fig1_data %>%
  ggplot(aes(x = Batch.Year, y = mean_unused_share, color = measure)) +
  annotate("rect", xmin = FIG1_SHORT_TICKET_YEARS[1] - 0.5, xmax = FIG1_SHORT_TICKET_YEARS[2] + 0.5,
           ymin = -Inf, ymax = Inf, fill = "grey85", alpha = 0.6) +
  annotate("text", x = mean(FIG1_SHORT_TICKET_YEARS), y = -Inf, vjust = -0.6, size = 3,
           colour = "grey30", lineheight = 0.9, label = "Fewer tickets\nthan CFEC counts") +
  geom_line(linewidth = 0.8) +
  facet_wrap(~ panel, ncol = 2) +
  labs(
    # Count vs. value share, and fishery-class vs. permit-serial, are defined
    # in the caption, the legend already names the three series distinctly.
    title = "Mean unused share of held permits, fleet-wide",
    x = "Year", y = "Mean unused share", color = NULL
  ) +
  scale_color_brewer(palette = "Set1") +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(file.path(figure_dir, "figure1_unused_share_timeseries.png"),
       figure1, width = 11, height = 5, dpi = 300)

# ============================================================================
# Figure 2. Distribution across vessels, by gear class and vessel length.
# The main-text version has two panels like Figure 1, all fisheries on top
# and limited-entry fisheries only below. Single-panel open-only and
# limited-only versions are also written for reference.
# ============================================================================

if (!exists("vessel_year_open")) load(panel_path)

vessel_register_path <- "~/JoeData/clean_data/vessels_clean_1978_2022.csv"

GEAR_COLUMNS <- c(
  "Purse.Seine", "Beach.Seine", "Drift.Gill.Net", "Set.Gill.Net",
  "Hand.Troll", "Power.Troll", "Long.Line", "Otter.Trawl", "Pots",
  "Fish.Wheel", "Beam.Trawl", "Scallop.Dredge", "Mechanical.Jig",
  "Double.Otter.Trawl", "Herring.Gill.Net", "Pair.Trawl", "Diving.Hand.Picking"
)

# Figure 2's x-axis order, gear families with similar names grouped next to
# each other (the two seines, the three gill nets, the two trolls, the four
# trawls) rather than the plain alphabetical order a character x-axis would
# default to. Fish Wheel and Unclassified are both dropped inside
# build_figure2 below (Fish Wheel is a non-motorized subsistence gear out of
# place here, Unclassified is "no gear dummy matched" rather than a real
# gear), so neither needs a slot in this ordering.
GEAR_CLASS_ORDER <- c(
  "Purse Seine", "Beach Seine",
  "Drift Gill Net", "Set Gill Net", "Herring Gill Net",
  "Hand Troll", "Power Troll",
  "Otter Trawl", "Double Otter Trawl", "Beam Trawl", "Pair Trawl",
  "Long Line", "Pots", "Scallop Dredge", "Mechanical Jig",
  "Diving Hand Picking"
)

# Long format, one row per (vessel, year, gear class) for every gear dummy
# marked "Yes" that year, plus one "Unclassified" row for a vessel-year
# with no gear dummy marked "Yes" at all. A vessel-year with more than one
# gear dummy "Yes" gets more than one row here on purpose. Replaces the old
# single modal-gear-per-vessel assignment (one gear, picked by a fixed
# priority order, for the vessel's whole career), so a vessel with more
# than one gear type, or one that changed gear partway through its life,
# contributes to every gear box it actually carried, in the specific years
# it carried it, rather than being folded into one label for its whole
# career (chat 2026-10-08, see that thread for the tradeoffs this raised,
# most notably that gear here is what the vessel register says it is
# EQUIPPED for in a given year, not necessarily what it actually fished
# that year, no fix on this side of the data closes that gap).
if (file.exists(vessel_register_path)) {

  # Column types are set here rather than guessed. With guessing, readr
  # picks each type from a sample of rows, and a value that does not fit
  # becomes NA behind a vague "parsing issues" warning (chat 2026-12-04).
  # Every column is read as text except the three numbers this script uses,
  # so a gear flag ("Yes") can never be mistyped, and a malformed number
  # becomes NA and is counted below by column. The unnamed first column
  # (renamed ...1) is a row-number column from write.csv and is not used.
  vessel_register_raw <- read_csv(
    vessel_register_path, show_col_types = FALSE, name_repair = "unique_quiet",
    col_types = cols(ADFG.Number = col_double(), Year = col_double(),
                     Length = col_double(), .default = col_character())
  )
  register_problems <- problems(vessel_register_raw)
  if (nrow(register_problems) > 0) {
    cat("\n===== Vessel register parsing problems, cells set to NA, by column =====\n")
    print(register_problems %>%
            mutate(column = names(vessel_register_raw)[col]) %>%
            count(column, expected, name = "n.cells"),
          n = Inf)
  } else {
    cat("Vessel register read with no parsing problems\n")
  }

  vessel_register <- vessel_register_raw %>%
    rename(Vessel.ADFG.Number = ADFG.Number, Batch.Year = Year) %>%
    mutate(Vessel.ADFG.Number = as.integer(Vessel.ADFG.Number))

  gear_flags_long <- vessel_register %>%
    select(Vessel.ADFG.Number, Batch.Year, Length, any_of(GEAR_COLUMNS)) %>%
    pivot_longer(any_of(GEAR_COLUMNS), names_to = "gear_col", values_to = "flag")

  gear_long <- gear_flags_long %>%
    filter(flag == "Yes") %>%
    mutate(gear_class = gsub("\\.", " ", gear_col)) %>%
    distinct(Vessel.ADFG.Number, Batch.Year, Length, gear_class)

  unclassified_long <- gear_flags_long %>%
    group_by(Vessel.ADFG.Number, Batch.Year, Length) %>%
    summarise(any.yes = any(flag == "Yes", na.rm = TRUE), .groups = "drop") %>%
    filter(!any.yes) %>%
    transmute(Vessel.ADFG.Number, Batch.Year, Length, gear_class = "Unclassified")

  gear_long <- bind_rows(gear_long, unclassified_long)

  # Median length per vessel across its own panel, used only by the
  # appendix vessel-length histogram below. Figure 2 itself now bins length
  # per (vessel, gear class) from only the years that gear was carried
  # (inside build_figure2), not one whole-career length reused in every box
  # a vessel appears in.
  vessel_char <- vessel_register %>%
    group_by(Vessel.ADFG.Number) %>%
    summarise(vessel.length = median(Length, na.rm = TRUE), .groups = "drop")

  LENGTH_BREAKS3 <- c(0, 30, 40, 60, Inf)
  LENGTH_LABELS3 <- c("0-30", "30-40", "40-60", "60+")

  # One call per fishery set (all, limited, open). Joins that set's
  # vessel-year measure onto every (year, gear class) row the vessel
  # carried that year, then averages within (vessel, gear class) over only
  # the matched years, so a vessel that carried two gears in different
  # periods gets its own correct average in each box rather than one
  # blended whole-career number copied into both. Returns the plotted data
  # so the main two-panel figure below can stack two of them.
  prep_figure2 <- function(vessel_year_obj, n_held_col, measure_col, file_name) {
    vessel_year_measure <- vessel_year_obj %>%
      filter(.data[[n_held_col]] > 0) %>%
      transmute(Vessel.ADFG.Number, Batch.Year, measure = .data[[measure_col]])

    df <- vessel_year_measure %>%
      inner_join(gear_long, by = c("Vessel.ADFG.Number", "Batch.Year")) %>%
      group_by(Vessel.ADFG.Number, gear_class) %>%
      summarise(
        mean.unused.count.share = mean(measure, na.rm = TRUE),
        vessel.length           = median(Length, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      mutate(length.bin = cut(vessel.length, breaks = LENGTH_BREAKS3,
                               labels = LENGTH_LABELS3, right = FALSE)) %>%
      filter(!is.na(length.bin))

    # Fish wheel is a non-motorized subsistence/personal-use gear, out of
    # place next to genuine commercial gear classes in a fleet
    # diversification figure. Unclassified is "no gear dummy was Yes this
    # vessel-year" rather than a real gear, left in gear_long so it is not
    # silently lost (it still counts toward the vessel's total, and shows
    # up in the n-per-box table below), but not plotted as its own box.
    # Both dropped from Figure 2 by request.
    n_fish_wheel <- sum(df$gear_class == "Fish Wheel")
    n_unclassified <- sum(df$gear_class == "Unclassified")
    df <- df %>%
      filter(!gear_class %in% c("Fish Wheel", "Unclassified")) %>%
      mutate(gear_class = factor(gear_class, levels = GEAR_CLASS_ORDER))
    cat("Vessel-gear boxes excluded from", file_name, "for Fish Wheel gear class:", n_fish_wheel, "\n")
    cat("Vessel-gear boxes excluded from", file_name, "for Unclassified gear class:", n_unclassified, "\n")

    # n per plotted box (gear class x length bin), the thing chat asked
    # where to check. Printed here and also written to table_dir as a CSV
    # with the same name as the figure, so it does not have to be re-read
    # off the console every time.
    box_counts <- df %>% count(gear_class, length.bin, name = "n")
    cat("\n===== Vessel-gear count per box,", file_name, "=====\n")
    print(box_counts, n = Inf)
    if (exists("table_dir")) {
      counts_file <- paste0(tools::file_path_sans_ext(file_name), "_n_per_box.csv")
      write.csv(box_counts, file.path(table_dir, counts_file), row.names = FALSE)
      cat("Wrote", counts_file, "to", table_dir, "\n")
    }

    df
  }

  # panel_col names a column to facet on (one panel per value, stacked so
  # the 16 gear classes keep their full width), or NULL for a single panel.
  #
  # Boxes with fewer than min_n vessel-gear pairs are dropped, and each box
  # left is labelled with its count above the plot area. Added 2026-12-08
  # after a committee reader asked how many 60-foot-and-over vessels sit
  # behind boxes like diving and hand picking (16 in the all-permits panel).
  # Both layers use the same position_dodge so the labels sit over their box.
  #
  # Accessibility (UC Davis requires WCAG 2.1 AA, 2026-12-11). The counts
  # printed at size 1.5 came out near 3pt in the thesis, too small to read
  # and invisible to a screen reader, so they are off by default and
  # write_figure2_counts_table() below puts the same counts in a LaTeX table
  # for the appendix. Set FIG2_SHOW_COUNTS <- TRUE to draw them again. The
  # fill also changed from ggplot's default hues (2.3 to 2.9:1 against white,
  # told apart by hue alone) to light-to-dark YlGnBu, so vessel length reads
  # as lightness, in order, without relying on color vision. Every box keeps
  # its black outline and the darkest fill still leaves the black median
  # line at 4.8:1.
  FIG2_SHOW_COUNTS <- FALSE
  FIG2_FILLS <- c("#ffffcc", "#a1dab4", "#41b6c4", "#2c7fb8")  # RColorBrewer YlGnBu, lightest four of 5 classes
  plot_figure2 <- function(df, subtitle, file_name, panel_col = NULL, height = 5.5, min_n = 10,
                           show_counts = FIG2_SHOW_COUNTS) {
    group_cols <- c("gear_class", "length.bin", panel_col)
    box_n <- df %>% count(across(all_of(group_cols)), name = "box.n")
    cat("Boxes dropped from", file_name, "for fewer than", min_n, "vessel-gear pairs -",
        sum(box_n$box.n < min_n), "of", nrow(box_n), "\n")
    print(box_n %>% filter(box.n < min_n), n = Inf)
    df <- df %>% semi_join(box_n %>% filter(box.n >= min_n), by = group_cols)
    label_df <- box_n %>% filter(box.n >= min_n)
    dodge <- position_dodge(width = 0.8)
    fig <- df %>%
      ggplot(aes(x = gear_class, y = mean.unused.count.share, fill = length.bin)) +
      geom_boxplot(outlier.size = 0.5, linewidth = 0.3, position = dodge) +
      scale_fill_manual(values = FIG2_FILLS) +
      scale_y_continuous(breaks = seq(0, 1, 0.25), limits = c(0, if (show_counts) 1.2 else 1)) +
      labs(
        title = "Distribution of the unused permit share across vessels",
        subtitle = subtitle,
        x = "Gear class", y = "Mean unused count share (per vessel, per gear carried)", fill = "Length (ft)"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))

    if (show_counts) {
      fig <- fig +
        geom_text(data = label_df, aes(x = gear_class, y = 1.07, label = box.n, group = length.bin),
                  position = dodge, size = 1.5, angle = 90, hjust = 0, inherit.aes = FALSE)
    }

    if (!is.null(panel_col)) fig <- fig + facet_wrap(vars(.data[[panel_col]]), ncol = 1)

    ggsave(file.path(figure_dir, file_name), fig, width = 9, height = height, dpi = 300)
    cat("Wrote", file_name, "\n")
  }

  FIG2_SUBTITLE <- "A vessel appears once per gear type it carried, averaged over the years it carried that gear"

  fig2_all <- prep_figure2(vessel_year, "n.held.fishery", "unused.count.share",
                           "figure2_unused_share_distribution_all.png")
  fig2_limited <- prep_figure2(vessel_year_limited, "n.held.lim", "unused.count.share.lim",
                               "figure2_unused_share_distribution_limited.png")
  fig2_open <- prep_figure2(vessel_year_open, "n.held.open", "unused.count.share.open",
                            "figure2_unused_share_distribution_open.png")

  # Main-text Figure 2 (chat 2026-12-04), laid out like Figure 1, every
  # fishery in the top panel and limited-entry fisheries only in the bottom
  # panel. Overwrites the old single-panel modal-gear version under the same
  # file name, so chapter3_writeup.tex keeps pointing at it.
  fig2_two_panel <- bind_rows(
    fig2_all %>% mutate(panel = "All fisheries"),
    fig2_limited %>% mutate(panel = "Limited-entry fisheries only")
  ) %>%
    mutate(panel = factor(panel, levels = c("All fisheries", "Limited-entry fisheries only")))

  plot_figure2(fig2_two_panel, FIG2_SUBTITLE, "figure2_unused_share_distribution.png",
               panel_col = "panel", height = 10)

  # Counts behind each box of the two-panel Figure 2, as a LaTeX table for the
  # appendix (replaces the in-plot labels, see FIG2_SHOW_COUNTS above). One row
  # per gear class, the four length bins for each panel side by side. Boxes
  # under min_n are not drawn in the figure, so their counts are marked.
  write_figure2_counts_table <- function(df, file_name, min_n = 10) {
    counts <- df %>%
      count(panel, gear_class, length.bin, name = "n") %>%
      mutate(cell = case_when(n < min_n ~ paste0(n, "$^{\\dagger}$"),
                              TRUE ~ format(n, big.mark = ",", trim = TRUE)))
    bins <- levels(droplevels(df$length.bin))
    panels <- levels(df$panel)
    wide <- counts %>%
      select(panel, gear_class, length.bin, cell) %>%
      mutate(key = paste(panel, length.bin, sep = "|")) %>%
      select(-panel, -length.bin) %>%
      pivot_wider(names_from = key, values_from = cell, values_fill = "--") %>%
      arrange(gear_class)
    col_order <- as.vector(outer(bins, panels, function(b, p) paste(p, b, sep = "|")))
    for (k in setdiff(col_order, names(wide))) wide[[k]] <- "--"
    body <- apply(wide, 1, function(r) paste(c(as.character(r[["gear_class"]]), r[col_order]),
                                             collapse = " & "))
    lines <- c(
      paste0("\\begin{tabular}{l", strrep("r", 2 * length(bins)), "}"),
      "\\toprule",
      paste0(" & ", paste0("\\multicolumn{", length(bins), "}{c}{", panels, "}", collapse = " & "), " \\\\"),
      paste0("\\cmidrule(lr){2-", 1 + length(bins), "}\\cmidrule(lr){", 2 + length(bins), "-",
             1 + 2 * length(bins), "}"),
      paste0("Gear class & ", paste(rep(bins, length(panels)), collapse = " & "), " \\\\"),
      "\\midrule",
      paste0(body, " \\\\"),
      "\\bottomrule",
      "\\end{tabular}"
    )
    writeLines(lines, file.path(table_dir, file_name))
    cat("Wrote", file_name, "to", table_dir, "\n")
  }
  write_figure2_counts_table(fig2_two_panel, "table_figure2_n_per_box.tex")

  # Single-panel versions, kept for reference but not used in the writeup.
  plot_figure2(fig2_open, paste("Open-entry fisheries only.", FIG2_SUBTITLE),
               "figure2_unused_share_distribution_open.png")
  plot_figure2(fig2_limited, paste("Limited-entry fisheries only.", FIG2_SUBTITLE),
               "figure2_unused_share_distribution_limited.png")

  # ==========================================================================
  # Appendix figure. Active vessel length distribution, no gear or entry-
  # status split, just the raw size distribution Figure 2's length bins are
  # drawn from.
  # ==========================================================================
  # "Active" matches the chapter's own definition elsewhere (Table 1,
  # Appendix lifetime robustness), vessel_summary$meets.min.years, at least
  # MIN_ACTIVE_YEARS years of positive revenue, not just n.held.fishery > 0
  # in a single year.
  if (!exists("vessel_summary")) load(panel_path)

  active_vessels <- vessel_summary %>% filter(meets.min.years) %>% pull(Vessel.ADFG.Number)

  fig_length_data <- vessel_char %>%
    filter(Vessel.ADFG.Number %in% active_vessels, !is.na(vessel.length))

  # 5ft bins up to 100ft, then one open-ended "100+" bin, so the rare large
  # tender/mothership vessel does not stretch a continuous-binwidth x-axis
  # out past where the rest of the fleet sits.
  length_breaks <- c(seq(0, 100, by = 5), Inf)
  length_labels <- c(paste(seq(0, 95, by = 5), seq(5, 100, by = 5), sep = "-"), "100+")
  n_over_100 <- sum(fig_length_data$vessel.length >= 100)
  cat("Active vessels at or above 100ft, collapsed into the \"100+\" bin:", n_over_100, "\n")

  fig_length_data <- fig_length_data %>%
    mutate(length.bin5 = cut(vessel.length, breaks = length_breaks,
                              labels = length_labels, right = FALSE))

  figure_vessel_length <- fig_length_data %>%
    count(length.bin5) %>%
    ggplot(aes(x = length.bin5, y = n)) +
    geom_col(fill = "steelblue") +
    labs(
      title = "Distribution of active vessel length",
      subtitle = paste0("Vessels active at least ", MIN_ACTIVE_YEARS, " years (n = ",
                         nrow(fig_length_data), ")"),
      x = "Vessel length (feet)", y = "Number of vessels"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(file.path(figure_dir, "figure_active_vessel_length_histogram.png"),
         figure_vessel_length, width = 7, height = 5, dpi = 300)

  cat("Wrote figure_active_vessel_length_histogram.png\n")

} else {
  warning(
    "Vessel register not found at ", vessel_register_path,
    ". Figure 2 needs it for gear class and length, skipping. ",
    "Check the path once running on the server (chapter3_plan.md Section 0.2)."
  )
}

cat("Wrote figure1_unused_share_timeseries.png to", figure_dir, "\n")
