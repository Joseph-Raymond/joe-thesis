# Chapter 3 empirical pipeline. FWL split of the conventional CV-on-Hbar slope.
#
# Collects the CSVs that the Table 4 scripts write with fwl_split() (00_setup.R)
# and writes one LaTeX table for the chapter. Run it after
#   05_table4_figure3.R                        table4_fwl_split_lifetime.csv
#   05_table4_figure3_owner.R                  table4_fwl_split_lifetime_owner.csv
#   rolling_periods/05b_table4_figure3_rolling.R        table4_fwl_split_rolling.csv
#   rolling_periods/05b_table4_figure3_rolling_owner.R  table4_fwl_split_rolling_owner.csv
# A missing CSV is skipped with a message, so the table can be built from
# whichever scripts have been rerun.
#
# Each row reports zeta_1 (CV on Hbar), g_1 and g_2 (CV on H_LR and Phi),
# lambda_Phi (Phi on Hbar), Phi's contribution g_2 * lambda_Phi, and Phi's
# share of zeta_1, with cluster-bootstrap standard errors in parentheses.
# Output is table4_fwl_split.tex in table_dir.

source("code/empirical_pipeline/00_setup.R")

fwl_files <- c("table4_fwl_split_rolling.csv", "table4_fwl_split_rolling_owner.csv",
               "table4_fwl_split_lifetime.csv", "table4_fwl_split_lifetime_owner.csv")

fwl_all <- bind_rows(lapply(fwl_files, function(f) {
  path <- file.path(table_dir, f)
  if (!file.exists(path)) {
    cat("Skipping", f, "(not found, rerun the script that writes it)\n")
    return(NULL)
  }
  read_csv(path, show_col_types = FALSE)
}))
if (nrow(fwl_all) == 0) stop("No FWL CSVs found in ", table_dir)

# Same columns as Table 5 in the chapter (tab:ch3-fwl)
stats_shown <- c("zeta1", "g1", "g2", "lambda.phi", "contrib.hlr", "contrib.phi", "share.phi", "ratio.zeta1.g1")

fmt_num <- function(x, digits = 3) {
  out <- formatC(x, format = "f", digits = digits)
  ifelse(x < 0, paste0("$", out, "$"), out)
}

rows <- fwl_all %>%
  filter(stat %in% stats_shown) %>%
  mutate(stat = factor(stat, levels = stats_shown)) %>%
  arrange(factor(label, levels = unique(fwl_all$label)), stat) %>%
  group_by(label) %>%
  summarise(
    n = first(n),
    est = paste(fmt_num(estimate), collapse = " & "),
    se = paste0("(", formatC(boot.se, format = "f", digits = 3), ")", collapse = " & "),
    .groups = "drop"
  ) %>%
  arrange(factor(label, levels = unique(fwl_all$label)))

tex <- c(
  "\\begin{tabular}{lrcccccccc}",
  "\\toprule",
  "Sample & $N$ & $\\zeta_1$ & $g_1$ & $g_2$ & $\\lambda_\\Phi$ & $g_1 \\lambda_H$ & $g_2 \\lambda_\\Phi$ & $\\Phi$ share & $\\zeta_1 / g_1$ \\\\",
  "\\midrule",
  unlist(lapply(seq_len(nrow(rows)), function(i) {
    c(paste0(rows$label[i], " & ", formatC(rows$n[i], format = "d", big.mark = "{,}"), " & ", rows$est[i], " \\\\"),
      paste0(" & & ", rows$se[i], " \\\\"))
  })),
  "\\bottomrule",
  "\\end{tabular}"
)
writeLines(tex, file.path(table_dir, "table4_fwl_split.tex"))
cat("Wrote table4_fwl_split.tex with", nrow(rows), "rows\n")
