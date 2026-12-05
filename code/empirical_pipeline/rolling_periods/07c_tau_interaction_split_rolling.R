# Chapter 3 empirical pipeline, Table 7-rolling and Table 8-rolling with the
# turnover interaction split between H_LR and Phi, vessel grain
#
# THE QUESTION. Table 7-rolling column (5) interacts within-season turnover
# (tau) with H_bar and finds that the slope of log revenue CV on H_bar is
# steeper for vessel-windows that switch more. Table 4-rolling splits H_bar
# into H_LR (how concentrated the long-run portfolio is) and Phi (how much
# the shares move from year to year) and finds that most of the CV-on-H_bar
# relationship runs through Phi. This script asks which of the two pieces
# carries the tau interaction. It replaces
#
#   H_bar + tau + H_bar x tau
#
# with
#
#   H_LR + Phi + tau + H_LR x tau + Phi x tau
#
# which nests the H_bar model (the H_bar model is the case where the two
# main effects are equal and the two interactions are equal).
#
# THE MODELS. Same sample, fixed effects and clustering as 07b_ (multi-fishery
# vessel-windows with a finite rev.cv and a non-missing tau, clustered by
# vessel and window start year).
#   Table A, tau from the same window (Table 7-rolling's design)
#     (1) H_bar x tau, primary-fishery FE, reproduces Table 7-rolling (5)
#     (2) H_LR x tau + Phi x tau, primary-fishery FE
#     (3) (2) plus H_LR^2, Phi^2 and H_LR x Phi as plain controls
#     (4) H_bar x tau, vessel FE, reproduces Table 7-rolling (6)
#     (5) H_LR x tau + Phi x tau, vessel FE
#     (6) (5) plus the same quadratic controls
#   Table B, the same six columns with tau.pre from the preceding,
#   non-overlapping window (Table 8-rolling's design)
#
# The quadratic controls in (3) and (6) nest 07b_'s I(H_bar^2) curvature
# control (H_bar^2 = H_LR^2 + 2 H_LR Phi + Phi^2) and let each piece have its
# own curvature. That check is what removed the vessel-FE interaction in
# Table 7-rolling, so it is repeated here.
#
# For each split column the script also reports
#   - a test that the two interactions are equal. Because H_LR = H_bar - Phi,
#     refitting the same model with H_bar in place of H_LR (and H_bar x tau
#     in place of H_LR x tau) gives exactly the same fit, and the coefficient
#     on Phi x tau in that refit is (Phi x tau) - (H_LR x tau), with fixest's
#     own clustered SE and p-value
#   - each interaction scaled by one SD of its own variable and one SD of tau
#     (overall SDs for the primary-fishery FE columns, within-vessel SDs for
#     the vessel FE columns), because Phi has a much smaller spread than
#     H_LR and the raw coefficients do not say how much each one matters
#   - the implied slope of log CV on H_LR and on Phi at the 10th, 25th, 50th,
#     75th and 90th percentiles of tau
# and the stride-6 phase check on the two interactions in Table A columns (2)
# and (5). The phase check is printed only and is NOT added to the shared
# rolling_overlap_robustness object, so the appendix overlap table does not
# change.
#
# HOW TO READ IT. If the interaction sits mostly on H_LR x tau, vessels that
# switch more differ in how their CV rises with long-run concentration, so
# the type gradient in Section 6 is about the portfolio itself. If it sits
# mostly on Phi x tau, the gradient runs through year-to-year instability,
# the channel that carries Table 4-rolling. If the equality test does not
# reject, the split adds little to H_bar x tau. Low-switching vessels sit near
# H_LR = 1 and Phi = 0, so a split result that does not survive columns (3)
# and (6) is better read as curvature than as a difference by type.
#
# Reads intermediate data/ch3_rolling_behavioral.rdata (table7_data.rolling
# and table8_data.rolling, saved by 07b_behavioral_heterogeneity_rolling.R,
# which has to run first). Writes
#   Chpt3/output/tables/table7_tau_split_hlr_phi_rolling.tex
#   Chpt3/output/tables/table8_tau_split_hlr_phi_rolling.tex
#   Chpt3/output/tables/tau_split_hlr_phi_summary_rolling.csv
#
# THIS CANNOT BE RUN LOCALLY, same as run_all.R, see 00_setup.R.

source("code/empirical_pipeline/00_setup.R")
source("code/empirical_pipeline/rolling_periods/00b_rolling_periods.R")

rolling_behavioral_path <- file.path(intermediate_dir, "ch3_rolling_behavioral.rdata")
if (!file.exists(rolling_behavioral_path)) {
  stop("Missing ", rolling_behavioral_path,
       ". Run 07b_behavioral_heterogeneity_rolling.R first.")
}
load(rolling_behavioral_path)

# Values printed in the chapter, used only to check that columns (1) and (4)
# reproduce Table 7-rolling (5)-(6) and Table 8-rolling (3)-(4).
CHAPTER_HBAR_TAU <- list(
  A = c(prime = 0.9610, vessel = 0.8188),
  B = c(prime = 1.049,  vessel = 0.4917)
)

TAU_PROBS <- c(0.10, 0.25, 0.50, 0.75, 0.90)

# ============================================================================
# 1. Samples
# ============================================================================
#
# The interaction and quadratic columns are built by hand so the coefficient
# names are fixed and do not depend on how fixest orders interaction terms.
# tau is a generic name for tau.window (Table A) or tau.pre (Table B), so one
# set of formulas serves both tables.

prep_split_data <- function(dat, tau_var, label) {
  needed <- c("Vessel.ADFG.Number", "window.start", "prime.fishery.window",
              "rev.cv", "H_bar", "H_LR", "Phi", tau_var)
  missing_cols <- setdiff(needed, names(dat))
  if (length(missing_cols) > 0) {
    stop(label, " is missing ", paste(missing_cols, collapse = ", "),
         ". Rerun 07b_ so its saved data carry H_LR and Phi.")
  }

  n_in <- nrow(dat)
  out <- dat %>%
    mutate(tau = .data[[tau_var]]) %>%
    filter(is.finite(H_LR), is.finite(Phi), is.finite(tau)) %>%
    mutate(
      H_bar.x.tau = H_bar * tau,
      H_LR.x.tau  = H_LR * tau,
      Phi.x.tau   = Phi * tau,
      H_LR.sq     = H_LR^2,
      Phi.sq      = Phi^2,
      H_LR.x.Phi  = H_LR * Phi
    )

  cat("\n", label, " rows ", nrow(out), " (", n_in - nrow(out),
      " dropped for a missing H_LR, Phi or tau, expected 0), distinct vessels ",
      n_distinct(out$Vessel.ADFG.Number), "\n", sep = "")
  cat("  max |H_bar - (H_LR + Phi)| ", signif(max(abs(out$H_bar - out$H_LR - out$Phi)), 3),
      " (should be about 0)\n", sep = "")
  cat("  correlations with tau. H_bar ", round(cor(out$H_bar, out$tau), 3),
      ", H_LR ", round(cor(out$H_LR, out$tau), 3),
      ", Phi ", round(cor(out$Phi, out$tau), 3), "\n", sep = "")
  out
}

split_A <- prep_split_data(table7_data.rolling, "tau.window", "Table A (tau.window, Table 7-rolling sample)")
split_B <- prep_split_data(table8_data.rolling, "tau.pre",    "Table B (tau.pre, Table 8-rolling sample)")

# Spread of each regressor, overall and within vessel (deviations from the
# vessel's own mean across its windows), used to scale the interactions.
spread_table <- function(dat) {
  vars <- c("H_bar", "H_LR", "Phi", "tau")
  within <- dat %>%
    group_by(Vessel.ADFG.Number) %>%
    mutate(across(all_of(vars), ~ .x - mean(.x))) %>%
    ungroup()
  tibble(
    variable   = vars,
    mean       = sapply(vars, function(v) mean(dat[[v]])),
    sd.overall = sapply(vars, function(v) sd(dat[[v]])),
    sd.within  = sapply(vars, function(v) sd(within[[v]]))
  )
}

spread_A <- spread_table(split_A)
spread_B <- spread_table(split_B)

cat("\nSpread of the regressors, Table A sample\n")
print(as.data.frame(spread_A), digits = 4)
cat("\nSpread of the regressors, Table B sample\n")
print(as.data.frame(spread_B), digits = 4)

# ============================================================================
# 2. Models
# ============================================================================

FE_PRIME  <- "prime.fishery.window + window.start"
FE_VESSEL <- "Vessel.ADFG.Number + window.start"

RHS_HBAR  <- "H_bar + tau + H_bar.x.tau"
RHS_SPLIT <- "H_LR + Phi + tau + H_LR.x.tau + Phi.x.tau"
RHS_QUAD  <- paste(RHS_SPLIT, "+ H_LR.sq + Phi.sq + H_LR.x.Phi")

# The refits used for the equality test. Same column space as RHS_SPLIT and
# RHS_QUAD, so the fit is identical, but the Phi and Phi.x.tau coefficients
# are now differences from the H_LR ones.
RHS_SPLIT_DIFF <- "H_bar + Phi + tau + H_bar.x.tau + Phi.x.tau"
RHS_QUAD_DIFF  <- paste(RHS_SPLIT_DIFF, "+ H_LR.sq + Phi.sq + H_LR.x.Phi")

fit_split <- function(rhs, fe, dat) {
  feols(as.formula(paste("log(rev.cv) ~", rhs, "|", fe)),
        data = dat, cluster = ~Vessel.ADFG.Number + window.start)
}

run_split_set <- function(dat) {
  list(
    hbar_prime   = fit_split(RHS_HBAR,  FE_PRIME,  dat),
    split_prime  = fit_split(RHS_SPLIT, FE_PRIME,  dat),
    quad_prime   = fit_split(RHS_QUAD,  FE_PRIME,  dat),
    hbar_vessel  = fit_split(RHS_HBAR,  FE_VESSEL, dat),
    split_vessel = fit_split(RHS_SPLIT, FE_VESSEL, dat),
    quad_vessel  = fit_split(RHS_QUAD,  FE_VESSEL, dat)
  )
}

run_diff_set <- function(dat) {
  list(
    split_prime  = fit_split(RHS_SPLIT_DIFF, FE_PRIME,  dat),
    quad_prime   = fit_split(RHS_QUAD_DIFF,  FE_PRIME,  dat),
    split_vessel = fit_split(RHS_SPLIT_DIFF, FE_VESSEL, dat),
    quad_vessel  = fit_split(RHS_QUAD_DIFF,  FE_VESSEL, dat)
  )
}

models_A <- run_split_set(split_A)
models_B <- run_split_set(split_B)
diffs_A  <- run_diff_set(split_A)
diffs_B  <- run_diff_set(split_B)

# Columns (1) and (4) should match the chapter's Table 7/8 interaction.
check_reproduction <- function(models, expected, label) {
  got <- c(prime  = unname(coef(models$hbar_prime)["H_bar.x.tau"]),
           vessel = unname(coef(models$hbar_vessel)["H_bar.x.tau"]))
  for (k in names(expected)) {
    ok <- abs(got[[k]] - expected[[k]]) < 0.001
    cat(label, ", H_bar x tau with ", k, " FE ", round(got[[k]], 4),
        " (chapter ", expected[[k]], ")",
        if (ok) "" else "  *** does not match, check that 07b_ was rerun on the same data ***",
        "\n", sep = "")
  }
}

cat("\n")
check_reproduction(models_A, CHAPTER_HBAR_TAU$A, "Table A")
check_reproduction(models_B, CHAPTER_HBAR_TAU$B, "Table B")

# ============================================================================
# 3. Tables
# ============================================================================

make_dict <- function(tau_tex) {
  c(
    "log(rev.cv)"        = "log revenue CV",
    H_bar                = "$\\overline{H}$",
    H_LR                 = "$H^{LR}$",
    Phi                  = "$\\Phi$",
    tau                  = tau_tex,
    H_bar.x.tau          = paste0("$\\overline{H} \\times$ ", tau_tex),
    H_LR.x.tau           = paste0("$H^{LR} \\times$ ", tau_tex),
    Phi.x.tau            = paste0("$\\Phi \\times$ ", tau_tex),
    H_LR.sq              = "$(H^{LR})^2$",
    Phi.sq               = "$\\Phi^2$",
    H_LR.x.Phi           = "$H^{LR} \\times \\Phi$",
    prime.fishery.window = "Primary fishery (window)",
    window.start         = "Window start",
    Vessel.ADFG.Number   = "Vessel"
  )
}

# The fixed-effects rows of the table say which columns use the vessel FE.
SPLIT_HEADERS <- c("$\\overline{H}$", "Split", "Split, quadratic",
                   "$\\overline{H}$", "Split", "Split, quadratic")

write_split_table <- function(models, tau_tex, file_name) {
  etable(
    models$hbar_prime, models$split_prime, models$quad_prime,
    models$hbar_vessel, models$split_vessel, models$quad_vessel,
    headers = SPLIT_HEADERS,
    dict = make_dict(tau_tex),
    tex = TRUE,
    file = file.path(table_dir, file_name),
    replace = TRUE
  )
  print(etable(
    models$hbar_prime, models$split_prime, models$quad_prime,
    models$hbar_vessel, models$split_vessel, models$quad_vessel,
    headers = SPLIT_HEADERS
  ))
  cat("Wrote", file_name, "\n")
}

cat("\n==== Table A, tau from the same window ====\n")
write_split_table(models_A, "$\\tau$", "table7_tau_split_hlr_phi_rolling.tex")
cat("\n==== Table B, tau from the preceding window ====\n")
write_split_table(models_B, "$\\tau_{c}$", "table8_tau_split_hlr_phi_rolling.tex")

# ============================================================================
# 4. Equality test, scaled interactions and implied slopes
# ============================================================================

coef_row <- function(m, term) {
  ct <- coeftable(m)
  if (!(term %in% rownames(ct))) {
    return(tibble(estimate = NA_real_, se = NA_real_, p = NA_real_))
  }
  tibble(estimate = unname(ct[term, 1]), se = unname(ct[term, 2]), p = unname(ct[term, 4]))
}

COLUMN_INFO <- tibble(
  model  = c("hbar_prime", "split_prime", "quad_prime", "hbar_vessel", "split_vessel", "quad_vessel"),
  column = 1:6,
  fe     = rep(c("primary fishery + window", "vessel + window"), each = 3)
)

summarise_set <- function(models, diffs, spread, table_label) {
  sd_of <- function(v, fe) {
    col <- if (fe == "vessel + window") "sd.within" else "sd.overall"
    spread[[col]][spread$variable == v]
  }

  rows <- lapply(seq_len(nrow(COLUMN_INFO)), function(r) {
    info <- COLUMN_INFO[r, ]
    m <- models[[info$model]]
    terms <- intersect(c("H_bar.x.tau", "H_LR.x.tau", "Phi.x.tau", "H_bar", "H_LR", "Phi", "tau"),
                       names(coef(m)))
    out <- bind_rows(lapply(terms, function(tt) {
      base_var <- sub("\\.x\\.tau$", "", tt)
      per_sd <- if (grepl("\\.x\\.tau$", tt)) {
        coef(m)[[tt]] * sd_of(base_var, info$fe) * sd_of("tau", info$fe)
      } else NA_real_
      bind_cols(tibble(term = tt), coef_row(m, tt), tibble(effect.per.sd = per_sd))
    }))

    if (info$model %in% names(diffs)) {
      d <- diffs[[info$model]]
      out <- bind_rows(
        out,
        bind_cols(tibble(term = "Phi.x.tau minus H_LR.x.tau"), coef_row(d, "Phi.x.tau"),
                  tibble(effect.per.sd = NA_real_)),
        bind_cols(tibble(term = "Phi minus H_LR"), coef_row(d, "Phi"),
                  tibble(effect.per.sd = NA_real_))
      )
      gap <- abs(coef(d)[["H_bar.x.tau"]] - coef(m)[["H_LR.x.tau"]])
      if (gap > 1e-6) {
        cat("*** ", table_label, " column ", info$column,
            ", refit does not reproduce H_LR x tau (gap ", signif(gap, 3), ") ***\n", sep = "")
      }
    }

    out %>% mutate(table = table_label, column = info$column, fe = info$fe,
                   n.obs = nobs(m), .before = 1)
  })
  bind_rows(rows)
}

summary_A <- summarise_set(models_A, diffs_A, spread_A, "A, tau same window")
summary_B <- summarise_set(models_B, diffs_B, spread_B, "B, tau preceding window")
summary_all <- bind_rows(summary_A, summary_B)

cat("\n==== Interactions, equality tests and per-SD effects ====\n")
cat("effect.per.sd is the change in the slope of log CV on the variable, per SD\n",
    "of that variable, when tau rises by one SD (overall SDs for the\n",
    "primary-fishery FE columns, within-vessel SDs for the vessel FE columns)\n", sep = "")
print(as.data.frame(
  summary_all %>%
    filter(grepl("x.tau|minus", term)) %>%
    mutate(across(c(estimate, se, p, effect.per.sd), ~ round(.x, 4))) %>%
    select(table, column, term, estimate, se, p, effect.per.sd, n.obs)
), row.names = FALSE)

# Implied slope of log CV on each piece at chosen percentiles of tau, with
# the delta-method SE from the model's clustered vcov.
implied_slopes <- function(m, dat, main, inter, label) {
  V <- vcov(m)
  b <- coef(m)
  tau_vals <- unname(quantile(dat$tau, TAU_PROBS))
  tibble(
    model = label, variable = main, tau.pctile = TAU_PROBS * 100, tau = tau_vals,
    slope = b[[main]] + b[[inter]] * tau_vals,
    se    = sqrt(V[main, main] + tau_vals^2 * V[inter, inter] + 2 * tau_vals * V[main, inter])
  )
}

slopes_all <- bind_rows(
  implied_slopes(models_A$hbar_prime,   split_A, "H_bar", "H_bar.x.tau", "A (1) prime FE"),
  implied_slopes(models_A$split_prime,  split_A, "H_LR",  "H_LR.x.tau",  "A (2) prime FE"),
  implied_slopes(models_A$split_prime,  split_A, "Phi",   "Phi.x.tau",   "A (2) prime FE"),
  implied_slopes(models_A$split_vessel, split_A, "H_LR",  "H_LR.x.tau",  "A (5) vessel FE"),
  implied_slopes(models_A$split_vessel, split_A, "Phi",   "Phi.x.tau",   "A (5) vessel FE"),
  implied_slopes(models_B$split_prime,  split_B, "H_LR",  "H_LR.x.tau",  "B (2) prime FE"),
  implied_slopes(models_B$split_prime,  split_B, "Phi",   "Phi.x.tau",   "B (2) prime FE")
)

cat("\n==== Implied slope of log CV on each piece, by percentile of tau ====\n")
print(as.data.frame(slopes_all %>% mutate(across(c(tau, slope, se), ~ round(.x, 4)))), row.names = FALSE)

write.csv(
  bind_rows(
    summary_all %>% mutate(kind = "coefficient"),
    slopes_all %>% transmute(kind = "implied slope", table = model, term = variable,
                             tau.pctile, tau, estimate = slope, se)
  ),
  file.path(table_dir, "tau_split_hlr_phi_summary_rolling.csv"),
  row.names = FALSE
)
cat("Wrote tau_split_hlr_phi_summary_rolling.csv\n")

# ============================================================================
# 5. Stride-6 phase check (printed only)
# ============================================================================

for (spec in list(
  list(fe = FE_PRIME,  tag = "prime FE, column (2)"),
  list(fe = FE_VESSEL, tag = "vessel FE, column (5)")
)) {
  for (tt in c("H_LR.x.tau", "Phi.x.tau")) {
    roll_phase_check(
      fml = as.formula(paste("log(rev.cv) ~", RHS_SPLIT, "|", spec$fe)),
      data = split_A, coef_name = tt,
      label = paste("Table A split,", spec$tag)
    )
  }
}

cat("\nDone. 07c_tau_interaction_split_rolling.R\n")
