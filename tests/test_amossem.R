# ==============================================================================
# AmosSEM v1.5.1: Comprehensive Verification Test Suite (run with R + lavaan)
# Tests:
#   1. Model syntax builder + automatic mediation + 2nd-order CFA syntax
#   2. Full SEM + Mediation + Standardized CIs + Zhao et al. (2010) classification
#      + AMOS Path Diagram rendering (LR, TB, dashed non-sig, 2nd-order CFA)
#   3. Multi-Group Invariance: 4-level CFA (HolzingerSwineford1939) &
#      5-level SEM structural invariance (data/amos_demo.csv) — strict convergence & df checks
#   4. Reliability (alpha, CR, AVE) & Discriminant Validity (Fornell-Larcker, HTMT)
#   5. Diagnostics: Univariate & Mardia normality, Mahalanobis d^2 outliers,
#      local residual misfit, and APA 7th draft summary
#   6. Edge cases: seType = "default" with MLR, multi-group reliability
#   7. One-Step Moderation: Latent×Latent DMC, Latent×Binary, 1st-stage ModMed IMM
#   8. 4-Latent-Factor CFA/SEM (Support, Engagement, Performance, Autonomy)
#   9. One-Click Control Variables (all_endo, outcomes_only, +moderation, Unicode, pure CFA)
#  10. Real jmvcore End-to-End Integration (10a-10f incl. pure observed path model)
#  11. v1.4.0 One-Step Mediation (Simple, Parallel M1~~M2, Serial, Direct-Omitted,
#      Bootstrap, +Moderation+Controls, Observed Invariance, CJK Collisions, Saturated APA)
#  12. v1.4.2 Parallel Bootstrap Acceleration, iseed Reproducibility & Smart Fit Cache
#  13. v1.4.3 Auto-Detected Multiple Mediation via Structural Paths + Parallel M1~~M2 + Reachability Guard
#  14. v1.5.0 All 13 Review Fixes (Lat×Obs Cov, Ordinal Threshold Invariance, Missing Centering,
#      Multi-Group Mean, Dual-Stage Model 58, Boot Slopes/IMM, Std. CI Version, Std Int Beta,
#      BC Label, W=0 Note, Special-Char Aliasing, Hardened Tests, Safe do.call)
# ==============================================================================

source("R/model_builder.R")
source("R/invariance.R")
source("R/psychometrics.R")
source("R/mediation.R")
source("R/moderation.R")
source("R/controls.R")
source("R/amos_diagram.R")
source("R/performance.R")

stopifnot(requireNamespace("lavaan", quietly = TRUE))

out_dir <- if (nzchar(Sys.getenv("AMOS_TEST_OUT"))) Sys.getenv("AMOS_TEST_OUT") else tempdir()
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

cat("\n[Test 1] Model builder, auto mediation, Unicode names & 2nd-order CFA...\n")
built <- amos_build_model(
    factors = list(
        list(label = "Ind60", vars = c("x1", "x2", "x3")),
        list(label = "Dem60", vars = c("y1", "y2", "y3", "y4")),
        list(label = "Dem65", vars = c("y5", "y6", "y7", "y8"))
    ),
    paths = list(
        list(from = "Ind60", to = "Dem60", label = "a"),
        list(from = "Dem60", to = "Dem65", label = "b"),
        list(from = "Ind60", to = "Dem65", label = "c")
    ),
    covariances = list(
        list(var1 = "y1", var2 = "y5"),
        list(var1 = "y2", var2 = "y6")
    ),
    autoIndirect = TRUE,
    n_groups = 1L
)
stopifnot(built$has_model)
stopifnot(any(built$indirect_meta$effectType == "Specific Indirect"))
stopifnot(any(built$indirect_meta$effectType == "Total"))
stopifnot(length(built$first_order_latents) == 3L)
stopifnot(length(built$second_order_latents) == 0L)
stopifnot(length(built$observed_indicators) == 11L)

# Check Unicode safe quoting (bare Unicode/CJK identifiers stay unquoted for lavaan)
stopifnot(amos_safe_var("壓力") == "壓力")
stopifnot(amos_safe_var("滿意度 1") == "`滿意度 1`")
stopifnot(amos_safe_var("x1") == "x1")

# Check 2nd-order CFA metadata
built_so <- amos_build_model(
    factors = list(
        list(label = "visual",  vars = c("x1", "x2", "x3")),
        list(label = "textual", vars = c("x4", "x5", "x6")),
        list(label = "speed",   vars = c("x7", "x8", "x9")),
        list(label = "g",       vars = c("visual", "textual", "speed"))
    ),
    n_groups = 1L
)
stopifnot(identical(built_so$second_order_latents, "g"))
stopifnot(length(built_so$first_order_latents) == 3L)
stopifnot(length(built_so$observed_indicators) == 9L)
cat("[PASS] Test 1 passed.\n")

cat("\n[Test 2] Full SEM + Mediation Classification + AMOS Diagrams (LR, TB, 2nd-Order)...\n")
fit_pd <- lavaan::sem(built$syntax, data = lavaan::PoliticalDemocracy)
stopifnot(lavaan::lavInspect(fit_pd, "converged"))
pe_pd <- lavaan::parameterEstimates(fit_pd, standardized = TRUE, ci = TRUE)
ss_pd <- lavaan::standardizedSolution(fit_pd, ci = TRUE)
stopifnot("ci.lower" %in% names(ss_pd))
r2_pd <- lavaan::lavInspect(fit_pd, "r2")
fm_pd <- lavaan::fitMeasures(fit_pd)

# Mediation classification
dp_pd <- pe_pd[pe_pd$op == ":=", , drop = FALSE]
dir_row <- dp_pd[dp_pd$lhs == "dir_Ind60_Dem65", , drop = FALSE]
ind_row <- dp_pd[dp_pd$lhs == "ind_1", , drop = FALSE]
tot_row <- dp_pd[dp_pd$lhs == "total_Ind60_Dem65", , drop = FALSE]
cls_res <- amos_classify_mediation(dir_row, ind_row, tot_row, ci_used = FALSE)
cat("  PoliticalDemocracy mediation class:", cls_res$med_class,
    sprintf("(%.1f%% mediated)\n", cls_res$pct_mediated))
stopifnot(nzchar(cls_res$med_class))

fit_badge_pd <- sprintf("χ²(%d) = %.2f | CFI = %.3f | RMSEA = %.3f",
                        as.integer(fm_pd[["df"]]), fm_pd[["chisq"]], fm_pd[["cfi"]], fm_pd[["rmsea"]])

# LR Classic AMOS Diagram
png_lr <- file.path(out_dir, "diagram_pd_lr.png")
grDevices::png(png_lr, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = pe_pd, r2 = r2_pd, fit_badge = fit_badge_pd, group_label = "",
    opts = list(estimates = "std", layout = "lr", theme = "amos",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE, dashNonSig = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_lr) && file.info(png_lr)$size > 1000)

# TB Modern Diagram
png_tb <- file.path(out_dir, "diagram_pd_tb.png")
grDevices::png(png_tb, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = pe_pd, r2 = r2_pd, fit_badge = fit_badge_pd, group_label = "",
    opts = list(estimates = "both", layout = "tb", theme = "modern",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE, dashNonSig = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_tb) && file.info(png_tb)$size > 1000)

# 2nd-Order CFA Diagram (HolzingerSwineford1939)
fit_so <- lavaan::sem(built_so$syntax, data = lavaan::HolzingerSwineford1939)
stopifnot(lavaan::lavInspect(fit_so, "converged"))
png_so <- file.path(out_dir, "diagram_2nd_order_cfa.png")
grDevices::png(png_so, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = lavaan::parameterEstimates(fit_so, standardized = TRUE),
    r2 = lavaan::lavInspect(fit_so, "r2"),
    fit_badge = "2nd-Order CFA (HolzingerSwineford1939)",
    group_label = "",
    opts = list(estimates = "std", layout = "lr", theme = "bw",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE, dashNonSig = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_so) && file.info(png_so)$size > 1000)
cat("[PASS] Test 2 passed. Diagrams saved to:", out_dir, "\n")

cat("\n[Test 3] Multi-Group Invariance (4-level CFA & 5-level SEM on amos_demo.csv)...\n")
hs_built <- amos_build_model(
    factors = list(
        list(label = "visual",  vars = c("x1", "x2", "x3")),
        list(label = "textual", vars = c("x4", "x5", "x6")),
        list(label = "speed",   vars = c("x7", "x8", "x9"))
    ),
    n_groups = 2L
)
inv_cfa <- amos_run_invariance(
    syntax = hs_built$syntax,
    data = lavaan::HolzingerSwineford1939,
    group_var = "school",
    estimator = "ML",
    missing = "listwise",
    std_lv = FALSE,
    has_regressions = FALSE
)
print(inv_cfa[, c("model", "chisq", "df", "cfi", "rmsea", "d_df", "verdict")])
stopifnot(nrow(inv_cfa) == 4L)
stopifnot(all(inv_cfa$verdict != "Did not converge"))
stopifnot(all(is.finite(inv_cfa$chisq) & is.finite(inv_cfa$df) & is.finite(inv_cfa$cfi) & is.finite(inv_cfa$rmsea)))
stopifnot(identical(as.integer(inv_cfa$df[1L]), 48L))
stopifnot(all(diff(inv_cfa$df) > 0L))

demo_df <- utils::read.csv("data/amos_demo.csv", stringsAsFactors = FALSE)
demo_df$Group <- as.factor(demo_df$Group)
stopifnot(nrow(demo_df) == 300L && ncol(demo_df) == 18L)

demo_built <- amos_build_model(
    factors = list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4"))
    ),
    paths = list(
        list(from = "Support",    to = "Engagement",  label = "a"),
        list(from = "Engagement", to = "Performance", label = "b"),
        list(from = "Support",    to = "Performance", label = "c")
    ),
    autoIndirect = TRUE,
    n_groups = 1L
)
demo_mg <- amos_build_model(
    factors = list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4"))
    ),
    paths = list(
        list(from = "Support",    to = "Engagement",  label = ""),
        list(from = "Engagement", to = "Performance", label = ""),
        list(from = "Support",    to = "Performance", label = "")
    ),
    n_groups = 2L
)
inv_sem <- amos_run_invariance(
    syntax = demo_mg$syntax,
    data = demo_df,
    group_var = "Group",
    estimator = "ML",
    missing = "listwise",
    std_lv = FALSE,
    has_regressions = TRUE
)
print(inv_sem[, c("model", "chisq", "df", "cfi", "rmsea", "d_df", "d_cfi", "verdict")])
stopifnot(nrow(inv_sem) == 5L)
stopifnot(all(inv_sem$verdict != "Did not converge"))
stopifnot(all(is.finite(inv_sem$chisq) & is.finite(inv_sem$df) & is.finite(inv_sem$cfi) & is.finite(inv_sem$rmsea)))
stopifnot(all(diff(inv_sem$df) > 0L))
cat("[PASS] Test 3 passed.\n")

cat("\n[Test 4] Reliability (alpha, CR, AVE) & Discriminant Validity (Fornell-Larcker, HTMT)...\n")
fit_demo <- lavaan::sem(demo_built$syntax, data = demo_df)
stopifnot(lavaan::lavInspect(fit_demo, "converged"))

rel_df <- amos_compute_reliability(fit_demo, demo_df)
print(rel_df)
stopifnot(nrow(rel_df) == 3L)
stopifnot(all(!is.na(rel_df$cr) & rel_df$cr > 0.70))
stopifnot(all(!is.na(rel_df$ave) & rel_df$ave > 0.50))
stopifnot(all(!is.na(rel_df$alpha) & rel_df$alpha > 0.70))

disc_df <- amos_compute_discriminant(fit_demo, demo_df, rel_df)
print(disc_df)
stopifnot(nrow(disc_df) == 3L)
stopifnot(all(!is.na(disc_df$htmt) & disc_df$htmt < 0.85))
stopifnot(all(disc_df$fl_verdict == "Pass"))
cat("[PASS] Test 4 passed.\n")

cat("\n[Test 5] Normality, Mardia, Mahalanobis Outliers, Residuals & APA 7th Summary...\n")
obs_demo <- demo_built$all_observed
norm_res <- amos_compute_normality(demo_df, obs_demo)
stopifnot(nrow(norm_res$univariate) == 12L)
stopifnot(nrow(norm_res$mardia) == 2L)
print(norm_res$mardia)

out_df <- amos_compute_mahalanobis(demo_df, obs_demo, top_n = 10L)
stopifnot(nrow(out_df) == 10L)
# The injected outliers (rows 43 and 218 in 1-indexed R) should rank at the top!
print(head(out_df, 5))
stopifnot(all(c(43L, 218L) %in% out_df$obs[1:5]))

res_df <- amos_extract_residuals(fit_demo, threshold = 0.05)
cat("  Local misfit pairs extracted (|cor. resid| >= 0.05):", nrow(res_df), "\n")

fm_demo <- lavaan::fitMeasures(fit_demo)
pe_demo <- lavaan::parameterEstimates(fit_demo, standardized = TRUE, ci = TRUE)
rg_demo <- pe_demo[pe_demo$op == "~", , drop = FALSE]
apa_html <- amos_generate_apa(
    fit_vals = list(
        chisq = fm_demo[["chisq"]], df = fm_demo[["df"]], pvalue = fm_demo[["pvalue"]],
        cmin_df = fm_demo[["chisq"]] / fm_demo[["df"]],
        cfi = fm_demo[["cfi"]], tli = fm_demo[["tli"]],
        rmsea = fm_demo[["rmsea"]], rmsea_lo = fm_demo[["rmsea.ci.lower"]],
        rmsea_hi = fm_demo[["rmsea.ci.upper"]], srmr = fm_demo[["srmr"]]
    ),
    n_obs = nrow(demo_df), n_groups = 1L, estimator = "ML",
    missing_opt = "listwise", se_desc = "Automatic (ML default)",
    rel_df = rel_df, disc_df = disc_df, reg_df = rg_demo
)
stopifnot(grepl("APA 7th", apa_html) && grepl("CFI", apa_html) && grepl("HTMT", apa_html))
cat("[PASS] Test 5 passed.\n")

cat("\n[Test 6] Edge cases: MLR with automatic SE & multi-group reliability...\n")
fit_mlr <- lavaan::sem(demo_built$syntax, data = demo_df, estimator = "MLR")
stopifnot(lavaan::lavInspect(fit_mlr, "converged"))
fm_mlr <- lavaan::fitMeasures(fit_mlr)
stopifnot("cfi.robust" %in% names(fm_mlr) || "cfi.scaled" %in% names(fm_mlr))

fit_mg <- lavaan::sem(demo_mg$syntax, data = demo_df, group = "Group")
rel_mg <- amos_compute_reliability(fit_mg, demo_df, group_var = "Group", group_labels = levels(demo_df$Group))
stopifnot(nrow(rel_mg) == 6L)
disc_mg <- amos_compute_discriminant(fit_mg, demo_df, rel_mg, group_var = "Group", group_labels = levels(demo_df$Group))
stopifnot(nrow(disc_mg) == 6L)

# Demo path diagram PNG
png_demo <- file.path(out_dir, "diagram_demo_sem.png")
grDevices::png(png_demo, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = pe_demo, r2 = lavaan::lavInspect(fit_demo, "r2"),
    fit_badge = sprintf("AmosSEM Demo  |  χ²(%d) = %.2f  |  CFI = %.3f  |  RMSEA = %.3f  |  SRMR = %.3f",
                        as.integer(fm_demo[["df"]]), fm_demo[["chisq"]], fm_demo[["cfi"]],
                        fm_demo[["rmsea"]], fm_demo[["srmr"]]),
    group_label = "",
    opts = list(estimates = "std", layout = "lr", theme = "modern",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE, dashNonSig = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_demo) && file.info(png_demo)$size > 1000)

cat("[PASS] Test 6 passed.\n")

cat("\n[Test 7] One-Step Zero-Jargon Moderation (Latent×Latent DMC, Binary, ModMed IMM)...\n")
# 7a. Latent Support x Latent Autonomy -> Performance (double_mean + OptionTerms list format)
base_factors_mod <- list(
    list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
    list(label = "Autonomy",    vars = c("w1", "w2", "w3")),
    list(label = "Performance", vars = c("p1", "p2", "p3", "p4"))
)
mod_prep_lat <- amos_prepare_moderation(
    data = demo_df,
    factors = base_factors_mod,
    paths = list(),
    moderations = list(list(
        predictor = list("Support"),
        outcome   = list("Performance"),
        moderator = list("Autonomy")
    )),
    mod_method = "double_mean",
    center = TRUE
)
stopifnot(length(mod_prep_lat$mod_specs) == 1L)
stopifnot(length(mod_prep_lat$paths) == 3L) # auto-injected Support->Perf, Autonomy->Perf, Mod->Perf
built_mod_lat <- amos_build_model(
    factors = mod_prep_lat$factors,
    paths   = mod_prep_lat$paths,
    n_groups = 1L
)
fit_mod_lat <- lavaan::sem(built_mod_lat$syntax, data = mod_prep_lat$data)
stopifnot(lavaan::lavInspect(fit_mod_lat, "converged"))

# Reliability must skip synthetic Mod_Support_x_Autonomy latent factor!
rel_mod <- amos_compute_reliability(fit_mod_lat, demo_df)
stopifnot(nrow(rel_mod) == 3L)
stopifnot(!any(grepl("^Mod_", rel_mod$latent)))

slopes_lat <- amos_compute_simple_slopes(fit_mod_lat, mod_prep_lat$data, mod_prep_lat$mod_specs)
print(slopes_lat[, c("path_label", "moderator", "level", "slope", "pvalue", "int_est", "int_p", "verdict")])
stopifnot(nrow(slopes_lat) == 3L)
if (any(is.na(slopes_lat$se)) || any(is.na(slopes_lat$pvalue)) ||
    is.na(slopes_lat$int_p[1L]) || slopes_lat$int_p[1L] >= 0.05) {
    stop(sprintf(
        "Test 7a failed: int_est=%.4f, int_z=%.3f, int_p=%s, slope_ses=%s, slope_ps=%s",
        slopes_lat$int_est[1L], slopes_lat$int_z[1L],
        as.character(slopes_lat$int_p[1L]),
        paste(round(slopes_lat$se, 4), collapse = ","),
        paste(round(slopes_lat$pvalue, 4), collapse = ",")
    ))
}

# Render interaction plot PNG & latent moderation path diagram PNG
png_mod_plot <- file.path(out_dir, "diagram_mod_latent.png")
pe_ml <- lavaan::parameterEstimates(fit_mod_lat, standardized = TRUE)
bw_ml <- pe_ml$est[pe_ml$lhs == "Performance" & pe_ml$op == "~" & pe_ml$rhs == "Autonomy"][1L]
clv_ml <- lavaan::lavInspect(fit_mod_lat, "cov.lv")
grDevices::png(png_mod_plot, width = 960, height = 620, res = 130)
amos_render_moderation_plot(list(
    x = "Support", y = "Performance", w = "Autonomy", group_label = "",
    b_w = bw_ml, int_est = slopes_lat$int_est[1L], int_z = slopes_lat$int_z[1L],
    int_p = slopes_lat$int_p[1L], sd_x = sqrt(clv_ml["Support", "Support"]),
    slopes_df = slopes_lat
))
grDevices::dev.off()
stopifnot(file.exists(png_mod_plot) && file.info(png_mod_plot)$size > 1000)

png_mod_path <- file.path(out_dir, "diagram_mod_path.png")
grDevices::png(png_mod_path, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = pe_ml, r2 = lavaan::lavInspect(fit_mod_lat, "r2"),
    fit_badge = "Latent Moderation (Support × Autonomy → Performance)",
    group_label = "",
    opts = list(estimates = "std", layout = "lr", theme = "modern",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE, dashNonSig = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_mod_path) && file.info(png_mod_path)$size > 1000)

# 7b. Latent Support x Binary Categorical Group (composite)
mod_prep_bin <- amos_prepare_moderation(
    data = demo_df,
    factors = list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4"))
    ),
    paths = list(),
    moderations = list(list(predictor = "Support", outcome = "Performance", moderator = "Group")),
    mod_method = "composite",
    center = TRUE
)
built_mod_bin <- amos_build_model(factors = mod_prep_bin$factors, paths = mod_prep_bin$paths, n_groups = 1L)
fit_mod_bin <- lavaan::sem(built_mod_bin$syntax, data = mod_prep_bin$data)
stopifnot(lavaan::lavInspect(fit_mod_bin, "converged"))
slopes_bin <- amos_compute_simple_slopes(fit_mod_bin, mod_prep_bin$data, mod_prep_bin$mod_specs)
print(slopes_bin[, c("path_label", "moderator", "level", "slope", "pvalue", "verdict")])
stopifnot(nrow(slopes_bin) == 2L)
stopifnot(!any(is.na(slopes_bin$se)) && !any(is.na(slopes_bin$pvalue)))
stopifnot(any(grepl("Branch_A", slopes_bin$level)) && any(grepl("Branch_B", slopes_bin$level)))

# 7c. 1st-Stage Moderated Mediation (Support -> Engagement -> Performance, Support->Engagement moderated by Autonomy)
mod_prep_mm <- amos_prepare_moderation(
    data = demo_df,
    factors = list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4")),
        list(label = "Autonomy",    vars = c("w1", "w2", "w3"))
    ),
    paths = list(
        list(from = "Engagement", to = "Performance", label = ""),
        list(from = "Support",    to = "Performance", label = "")
    ),
    moderations = list(list(predictor = "Support", outcome = "Engagement", moderator = "Autonomy")),
    mod_method = "composite",
    center = TRUE
)
built_mm <- amos_build_model(factors = mod_prep_mm$factors, paths = mod_prep_mm$paths, n_groups = 1L)
fit_mm <- lavaan::sem(built_mm$syntax, data = mod_prep_mm$data)
stopifnot(lavaan::lavInspect(fit_mm, "converged"))
mm_df <- amos_compute_modmed(fit_mm, mod_prep_mm$mod_specs, built_mm$edges)
print(mm_df)
stopifnot(nrow(mm_df) >= 1L && any(mm_df$stage == "1st Stage"))
stopifnot(!any(is.na(mm_df$se)) && !any(is.na(mm_df$pvalue)))
cat("[PASS] Test 7 passed.\n")

cat("\n[Test 8] 4-Latent-Factor CFA/SEM (Support, Engagement, Performance, Autonomy)...\n")
built_4f <- amos_build_model(
    factors = list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4")),
        list(label = "Autonomy",    vars = c("w1", "w2", "w3"))
    ),
    paths = list(
        list(from = "Support",    to = "Engagement",  label = ""),
        list(from = "Autonomy",   to = "Engagement",  label = ""),
        list(from = "Engagement", to = "Performance", label = ""),
        list(from = "Support",    to = "Performance", label = "")
    ),
    n_groups = 1L
)
fit_4f <- lavaan::sem(built_4f$syntax, data = demo_df)
stopifnot(lavaan::lavInspect(fit_4f, "converged"))
rel_4f <- amos_compute_reliability(fit_4f, demo_df)
stopifnot(nrow(rel_4f) == 4L)
stopifnot(all(rel_4f$cr > 0.70 & rel_4f$ave > 0.50))
disc_4f <- amos_compute_discriminant(fit_4f, demo_df, rel_4f)
stopifnot(nrow(disc_4f) == 6L)
stopifnot(all(disc_4f$htmt < 0.85))

png_4f <- file.path(out_dir, "diagram_4factors.png")
grDevices::png(png_4f, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = lavaan::parameterEstimates(fit_4f, standardized = TRUE),
    r2 = lavaan::lavInspect(fit_4f, "r2"),
    fit_badge = "4-Latent-Factor SEM (Support, Autonomy, Engagement, Performance)",
    group_label = "",
    opts = list(estimates = "std", layout = "lr", theme = "amos",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE, dashNonSig = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_4f) && file.info(png_4f)$size > 1000)

cat("[PASS] Test 8 passed.\n")

cat("\n[Test 9] One-Click Control Variables (all_endo, outcomes_only, +moderation, Unicode, pure CFA)...\n")
base_f3 <- list(
    list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
    list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
    list(label = "Performance", vars = c("p1", "p2", "p3", "p4"))
)
base_p3 <- list(
    list(from = "Support",    to = "Engagement",  label = ""),
    list(from = "Engagement", to = "Performance", label = ""),
    list(from = "Support",    to = "Performance", label = "")
)

# 9a. Age (continuous) + Edu (3-level categorical) -> all_endo + covary_exog + autoIndirect
cp_9a <- amos_prepare_controls(
    data = demo_df,
    factors = base_f3,
    paths = base_p3,
    covariances = list(),
    control_vars = c("Age", "Edu"),
    control_target = "all_endo",
    covary_exog = TRUE
)
stopifnot(length(cp_9a$ctrl_cols) == 3L) # Age + 2 Edu dummies (ref: Bachelor)
stopifnot(identical(cp_9a$ctrl_orig, c("Age", "Edu")))
stopifnot(all(c("Engagement", "Performance") %in% cp_9a$ctrl_targets))
stopifnot(length(cp_9a$paths) == 9L) # 3 focal + 3 controls * 2 endogenous
stopifnot(length(cp_9a$covariances) == 3L) # Support ~~ Age, Support ~~ Ctrl_Edu_Master, Support ~~ Ctrl_Edu_PhD

built_9a <- amos_build_model(
    factors = base_f3,
    paths = cp_9a$paths,
    covariances = cp_9a$covariances,
    autoIndirect = TRUE,
    n_groups = 1L,
    control_vars = cp_9a$ctrl_cols
)
# Ensure mediation tracing ignores control variables as sources
stopifnot(nrow(built_9a$indirect_meta) > 0L)
stopifnot(!any(grepl("Age|Ctrl_Edu", built_9a$indirect_meta$pathDesc)))

fit_9a <- lavaan::sem(built_9a$syntax, data = cp_9a$data)
stopifnot(lavaan::lavInspect(fit_9a, "converged"))
pe_9a <- lavaan::parameterEstimates(fit_9a, standardized = TRUE, ci = TRUE)
rg_9a <- pe_9a[pe_9a$op == "~", , drop = FALSE]
ctrl_rg_9a <- rg_9a[rg_9a$rhs %in% cp_9a$ctrl_cols, , drop = FALSE]
stopifnot(nrow(ctrl_rg_9a) == 6L)
stopifnot(!any(is.na(ctrl_rg_9a$se)))
cv_9a <- pe_9a[pe_9a$op == "~~" & pe_9a$lhs == "Support" & (pe_9a$rhs %in% cp_9a$ctrl_cols), , drop = FALSE]
stopifnot(nrow(cv_9a) == 3L)

# APA draft must mention controlling for Age, Edu
fm_9a <- lavaan::fitMeasures(fit_9a)
apa_9a <- amos_generate_apa(
    fit_vals = list(
        chisq = fm_9a[["chisq"]], df = fm_9a[["df"]], pvalue = fm_9a[["pvalue"]],
        cmin_df = fm_9a[["chisq"]] / fm_9a[["df"]],
        cfi = fm_9a[["cfi"]], tli = fm_9a[["tli"]],
        rmsea = fm_9a[["rmsea"]], rmsea_lo = fm_9a[["rmsea.ci.lower"]],
        rmsea_hi = fm_9a[["rmsea.ci.upper"]], srmr = fm_9a[["srmr"]]
    ),
    n_obs = nrow(demo_df), n_groups = 1L, estimator = "ML",
    missing_opt = "listwise", se_desc = "Automatic (ML default)",
    reg_df = rg_9a,
    control_vars_desc = cp_9a$ctrl_orig,
    control_cols = cp_9a$ctrl_cols,
    control_targets = cp_9a$ctrl_targets
)
stopifnot(grepl("controlling for Age, Edu", apa_9a))

# Diagram rendering both hidden and shown controls
png_ctrl_hidden <- file.path(out_dir, "diagram_ctrl_hidden.png")
grDevices::png(png_ctrl_hidden, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = pe_9a, r2 = lavaan::lavInspect(fit_9a, "r2"),
    fit_badge = "SEM with Controls Hidden (Age, Edu)",
    group_label = "",
    control_cols = cp_9a$ctrl_cols,
    control_orig = cp_9a$ctrl_orig,
    control_labels = cp_9a$ctrl_display_map,
    opts = list(estimates = "std", layout = "lr", theme = "modern",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE,
                dashNonSig = TRUE, showControls = FALSE)
))
grDevices::dev.off()
stopifnot(file.exists(png_ctrl_hidden) && file.info(png_ctrl_hidden)$size > 1000)

png_ctrl_shown <- file.path(out_dir, "diagram_ctrl_shown.png")
grDevices::png(png_ctrl_shown, width = 1100, height = 760, res = 130)
amos_render_diagram(list(
    pe = pe_9a, r2 = lavaan::lavInspect(fit_9a, "r2"),
    fit_badge = "SEM with Controls Shown (Age, Edu)",
    group_label = "",
    control_cols = cp_9a$ctrl_cols,
    control_orig = cp_9a$ctrl_orig,
    control_labels = cp_9a$ctrl_display_map,
    opts = list(estimates = "std", layout = "lr", theme = "modern",
                showErrors = TRUE, showR2 = TRUE, showSig = TRUE,
                dashNonSig = TRUE, showControls = TRUE)
))
grDevices::dev.off()
stopifnot(file.exists(png_ctrl_shown) && file.info(png_ctrl_shown)$size > 1000)

# 9b. outcomes_only -> controls predict Performance only (not Engagement)
cp_9b <- amos_prepare_controls(
    data = demo_df, factors = base_f3, paths = base_p3,
    control_vars = c("Age", "Edu"),
    control_target = "outcomes_only",
    covary_exog = TRUE
)
stopifnot(identical(cp_9b$ctrl_targets, "Performance"))
stopifnot(length(cp_9b$paths) == 6L) # 3 focal + 3 controls * 1 outcome
stopifnot(!any(vapply(cp_9b$paths, function(p) p$from %in% cp_9b$ctrl_cols && p$to == "Engagement", logical(1))))

# 9c. Controls + One-Step Moderation (Support x Autonomy -> Engagement -> Performance)
mp_9c <- amos_prepare_moderation(
    data = demo_df,
    factors = list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4")),
        list(label = "Autonomy",    vars = c("w1", "w2", "w3"))
    ),
    paths = list(
        list(from = "Engagement", to = "Performance", label = ""),
        list(from = "Support",    to = "Performance", label = "")
    ),
    moderations = list(list(predictor = "Support", outcome = "Engagement", moderator = "Autonomy")),
    mod_method = "composite",
    center = TRUE
)
cp_9c <- amos_prepare_controls(
    data = mp_9c$data,
    factors = mp_9c$factors,
    paths = mp_9c$paths,
    control_vars = c("Age", "Edu"),
    control_target = "all_endo",
    covary_exog = TRUE
)
built_9c <- amos_build_model(
    factors = mp_9c$factors, paths = cp_9c$paths,
    covariances = cp_9c$covariances, n_groups = 1L,
    control_vars = cp_9c$ctrl_cols
)
fit_9c <- lavaan::sem(built_9c$syntax, data = cp_9c$data)
stopifnot(lavaan::lavInspect(fit_9c, "converged"))
sl_9c <- amos_compute_simple_slopes(fit_9c, cp_9c$data, mp_9c$mod_specs)
stopifnot(nrow(sl_9c) == 3L && !any(is.na(sl_9c$se)))
mm_9c <- amos_compute_modmed(fit_9c, mp_9c$mod_specs, built_9c$edges, control_vars = cp_9c$ctrl_cols)
stopifnot(nrow(mm_9c) >= 1L && !any(grepl("Age|Ctrl_Edu", mm_9c$med_path)))

# 9d. Unicode / Chinese categorical control names & levels
demo_zh <- demo_df
demo_zh[["教育程度"]] <- factor(
    ifelse(demo_df$Edu == "Bachelor", "大學", ifelse(demo_df$Edu == "Master", "碩士", "博士")),
    levels = c("大學", "碩士", "博士")
)
cp_9d <- amos_prepare_controls(
    data = demo_zh, factors = base_f3, paths = base_p3,
    control_vars = "教育程度", control_target = "all_endo", covary_exog = TRUE
)
stopifnot(length(cp_9d$ctrl_cols) == 2L)
stopifnot(all(grepl("^Ctrl_v1_c", cp_9d$ctrl_cols)))
stopifnot(any(grepl("教育程度 \\(碩士 vs 大學\\)", unlist(cp_9d$ctrl_display_map))))
built_9d <- amos_build_model(
    factors = base_f3, paths = cp_9d$paths, covariances = cp_9d$covariances,
    n_groups = 1L, control_vars = cp_9d$ctrl_cols
)
fit_9d <- lavaan::sem(built_9d$syntax, data = cp_9d$data)
stopifnot(lavaan::lavInspect(fit_9d, "converged"))

# 9e. Pure CFA (no structural paths) -> graceful note, zero crash
cp_9e <- amos_prepare_controls(
    data = demo_df, factors = base_f3, paths = list(),
    control_vars = c("Age", "Edu")
)
stopifnot(length(cp_9e$ctrl_cols) == 0L && length(cp_9e$notes) >= 1L)
cat("[PASS] Test 9 passed.\n")

cat("\n[Test 14a/14b/14j] Standalone v1.5.0 checks (Lat×Obs Cov, Ordinal Invariance, Safe do.call)...\n")

# 14a. Fix #1: Latent X x Observed W correlated moderation must auto-add X ~~ W and Mod ~~ W covariances
set.seed(1501)
n_14a <- 320L
w_14a <- stats::rnorm(n_14a, 0, 1)
fx_14a <- 0.55 * w_14a + stats::rnorm(n_14a, 0, sqrt(1 - 0.55^2))
y_14a <- 0.60 * fx_14a + 0.30 * w_14a + 0.35 * fx_14a * w_14a + stats::rnorm(n_14a, 0, 0.7)
df_14a <- data.frame(
    x1 = 0.85 * fx_14a + stats::rnorm(n_14a, 0, 0.45),
    x2 = 0.80 * fx_14a + stats::rnorm(n_14a, 0, 0.50),
    x3 = 0.82 * fx_14a + stats::rnorm(n_14a, 0, 0.48),
    W_obs = w_14a,
    Y_out = y_14a
)
f_14a <- list(list(label = "LatX", vars = c("x1", "x2", "x3")))
mp_14a_dmc <- amos_prepare_moderation(
    data = df_14a, factors = f_14a, paths = list(),
    moderations = list(list(predictor = "LatX", outcome = "Y_out", moderator = "W_obs")),
    mod_method = "double_mean", center = TRUE
)
stopifnot(length(mp_14a_dmc$covariances) >= 1L)
cov_pairs_14a <- vapply(mp_14a_dmc$covariances, function(cv) paste(sort(c(cv$var1, cv$var2)), collapse = "|"), character(1))
stopifnot("LatX|W_obs" %in% cov_pairs_14a)
b_14a_cov <- amos_build_model(factors = mp_14a_dmc$factors, paths = mp_14a_dmc$paths, covariances = mp_14a_dmc$covariances)
b_14a_nocov <- amos_build_model(factors = mp_14a_dmc$factors, paths = mp_14a_dmc$paths, covariances = list(), autoExogCov = FALSE)
fit_14a_cov <- amos_call_lavaan_sem(list(model = b_14a_cov$syntax, data = mp_14a_dmc$data))
fit_14a_nocov <- amos_call_lavaan_sem(list(model = b_14a_nocov$syntax, data = mp_14a_dmc$data))
stopifnot(lavaan::lavInspect(fit_14a_cov, "converged"))
cfi_cov_14a <- as.numeric(lavaan::fitMeasures(fit_14a_cov, "cfi"))
cfi_nocov_14a <- as.numeric(lavaan::fitMeasures(fit_14a_nocov, "cfi"))
stopifnot(is.finite(cfi_cov_14a) && is.finite(cfi_nocov_14a) && cfi_cov_14a > cfi_nocov_14a)
# Also verify composite mode adds LatX ~~ W_obs AND LatX ~~ Mod_LatX_x_W_obs
mp_14a_cmp <- amos_prepare_moderation(
    data = df_14a, factors = f_14a, paths = list(),
    moderations = list(list(predictor = "LatX", outcome = "Y_out", moderator = "W_obs")),
    mod_method = "composite", center = TRUE
)
cov_pairs_cmp <- vapply(mp_14a_cmp$covariances, function(cv) paste(sort(c(cv$var1, cv$var2)), collapse = "|"), character(1))
stopifnot("LatX|W_obs" %in% cov_pairs_cmp)
stopifnot(any(grepl("^LatX\\|Mod_", cov_pairs_cmp)))
cat(sprintf("  [14a] OK (CFI with cov=%.3f > without=%.3f)\n", cfi_cov_14a, cfi_nocov_14a))

# 14b. Fix #2: Ordinal multi-group invariance (WLSMV + theta + thresholds) must converge with strictly increasing df
set.seed(1502)
n_14b <- 300L
grp_14b <- factor(rep(c("G1", "G2"), each = n_14b / 2L))
f1_14b <- stats::rnorm(n_14b) + ifelse(grp_14b == "G2", 0.25, 0)
f2_14b <- 0.45 * f1_14b + stats::rnorm(n_14b, 0, sqrt(1 - 0.45^2))
cut_ord <- function(z) ordered(cut(z, breaks = c(-Inf, -0.7, 0.0, 0.7, Inf), labels = c("1", "2", "3", "4")))
df_14b <- data.frame(
    o1 = cut_ord(0.8 * f1_14b + stats::rnorm(n_14b, 0, 0.6)),
    o2 = cut_ord(0.8 * f1_14b + stats::rnorm(n_14b, 0, 0.6)),
    o3 = cut_ord(0.8 * f1_14b + stats::rnorm(n_14b, 0, 0.6)),
    o4 = cut_ord(0.8 * f2_14b + stats::rnorm(n_14b, 0, 0.6)),
    o5 = cut_ord(0.8 * f2_14b + stats::rnorm(n_14b, 0, 0.6)),
    o6 = cut_ord(0.8 * f2_14b + stats::rnorm(n_14b, 0, 0.6)),
    grp = grp_14b
)
b_14b <- amos_build_model(
    factors = list(
        list(label = "F1", vars = c("o1", "o2", "o3")),
        list(label = "F2", vars = c("o4", "o5", "o6"))
    ),
    n_groups = 2L
)
inv_ord <- amos_run_invariance(
    syntax = b_14b$syntax,
    data = df_14b,
    group_var = "grp",
    estimator = "WLSMV",
    missing = "listwise",
    std_lv = FALSE,
    has_regressions = FALSE,
    ordered_arg = TRUE,
    has_latents = TRUE
)
print(inv_ord[, c("model", "chisq", "df", "cfi", "rmsea", "d_df", "verdict")])
stopifnot(nrow(inv_ord) == 4L)
stopifnot(all(inv_ord$verdict != "Did not converge"))
stopifnot(all(is.finite(inv_ord$chisq) & is.finite(inv_ord$df) & is.finite(inv_ord$cfi) & is.finite(inv_ord$rmsea)))
stopifnot(all(diff(inv_ord$df) > 0L))
stopifnot(any(grepl("Thresholds", inv_ord$model)))
stopifnot(any(grepl("Theta", inv_ord$model)))
cat("  [14b] OK\n")

# 14j. Fix #13: Zero do.call(lavaan::sem calls remain in R/ and amos_call_lavaan_sem works cleanly
r_files_14j <- list.files("R", pattern = "\\.R$", full.names = TRUE)
hit_bad_docall <- unlist(lapply(r_files_14j, function(rf) {
    lines <- readLines(rf, warn = FALSE)
    if (any(grepl("do\\.call\\(\\s*lavaan::sem", lines))) rf else character(0)
}))
stopifnot(length(hit_bad_docall) == 0L)
cat("  [14j] OK\n")

cat("[PASS] Standalone Test 14a/14b/14j passed.\n")

cat("\n[Test 15] v1.5.1 checks (plain Lat+Obs Cov, same-type delta fit, binary invariance, APA)...\n")
# 15a. Latent X + observed Z as predictors, no moderation and no controls
set.seed(3)
df_15 <- demo_df
df_15$Z <- as.numeric(scale(rowMeans(df_15[paste0("s", 1:4)]))) * 0.6 + rnorm(nrow(df_15), 0, 0.8)
fac_15 <- list(
    list(label = "Support", vars = paste0("s", 1:4)),
    list(label = "Performance", vars = paste0("p", 1:4))
)
pth_15 <- list(
    list(from = "Support", to = "Performance", label = ""),
    list(from = "Z", to = "Performance", label = "")
)
b_15 <- amos_build_model(factors = fac_15, paths = pth_15)
b_15_off <- amos_build_model(factors = fac_15, paths = pth_15, autoExogCov = FALSE)
stopifnot(identical(b_15$auto_exog_covs, "Support ↔ Z"), length(b_15_off$auto_exog_covs) == 0L)
f_15 <- amos_call_lavaan_sem(list(model = b_15$syntax, data = df_15))
f_15_ref <- amos_call_lavaan_sem(list(model = paste0(b_15_off$syntax, "\nSupport ~~ Z"), data = df_15))
f_15_off <- amos_call_lavaan_sem(list(model = b_15_off$syntax, data = df_15))
fm_15 <- function(f) lavaan::fitMeasures(f, c("chisq", "df", "cfi"))
stopifnot(isTRUE(all.equal(as.numeric(fm_15(f_15)), as.numeric(fm_15(f_15_ref)), tolerance = 1e-6)))
stopifnot(fm_15(f_15)[["df"]] == fm_15(f_15_off)[["df"]] - 1, fm_15(f_15)[["cfi"]] > fm_15(f_15_off)[["cfi"]] + 0.05)
# The user's own specification wins; ordinal mode warns; opted-out controls stay untouched;
# endogenous latents, indicators, and observed-only models get nothing
stopifnot(length(amos_build_model(factors = fac_15, paths = pth_15, customSyntax = "Support ~~ 0*Z")$auto_exog_covs) == 0L)
b_15_ord <- amos_build_model(factors = fac_15, paths = pth_15, treat_ordered = TRUE)
stopifnot(length(b_15_ord$auto_exog_covs) == 0L, identical(b_15_ord$omitted_exog_covs, "Support ↔ Z"))
stopifnot(length(amos_build_model(factors = fac_15, paths = pth_15, exog_cov_exclude = "Z")$auto_exog_covs) == 0L)
stopifnot(length(amos_build_model(factors = fac_15, paths = list(
    list(from = "Z", to = "Support", label = ""), list(from = "Support", to = "Performance", label = "")
))$auto_exog_covs) == 0L)
stopifnot(length(amos_build_model(paths = list(list(from = "s1", to = "p1", label = ""), list(from = "Z", to = "p1", label = "")))$auto_exog_covs) == 0L)
cat("  [15a] OK\n")

# 15b. Every delta in the invariance table uses one CFI/RMSEA type
stopifnot(attr(inv_ord, "fit_type") %in% c("robust", "scaled", "unscaled"))
stopifnot(isTRUE(all.equal(inv_ord$d_cfi[-1L], diff(inv_ord$cfi))), isTRUE(all.equal(inv_ord$d_rmsea[-1L], diff(inv_ord$rmsea))))
sfx_15 <- switch(attr(inv_ord, "fit_type"), robust = ".robust", scaled = ".scaled", "")
for (k_15 in seq_len(4L)) {
    eq_15 <- list(character(0), "loadings", c("loadings", "thresholds", "intercepts"),
                  c("loadings", "thresholds", "intercepts", "residuals"))[[k_15]]
    a_15 <- list(model = b_14b$syntax, data = df_14b, group = "grp", estimator = "WLSMV", ordered = TRUE, parameterization = "theta")
    if (length(eq_15) > 0L) a_15$group.equal <- eq_15
    cfi_15 <- suppressWarnings(lavaan::fitMeasures(amos_call_lavaan_sem(a_15)))[[paste0("cfi", sfx_15)]]
    stopifnot(isTRUE(all.equal(as.numeric(cfi_15), inv_ord$cfi[k_15], tolerance = 1e-6)))
}
cat("  [15b] OK (", attr(inv_ord, "fit_type"), ")\n", sep = "")

# 15c. Binary items: joint test, always identified, df strictly increasing
df_15c <- demo_df
for (v in c(paste0("s", 1:4), paste0("p", 1:4))) df_15c[[v]] <- ordered(as.integer(demo_df[[v]] > stats::median(demo_df[[v]])))
inv_bin <- amos_run_invariance(
    syntax = amos_build_model(factors = fac_15, n_groups = 2L)$syntax, data = df_15c,
    group_var = "Group", estimator = "WLSMV", ordered_arg = TRUE
)
print(inv_bin[, c("model", "df", "d_df", "verdict")])
stopifnot(nrow(inv_bin) == 2L, all(inv_bin$verdict != "Did not converge"), inv_bin$d_df[2L] == 12L)
stopifnot(length(attr(inv_bin, "binary_items")) == 8L)
cat("  [15c] OK\n")

# 15d. APA draft: each CI beside its own estimate, small B readable, no % mediated when n.s., fit wording
ind_15 <- data.frame(effectType = "Specific Indirect", pathDesc = "BO → JS → TI", est = 0.0039, ci_lower = -0.0055,
    ci_upper = 0.0146, std_all = 0.0122, std_ci_lower = -0.0186, std_ci_upper = 0.0429, pct_mediated = NA_real_, med_class = "")
fv_15 <- list(chisq = 3.009, df = 1, pvalue = 0.083, cmin_df = 3.009, cfi = 0.996, tli = 0.915, rmsea = 0.078, rmsea_lo = 0, rmsea_hi = 0.186, srmr = 0.006)
apa_15 <- amos_generate_apa(fit_vals = fv_15, n_obs = 330, ind_df = ind_15, has_latents = FALSE)
stopifnot(grepl("0.004, 95% CI [-0.005, 0.015]; &beta; = .012, 95% CI [-.019, .043])", apa_15, fixed = TRUE) ||
          grepl("0.004, 95% CI [-0.006, 0.015]; &beta; = .012, 95% CI [-.019, .043])", apa_15, fixed = TRUE))
stopifnot(grepl("lenient cutoffs", apa_15), grepl("few degrees of freedom", apa_15), !grepl("% mediated", apa_15, fixed = TRUE))
mk_15 <- function(est, lo, hi) data.frame(est = est, pvalue = NA_real_, ci.lower = lo, ci.upper = hi)
stopifnot(is.na(amos_classify_mediation(mk_15(.2, .1, .3), mk_15(.01, -.1, .1), mk_15(.21, .1, .3), ci_used = TRUE)$pct_mediated))
stopifnot(is.finite(amos_classify_mediation(mk_15(.2, .1, .3), mk_15(.1, .05, .2), mk_15(.3, .1, .5), ci_used = TRUE)$pct_mediated))
cat("  [15d] OK\n[PASS] Test 15 passed.\n")

cat("\n[Test 10] Real jmvcore End-to-End Integration...\n")
has_jmv <- requireNamespace("jmvcore", quietly = TRUE)
has_pkg <- requireNamespace("AmosSEM", quietly = TRUE)
if (identical(Sys.getenv("CI"), "true")) {
    stopifnot(has_jmv, has_pkg)
}
if (has_jmv && has_pkg) {
    # 10a. Fresh empty launch (regression guard for private$.init() crash)
    # Use 0x0 data.frame() for zero-variable launch (avoids upstream jmvcore::select()
    # bug when length(varsRequired) == 0 && ncol(df) > 0), plus 300-row no-model launch.
    res_empty <- AmosSEM::amossem(data = data.frame())
    stopifnot(grepl("Quick Start", res_empty$modelInfo$content))
    stopifnot(!isTRUE(res_empty$simpleSlopesTable$visible))
    stopifnot(!isTRUE(res_empty$modMedTable$visible))
    stopifnot(!isTRUE(res_empty$modPlot$visible))

    res_novars <- AmosSEM::amossem(data = demo_df, obsVars = "Age")
    stopifnot(grepl("Quick Start", res_novars$modelInfo$content))
    stopifnot(!isTRUE(res_novars$simpleSlopesTable$visible))
    cat("  [10a] OK\n")

    # 10b. Pause mode (doNotRun = TRUE) with syntax preview
    res_pause <- AmosSEM::amossem(
        data = demo_df,
        factors = base_f3,
        structuralModels = list(list(), list(list("Support")), list(list("Support"), list("Engagement"))),
        controlVars = c("Age", "Edu"),
        doNotRun = TRUE,
        showSyntax = TRUE
    )
    stopifnot(grepl("Editing Paused", res_pause$modelInfo$content))
    stopifnot(grepl("Age", res_pause$syntaxOutput$content))
    cat("  [10b] OK\n")

    # 10c. Full SEM + Controls + Moderation + Mediation + CovPairs + Diagnostics + Custom 90% CI
    full_f4 <- list(
        list(label = "Support",     vars = c("s1", "s2", "s3", "s4")),
        list(label = "Engagement",  vars = c("e1", "e2", "e3", "e4")),
        list(label = "Performance", vars = c("p1", "p2", "p3", "p4")),
        list(label = "Autonomy",    vars = c("w1", "w2", "w3"))
    )
    res_full <- AmosSEM::amossem(
        data = demo_df,
        factors = full_f4,
        structuralModels = list(list(), list(list("Support")), list(list("Support"), list("Engagement")), list()),
        controlVars = c("Age", "Edu"),
        controlTarget = "all_endo",
        controlCovaryExog = TRUE,
        moderations = list(list(predictor = list("Support"), outcome = list("Engagement"), moderator = list("Autonomy"))),
        modMethod = "composite",
        covPairs = list(list(i1 = "s1", i2 = "s2")),
        autoIndirect = TRUE,
        ciLevel = 90,
        showNormality = TRUE,
        showOutliers = TRUE,
        showResiduals = TRUE,
        showModIndices = TRUE,
        showSyntax = TRUE,
        showDiagram = TRUE,
        showModPlot = TRUE
    )
    stopifnot(res_full$fitTable$rowCount == 1L)
    cfi_10c <- res_full$fitTable$asDF$cfi[1L]
    stopifnot(is.finite(cfi_10c))
    stopifnot(identical(res_full$loadingsTable$getColumn("ci_lower")$superTitle, "90% CI"))
    stopifnot(identical(res_full$loadingsTable$getColumn("std_ci_lower")$superTitle, "90% Std. CI"))
    stopifnot(identical(res_full$simpleSlopesTable$getColumn("ci_lower")$superTitle, "90% CI"))
    stopifnot(identical(res_full$modMedTable$getColumn("ci_lower")$superTitle, "90% CI"))
    reg_df_10c <- res_full$regressionsTable$asDF
    stopifnot(all(c("Focal", "Moderation", "Control") %in% reg_df_10c$role))
    stopifnot(res_full$indirectTable$rowCount > 0L)
    stopifnot(res_full$simpleSlopesTable$rowCount >= 3L)
    stopifnot(res_full$modMedTable$rowCount >= 1L)
    stopifnot(res_full$reliabilityTable$rowCount == 4L)
    stopifnot(res_full$discriminantTable$rowCount == 6L)
    stopifnot(res_full$normalityTable$rowCount > 0L)
    stopifnot(res_full$mardiaTable$rowCount == 2L)
    stopifnot(res_full$outliersTable$rowCount > 0L)
    stopifnot(!is.null(res_full$diagram$state))
    stopifnot(!is.null(res_full$modPlot$state))

    png_10c_diag <- file.path(out_dir, "diagram_jmvcore_full.png")
    grDevices::png(png_10c_diag, width = 1100, height = 760, res = 130)
    amos_render_diagram(res_full$diagram$state)
    grDevices::dev.off()
    stopifnot(file.exists(png_10c_diag) && file.info(png_10c_diag)$size > 1000)

    png_10c_mod <- file.path(out_dir, "modplot_jmvcore_full.png")
    grDevices::png(png_10c_mod, width = 900, height = 600, res = 130)
    amos_render_moderation_plot(res_full$modPlot$state)
    grDevices::dev.off()
    stopifnot(file.exists(png_10c_mod) && file.info(png_10c_mod)$size > 1000)
    cat("  [10c] OK\n")

    # 10d. Multi-group + Invariance
    res_mg <- AmosSEM::amossem(
        data = demo_df,
        factors = base_f3,
        structuralModels = list(list(), list(list("Support")), list(list("Support"), list("Engagement"))),
        groupVar = "Group",
        runInvariance = TRUE
    )
    stopifnot(res_mg$invarianceTable$rowCount >= 4L)
    inv_10d <- res_mg$invarianceTable$asDF
    stopifnot(all(inv_10d$verdict != "Did not converge"))
    stopifnot(all(is.finite(inv_10d$chisq) & is.finite(inv_10d$df)))
    stopifnot(all(diff(inv_10d$df) > 0L))
    cat("  [10d] OK\n")

    # 10e. Pure CFA + Controls graceful skip
    res_cfa <- AmosSEM::amossem(
        data = demo_df,
        factors = base_f3,
        controlVars = c("Age", "Edu")
    )
    stopifnot(grepl("no structural paths exist yet", res_cfa$modelInfo$content))
    cat("  [10e] OK\n")

    # 10f. Pure Observed Path Model (0 latent factors) + Controls + Moderation + Mediation
    res_obs <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1", "w1"),
        structuralModels = list(list(), list(list("s1")), list(list("s1"), list("e1")), list()),
        controlVars = c("Age", "Edu"),
        moderations = list(list(predictor = list("s1"), outcome = list("p1"), moderator = list("w1"))),
        autoIndirect = TRUE,
        showDiagram = TRUE,
        showModPlot = TRUE
    )
    stopifnot(res_obs$fitTable$rowCount == 1L)
    reg_df_10f <- res_obs$regressionsTable$asDF
    stopifnot(all(c("Focal", "Moderation", "Control") %in% reg_df_10f$role))
    stopifnot(res_obs$indirectTable$rowCount > 0L)
    stopifnot(res_obs$simpleSlopesTable$rowCount >= 3L)
    stopifnot(!isTRUE(res_obs$loadingsTable$visible))
    stopifnot(!isTRUE(res_obs$reliabilityTable$visible))
    stopifnot(!is.null(res_obs$diagram$state))
    png_10f <- file.path(out_dir, "diagram_observed_path.png")
    grDevices::png(png_10f, width = 1000, height = 680, res = 130)
    amos_render_diagram(res_obs$diagram$state)
    grDevices::dev.off()
    stopifnot(file.exists(png_10f) && file.info(png_10f)$size > 1000)
    cat("  [10f] OK\n")

    cat("[PASS] Test 10 passed.\n")

    cat("\n[Test 11] v1.4.0 One-Step Mediation, Parallel M1~~M2, Direct-Omitted, Bootstrap, CJK & Saturated APA...\n")

    # 11a. Pure Observed One-Step Simple Mediation (ZERO structuralModels needed!) + Saturated APA + Collinear Triangle Diagram
    res_11a <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medDirect = TRUE,
        showDiagram = TRUE,
        showApa = TRUE
    )
    stopifnot(res_11a$fitTable$rowCount == 1L)
    stopifnot(res_11a$indirectTable$rowCount >= 3L) # Specific Indirect + Direct + Total
    ind_11a <- res_11a$indirectTable$asDF
    stopifnot(any(grepl("→", ind_11a$pathDesc)))
    stopifnot(grepl("just-identified|saturated", res_11a$apaSummary$content, ignore.case = TRUE))
    stopifnot(grepl("path analysis", res_11a$apaSummary$content, ignore.case = TRUE))
    png_11a <- file.path(out_dir, "diagram_med_triangle.png")
    grDevices::png(png_11a, width = 1000, height = 680, res = 130)
    amos_render_diagram(res_11a$diagram$state)
    grDevices::dev.off()
    stopifnot(file.exists(png_11a) && file.info(png_11a)$size > 1000)
    cat("  [11a] OK\n")

    # 11b. Parallel Mediation (2 mediators in one row -> auto M1 ~~ M2 disturbance covariance + Total Indirect)
    res_11b <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "w1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1", "w1"), outcome = list("p1"))),
        medDirect = TRUE,
        showSyntax = TRUE
    )
    stopifnot(grepl("e1 ~~ w1|w1 ~~ e1", res_11b$syntaxOutput$content))
    ind_11b <- res_11b$indirectTable$asDF
    stopifnot(sum(ind_11b$effectType == "Specific Indirect") == 2L)
    stopifnot(any(ind_11b$effectType == "Total Indirect"))
    cat("  [11b] OK\n")

    # 11c. Omitted Direct Path (medDirect = FALSE) -> must NOT falsely claim "Full (Indirect-Only)"
    res_11c <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medDirect = FALSE
    )
    ind_11c <- res_11c$indirectTable$asDF
    spec_11c <- ind_11c[ind_11c$effectType == "Specific Indirect", , drop = FALSE]
    stopifnot(nrow(spec_11c) == 1L)
    stopifnot(grepl("Direct Omitted", spec_11c$med_class[1L]))
    stopifnot(is.na(spec_11c$pct_mediated[1L]))
    cat("  [11c] OK\n")

    # 11d. One-Step Mediation + One-Step Moderation + One-Click Controls (zero Structural Paths touched!) + Hayes IMM
    res_11d <- AmosSEM::amossem(
        data = demo_df,
        factors = full_f4,
        mediations = list(list(predictor = list("Support"), mediator = list("Engagement"), outcome = list("Performance"))),
        moderations = list(list(predictor = list("Support"), outcome = list("Engagement"), moderator = list("Autonomy"))),
        modMethod = "composite",
        controlVars = c("Age", "Edu"),
        controlTarget = "all_endo",
        showSyntax = TRUE
    )
    reg_11d <- res_11d$regressionsTable$asDF
    stopifnot(all(c("Focal", "Moderation", "Control") %in% reg_11d$role))
    stopifnot(res_11d$indirectTable$rowCount >= 3L)
    # Moderator Autonomy must NOT leak as a mediation source into indirectTable
    ind_11d <- res_11d$indirectTable$asDF
    stopifnot(!any(grepl("^Autonomy →", ind_11d$pathDesc)))
    stopifnot(res_11d$modMedTable$rowCount >= 1L)
    cat("  [11d] OK\n")

    # 11e. Pure CFA with autoIndirect = TRUE (new default) must HIDE indirectTable cleanly
    res_11e <- AmosSEM::amossem(
        data = demo_df,
        factors = base_f3,
        autoIndirect = TRUE
    )
    stopifnot(!isTRUE(res_11e$indirectTable$visible))
    cat("  [11e] OK\n")

    # 11f. Pure Observed Path Multi-Group Invariance (0 latents -> 4-level observed path invariance)
    res_11f <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        groupVar = "Group",
        runInvariance = TRUE
    )
    stopifnot(res_11f$invarianceTable$rowCount == 4L)
    inv_11f <- res_11f$invarianceTable$asDF
    stopifnot(any(grepl("Equal Regressions", inv_11f$model)))
    stopifnot(all(inv_11f$verdict != "Did not converge"))
    stopifnot(all(is.finite(inv_11f$chisq) & is.finite(inv_11f$df)))
    stopifnot(all(diff(inv_11f$df) > 0L))
    cat("  [11f] OK\n")

    # 11g. CJK equal-length moderation & mediation collision guard + Control overlap guard + 1-click medBootstrap
    demo_cjk <- demo_df
    demo_cjk[["壓力"]] <- demo_df$s1
    demo_cjk[["支持"]] <- demo_df$w1
    demo_cjk[["動機"]] <- demo_df$e1
    demo_cjk[["領導"]] <- demo_df$w2
    demo_cjk[["績效"]] <- demo_df$p1
    res_11g <- AmosSEM::amossem(
        data = demo_cjk,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("壓力", "支持", "動機", "領導", "績效"),
        mediations = list(list(predictor = list("壓力"), mediator = list("動機"), outcome = list("績效"))),
        moderations = list(
            list(predictor = list("壓力"), outcome = list("績效"), moderator = list("支持")),
            list(predictor = list("動機"), outcome = list("績效"), moderator = list("領導"))
        ),
        controlVars = c("壓力", "Age"), # '壓力' overlaps focal predictor -> must be gracefully skipped!
        medBootstrap = TRUE,
        bootSamples = 100L,
        bootSeed = 42L
    )
    stopifnot(res_11g$simpleSlopesTable$rowCount == 6L) # 2 distinct CJK moderations x 3 levels!
    stopifnot(grepl("skipped", res_11g$modelInfo$content, ignore.case = TRUE))
    stopifnot(grepl("Bootstrap", res_11g$modelInfo$content))
    cat("  [11g] OK\n")

    cat("[PASS] Test 11 passed.\n")

    cat("\n[Test 12] v1.4.2 Parallel Bootstrap Acceleration, iseed Reproducibility & Smart Fit Cache...\n")

    # 12a. Unit tests for amos_resolve_parallel()
    p_off <- amos_resolve_parallel(use_parallel = FALSE, req_cores = 0L)
    stopifnot(identical(p_off$parallel, "no") && identical(p_off$ncpus, 1L))
    p_one <- amos_resolve_parallel(use_parallel = TRUE, req_cores = 1L)
    stopifnot(identical(p_one$parallel, "no") && identical(p_one$ncpus, 1L))
    p_auto <- amos_resolve_parallel(use_parallel = TRUE, req_cores = 0L)
    stopifnot(p_auto$ncpus >= 1L && p_auto$ncpus <= p_auto$max_cpu)
    p_clamp <- amos_resolve_parallel(use_parallel = TRUE, req_cores = 999L)
    stopifnot(p_clamp$ncpus >= 1L && p_clamp$ncpus <= p_clamp$max_cpu)
    if (p_clamp$max_cpu > 1L) {
        stopifnot(!is.null(p_clamp$note) && grepl("exceeds safe limit", p_clamp$note))
    }
    cat(sprintf("  [12a] OK (detected=%d, max_cpu=%d, auto=%s/%d)\n", p_auto$detected, p_auto$max_cpu, p_auto$parallel, p_auto$ncpus))

    # 12b. Parallel bootstrap + exact reproducibility via iseed
    AmosSEM:::amos_fit_cache_clear()
    res_12b1 <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medBootstrap = TRUE,
        bootSamples = 100L,
        bootSeed = 1234L,
        bootParallel = TRUE,
        bootCores = 0L
    )
    stopifnot(res_12b1$indirectTable$rowCount >= 3L)
    stopifnot(grepl("Bootstrap", res_12b1$modelInfo$content))

    AmosSEM:::amos_fit_cache_clear()
    res_12b2 <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medBootstrap = TRUE,
        bootSamples = 100L,
        bootSeed = 1234L,
        bootParallel = TRUE,
        bootCores = 0L
    )
    ci_diff_12b <- max(abs(res_12b1$indirectTable$asDF$ci_lower - res_12b2$indirectTable$asDF$ci_lower), na.rm = TRUE)
    stopifnot(is.finite(ci_diff_12b) && ci_diff_12b < 1e-10)
    cat(sprintf("  [12b] OK (max CI diff = %.2e)\n", ci_diff_12b))

    # 12c. Smart fit cache HIT (change diagramTheme, bootCiType, ciLevel, showNormality only)
    res_12c <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medBootstrap = TRUE,
        bootSamples = 100L,
        bootSeed = 1234L,
        bootParallel = TRUE,
        bootCores = 0L,
        diagramTheme = "modern",
        bootCiType = "bca.simple",
        ciLevel = 90,
        showNormality = TRUE
    )
    stopifnot(grepl("cached", res_12c$modelInfo$content, ignore.case = TRUE))
    stopifnot(identical(res_12c$indirectTable$getColumn("ci_lower")$superTitle, "90% CI"))
    stopifnot(res_12c$normalityTable$rowCount > 0L)
    cat("  [12c] OK\n")

    # 12d. Smart fit cache INVALIDATION (change bootSamples 100 -> 110)
    res_12d <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medBootstrap = TRUE,
        bootSamples = 110L,
        bootSeed = 1234L,
        bootParallel = TRUE,
        bootCores = 0L
    )
    stopifnot(!grepl("cached", res_12d$modelInfo$content, ignore.case = TRUE))
    cat("  [12d] OK\n")

    # 12e. Random seed (bootSeed = 0L) must bypass fit cache
    res_12e1 <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medBootstrap = TRUE,
        bootSamples = 100L,
        bootSeed = 0L,
        bootParallel = FALSE
    )
    res_12e2 <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "p1"),
        mediations = list(list(predictor = list("s1"), mediator = list("e1"), outcome = list("p1"))),
        medBootstrap = TRUE,
        bootSamples = 100L,
        bootSeed = 0L,
        bootParallel = FALSE
    )
    stopifnot(!grepl("cached", res_12e2$modelInfo$content, ignore.case = TRUE))
    cat("  [12e] OK\n")

    cat("[PASS] Test 12 passed.\n")

    cat("\n[Test 13] v1.4.3 Auto-Detected Multiple Mediation (Structural Paths) + Parallel M1~~M2 + Reachability Guard...\n")

    # 13a. Pure structuralModels parallel multiple mediation (zero mediations rows!) with autoParallelCov = TRUE
    res_13a <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "w1", "p1"),
        structuralModels = list(
            list(),
            list(list("s1")),
            list(list("s1")),
            list(list("s1"), list("e1"), list("w1"))
        ),
        autoIndirect = TRUE,
        autoParallelCov = TRUE,
        showSyntax = TRUE
    )
    ind_13a <- res_13a$indirectTable$asDF
    stopifnot(sum(ind_13a$effectType == "Specific Indirect") == 2L)
    stopifnot(any(ind_13a$effectType == "Total Indirect"))
    stopifnot(any(ind_13a$effectType == "Direct"))
    stopifnot(any(ind_13a$effectType == "Total"))
    stopifnot(res_13a$indirectTable$rowCount >= 5L)
    stopifnot(grepl("e1 ~~ w1|w1 ~~ e1", res_13a$syntaxOutput$content))
    stopifnot(grepl("parallel mediator disturbance covariance", res_13a$modelInfo$content, ignore.case = TRUE))
    cat("  [13a] OK\n")

    # 13b. Same model with autoParallelCov = FALSE -> must NOT inject e1 ~~ w1
    res_13b <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "w1", "p1"),
        structuralModels = list(
            list(),
            list(list("s1")),
            list(list("s1")),
            list(list("s1"), list("e1"), list("w1"))
        ),
        autoIndirect = TRUE,
        autoParallelCov = FALSE,
        showSyntax = TRUE
    )
    stopifnot(!grepl("e1 ~~ w1|w1 ~~ e1", res_13b$syntaxOutput$content))
    cat("  [13b] OK\n")

    # 13c. Hybrid serial + parallel multiple mediation:
    # s1 -> e1 -> w1 -> p1 (serial!), s1 -> e1 -> p1, s1 -> w1 -> p1, s1 -> w2 -> p1 (parallel!)
    res_13c <- AmosSEM::amossem(
        data = demo_df,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("s1", "e1", "w1", "w2", "p1"),
        structuralModels = list(
            list(),
            list(list("s1")),
            list(list("s1"), list("e1")),
            list(list("s1")),
            list(list("s1"), list("e1"), list("w1"), list("w2"))
        ),
        autoIndirect = TRUE,
        autoParallelCov = TRUE,
        showSyntax = TRUE
    )
    ind_13c <- res_13c$indirectTable$asDF
    spec_13c <- ind_13c[ind_13c$effectType == "Specific Indirect", , drop = FALSE]
    stopifnot(nrow(spec_13c) >= 4L)
    stopifnot(any(ind_13c$effectType == "Total Indirect"))
    syn_13c <- res_13c$syntaxOutput$content
    # Directed edge e1 -> w1 exists -> MUST NOT add e1 ~~ w1
    stopifnot(!grepl("e1 ~~ w1|w1 ~~ e1", syn_13c))
    # w2 has no directed edge to e1 or w1 -> MUST add both covariances
    stopifnot(grepl("e1 ~~ w2|w2 ~~ e1", syn_13c))
    stopifnot(grepl("w1 ~~ w2|w2 ~~ w1", syn_13c))
    cat("  [13c] OK\n")

    cat("[PASS] Test 13 passed.\n")

    cat("\n[Test 14] v1.5.0 End-to-End Integration Checks (14c-14i)...\n")
    get_tbl_notes <- function(tbl) {
        paste(c(
            tryCatch(unlist(tbl$notes, use.names = FALSE), error = function(e) character(0)),
            utils::capture.output(print(tbl))
        ), collapse = "\n")
    }

    # 14c. Fix #3: Missing values — centering must be computed on the listwise analysis sample
    set.seed(1503)
    df_14c <- data.frame(
        X = stats::rnorm(240L),
        W = stats::rnorm(240L, mean = 3.0, sd = 1.0)
    )
    df_14c$Y <- 0.4 * df_14c$X + 0.3 * df_14c$W + 0.25 * df_14c$X * df_14c$W + stats::rnorm(240L, 0, 0.8)
    # Systematically drop Y when W is high so full-sample mean(W) != complete-case mean(W)
    drop_idx <- which(df_14c$W > 3.2)
    df_14c$Y[drop_idx[seq_len(min(length(drop_idx), 60L))]] <- NA_real_
    stopifnot(abs(mean(df_14c$W) - mean(df_14c$W[!is.na(df_14c$Y)])) > 0.2)
    res_14c <- AmosSEM::amossem(
        data = df_14c,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("X", "W", "Y"),
        moderations = list(list(predictor = list("X"), outcome = list("Y"), moderator = list("W"))),
        modCentering = TRUE
    )
    sl_14c <- res_14c$simpleSlopesTable$asDF
    mean_row_14c <- sl_14c[grepl("Mean", sl_14c$level), , drop = FALSE]
    stopifnot(nrow(mean_row_14c) == 1L && abs(mean_row_14c$w_val[1L]) < 1e-6)
    cat(sprintf("  [14c] OK (analysis-sample Mean w_val = %.2e)\n", mean_row_14c$w_val[1L]))

    # 14d. Fix #4: Multi-group simple slopes must probe each group's own mean (NOT grand mean 0)
    set.seed(1504)
    n_g <- 150L
    df_14d <- data.frame(
        G = factor(rep(c("LowGrp", "HighGrp"), each = n_g)),
        X = stats::rnorm(2L * n_g),
        W = c(stats::rnorm(n_g, -1.0, 0.7), stats::rnorm(n_g, +1.0, 0.7))
    )
    df_14d$Y <- 0.3 * df_14d$X + 0.2 * df_14d$W + 0.3 * df_14d$X * df_14d$W + stats::rnorm(2L * n_g, 0, 0.7)
    res_14d <- AmosSEM::amossem(
        data = df_14d,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("X", "W", "Y"),
        moderations = list(list(predictor = list("X"), outcome = list("Y"), moderator = list("W"))),
        groupVar = "G",
        modCentering = TRUE
    )
    sl_14d <- res_14d$simpleSlopesTable$asDF
    mg_means <- sl_14d[grepl("Group Mean", sl_14d$level), , drop = FALSE]
    stopifnot(nrow(mg_means) == 2L)
    w_low_g <- mg_means$w_val[mg_means$group == "LowGrp"]
    w_high_g <- mg_means$w_val[mg_means$group == "HighGrp"]
    stopifnot(length(w_low_g) == 1L && length(w_high_g) == 1L)
    stopifnot(w_low_g < -0.5 && w_high_g > 0.5)
    cat(sprintf("  [14d] OK (LowGrp mean W=%.2f, HighGrp mean W=%.2f)\n", w_low_g, w_high_g))

    # 14e. Fix #5: Dual-stage moderated mediation (Model 58: same W on X->M and M->Y)
    set.seed(1505)
    n_58 <- 260L
    df_58 <- data.frame(
        X = stats::rnorm(n_58),
        W = stats::rnorm(n_58)
    )
    df_58$M <- 0.45 * df_58$X + 0.20 * df_58$W + 0.30 * df_58$X * df_58$W + stats::rnorm(n_58, 0, 0.7)
    df_58$Y <- 0.50 * df_58$M + 0.20 * df_58$X + 0.15 * df_58$W + 0.25 * df_58$M * df_58$W + stats::rnorm(n_58, 0, 0.7)
    res_14e <- AmosSEM::amossem(
        data = df_58,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("X", "M", "W", "Y"),
        moderations = list(
            list(predictor = list("X"), outcome = list("M"), moderator = list("W")),
            list(predictor = list("M"), outcome = list("Y"), moderator = list("W"))
        ),
        mediations = list(list(predictor = list("X"), mediator = list("M"), outcome = list("Y"))),
        medBootstrap = TRUE,
        bootSamples = 120L,
        bootSeed = 42L,
        bootCiType = "perc"
    )
    mm_14e <- res_14e$modMedTable$asDF
    stopifnot(!any(grepl("^1st Stage$|^2nd Stage$", mm_14e$stage)))
    stopifnot(sum(grepl("^Dual-Stage", mm_14e$stage)) == 4L) # Low, Mean, High, Diff
    # Check exact quadratic formula (a1 + a3*w)*(b1 + b3*w) matches table
    reg_14e <- res_14e$regressionsTable$asDF
    a1 <- reg_14e$est[reg_14e$from == "X" & reg_14e$to == "M"][1L]
    a3 <- reg_14e$est[reg_14e$to == "M" & reg_14e$role == "Moderation"][1L]
    b1 <- reg_14e$est[reg_14e$from == "M" & reg_14e$to == "Y"][1L]
    b3 <- reg_14e$est[reg_14e$to == "Y" & reg_14e$role == "Moderation"][1L]
    sl_14e_xm <- res_14e$simpleSlopesTable$asDF[res_14e$simpleSlopesTable$asDF$path_label == "X → M", , drop = FALSE]
    w_probes_58 <- sl_14e_xm$w_val
    expected_58 <- c((a1 + a3 * w_probes_58) * (b1 + b3 * w_probes_58))
    expected_58 <- c(expected_58, expected_58[3L] - expected_58[1L])
    stopifnot(max(abs(mm_14e$imm - expected_58)) < 1e-6)
    cat("  [14e] OK\n")

    # 14f. Fix #6: Bootstrap draws used in simpleSlopesTable & modMedTable (BC and perc)
    sl_notes_14e <- get_tbl_notes(res_14e$simpleSlopesTable)
    mm_notes_14e <- get_tbl_notes(res_14e$modMedTable)
    stopifnot(grepl("Bootstrap", sl_notes_14e) && !grepl("Delta-method SEs", sl_notes_14e))
    stopifnot(grepl("Bootstrap", mm_notes_14e) && !grepl("Delta-method SEs", mm_notes_14e))
    # Verify BC (bca.simple) runs via fit cache without error and produces valid finite CIs
    res_14f_bc <- AmosSEM::amossem(
        data = df_58,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("X", "M", "W", "Y"),
        moderations = list(
            list(predictor = list("X"), outcome = list("M"), moderator = list("W")),
            list(predictor = list("M"), outcome = list("Y"), moderator = list("W"))
        ),
        mediations = list(list(predictor = list("X"), mediator = list("M"), outcome = list("Y"))),
        medBootstrap = TRUE,
        bootSamples = 120L,
        bootSeed = 42L,
        bootCiType = "bca.simple"
    )
    stopifnot(all(is.finite(res_14f_bc$simpleSlopesTable$asDF$ci_lower)))
    stopifnot(all(is.finite(res_14f_bc$modMedTable$asDF$ci_lower)))
    stopifnot(grepl("BC \\(bias-corrected\\)", res_14f_bc$modelInfo$content))
    cat("  [14f] OK\n")

    # 14g. Fix #7 & #9: BC option title in .a.yaml & lavaan version / Std. CI label in modelInfo
    a_yaml_txt <- paste(readLines("jamovi/amossem.a.yaml", warn = FALSE), collapse = "\n")
    stopifnot(grepl("Bias-Corrected \\(BC\\)", a_yaml_txt))
    stopifnot(!grepl("Bias-Corrected \\(BCa\\)", a_yaml_txt))
    stopifnot(grepl("lavaan", res_14e$modelInfo$content) && grepl("Std\\. CI:", res_14e$modelInfo$content))
    cat("  [14g] OK\n")

    # 14h. Fix #8 & #10: Product-of-SDs interaction beta note & uncentered W=0 note
    reg_notes_14e <- get_tbl_notes(res_14e$regressionsTable)
    stopifnot(grepl("β_std", reg_notes_14e) && grepl("SD\\(X\\)", reg_notes_14e))
    res_14h_unc <- AmosSEM::amossem(
        data = df_58,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("X", "M", "W", "Y"),
        moderations = list(list(predictor = list("X"), outcome = list("M"), moderator = list("W"))),
        mediations = list(list(predictor = list("X"), mediator = list("M"), outcome = list("Y"))),
        modCentering = FALSE
    )
    ind_notes_14h <- get_tbl_notes(res_14h_unc$indirectTable)
    reg_notes_14h <- get_tbl_notes(res_14h_unc$regressionsTable)
    stopifnot(grepl("W = 0", ind_notes_14h) && grepl("NOT at Mean", ind_notes_14h))
    stopifnot(grepl("W = 0", reg_notes_14h))
    cat("  [14h] OK\n")

    # 14i. Fix #11: Variable & factor names with spaces, hyphens, and parentheses end-to-end
    df_14i <- data.frame(
        "BO total" = demo_df$s1,
        "TI-6" = demo_df$e1,
        "PE (score)" = demo_df$w1,
        "Outcome-1" = demo_df$p1,
        "x-1" = demo_df$s1,
        "x-2" = demo_df$s2,
        "x-3" = demo_df$s3,
        "y-1" = demo_df$p1,
        "y-2" = demo_df$p2,
        "y-3" = demo_df$p3,
        "Job Role" = demo_df$Edu,
        check.names = FALSE,
        stringsAsFactors = FALSE
    )
    res_14i <- AmosSEM::amossem(
        data = df_14i,
        factors = list(list(label = "F1", vars = NULL)),
        obsVars = c("BO total", "TI-6", "PE (score)", "Outcome-1"),
        mediations = list(list(predictor = list("BO total"), mediator = list("TI-6"), outcome = list("Outcome-1"))),
        moderations = list(list(predictor = list("BO total"), outcome = list("Outcome-1"), moderator = list("PE (score)"))),
        controlVars = c("Job Role"),
        showSyntax = TRUE,
        showDiagram = TRUE,
        showApa = TRUE
    )
    stopifnot(res_14i$fitTable$rowCount == 1L)
    reg_14i <- res_14i$regressionsTable$asDF
    ind_14i <- res_14i$indirectTable$asDF
    sl_14i <- res_14i$simpleSlopesTable$asDF
    stopifnot(any(reg_14i$from == "BO total") && any(reg_14i$to == "Outcome-1"))
    stopifnot(any(grepl("BO total → TI-6 → Outcome-1", ind_14i$pathDesc)))
    stopifnot(any(sl_14i$moderator == "PE (score)"))
    stopifnot(grepl("BO total", res_14i$apaSummary$content) && grepl("TI-6", res_14i$apaSummary$content))
    stopifnot(!is.null(res_14i$diagram$state))
    png_14i <- file.path(out_dir, "diagram_aliased_names.png")
    grDevices::png(png_14i, width = 1000, height = 680, res = 130)
    amos_render_diagram(res_14i$diagram$state)
    grDevices::dev.off()
    stopifnot(file.exists(png_14i) && file.info(png_14i)$size > 1000)
    # Also test latent factors with spaces/hyphens for loadingsTable & reliabilityTable
    res_14i_lat <- AmosSEM::amossem(
        data = df_14i,
        factors = list(
            list(label = "Latent X-1", vars = c("x-1", "x-2", "x-3")),
            list(label = "Latent Y-1", vars = c("y-1", "y-2", "y-3"))
        ),
        structuralModels = list(list(), list(list("Latent X-1"))),
        showReliability = TRUE
    )
    stopifnot(res_14i_lat$fitTable$rowCount == 1L)
    stopifnot(any(res_14i_lat$loadingsTable$asDF$latent == "Latent X-1"))
    stopifnot(any(res_14i_lat$loadingsTable$asDF$indicator == "x-1"))
    stopifnot(any(res_14i_lat$reliabilityTable$asDF$latent == "Latent X-1"))
    cat("  [14i] OK\n")

    cat("[PASS] Test 14 passed.\n\n=== ALL 15 AmosSEM v1.5.1 TESTS PASSED SUCCESSFULLY! ===\n")
} else {
    cat("[SKIP] Tests 10-14 (jmvcore integration) skipped (jmvcore or installed AmosSEM package not available locally).\n")
}
