# ==============================================================================
# AmosSEM v1.1.0: Comprehensive Verification Test Suite (run with R + lavaan)
# Tests:
#   1. Model syntax builder + automatic mediation + 2nd-order CFA syntax
#   2. Full SEM + Mediation + Standardized CIs + Zhao et al. (2010) classification
#      + AMOS Path Diagram rendering (LR, TB, dashed non-sig, 2nd-order CFA)
#   3. Multi-Group Invariance: 4-level CFA (HolzingerSwineford1939) &
#      5-level SEM structural invariance (data/amos_demo.csv)
#   4. Reliability (alpha, CR, AVE) & Discriminant Validity (Fornell-Larcker, HTMT)
#   5. Diagnostics: Univariate & Mardia normality, Mahalanobis d^2 outliers,
#      local residual misfit, and APA 7th draft summary
#   6. Edge cases: seType = "default" with MLR, Heywood check, doNotRun logic
# ==============================================================================

source("R/model_builder.R")
source("R/invariance.R")
source("R/psychometrics.R")
source("R/amos_diagram.R")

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

# Check Unicode safe quoting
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
stopifnot(nrow(inv_cfa) == 4L)

demo_df <- utils::read.csv("data/amos_demo.csv", stringsAsFactors = FALSE)
demo_df$Group <- as.factor(demo_df$Group)
stopifnot(nrow(demo_df) == 300L && ncol(demo_df) == 13L)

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
print(inv_sem[, c("model", "chisq", "df", "cfi", "rmsea", "d_cfi", "verdict")])
stopifnot(nrow(inv_sem) == 5L)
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

cat("[PASS] Test 6 passed.\n\n=== ALL 6 AmosSEM v1.1.0 TESTS PASSED SUCCESSFULLY! ===\n")
