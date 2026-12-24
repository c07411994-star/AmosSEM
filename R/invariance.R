# ==============================================================================
# AmosSEM: Multi-Group Measurement Invariance Engine
# Sequentially fits Configural -> Metric -> Scalar -> Strict models and
# evaluates delta-chi-square, delta-CFI, and delta-RMSEA (Chen, 2007).
# ==============================================================================

#' Run 4- or 5-level measurement (and structural) invariance hierarchy
#'
#' @param syntax Character lavaan model syntax
#' @param data data.frame containing observed variables and grouping column
#' @param group_var Character name of grouping variable
#' @param estimator Character lavaan estimator (e.g. "ML", "MLR", "WLSMV")
#' @param missing Character missing data option ("listwise", "fiml", "fiml.x")
#' @param std_lv Logical standardize latent variables
#' @param has_regressions Logical append 5th level constraining structural regressions
#' @param ordered_arg Logical treat observed indicators as ordered categorical
#' @param has_latents Logical whether model contains latent factors (FALSE runs observed path invariance)
#' @return data.frame with invariance comparison rows
amos_run_invariance <- function(
    syntax,
    data,
    group_var,
    estimator = "ML",
    missing = "listwise",
    std_lv = FALSE,
    has_regressions = FALSE,
    ordered_arg = FALSE,
    has_latents = TRUE
) {
    if (isTRUE(ordered_arg)) {
        if (!isTRUE(has_latents) && isTRUE(has_regressions)) {
            levels_spec <- list(
                list(name = "1. Unconstrained",                                      equal = character(0)),
                list(name = "2. Equal Regressions",                                  equal = c("regressions")),
                list(name = "3. Equal Regressions + Thresholds",                     equal = c("regressions", "thresholds", "intercepts")),
                list(name = "4. Equal Regressions + Thresholds + Residuals (Theta)", equal = c("regressions", "thresholds", "intercepts", "residuals"))
            )
        } else {
            levels_spec <- list(
                list(name = "1. Configural (Unconstrained)",         equal = character(0)),
                list(name = "2. Metric (Equal Loadings)",            equal = c("loadings")),
                list(name = "3. Scalar (Equal Loadings + Thresholds)", equal = c("loadings", "thresholds", "intercepts")),
                list(name = "4. Strict (Equal Residuals, Theta)",    equal = c("loadings", "thresholds", "intercepts", "residuals"))
            )
            if (isTRUE(has_regressions)) {
                levels_spec[[5L]] <- list(
                    name = "5. Structural (Equal Regressions)",
                    equal = c("loadings", "thresholds", "intercepts", "residuals", "regressions")
                )
            }
        }
    } else if (!isTRUE(has_latents) && isTRUE(has_regressions)) {
        levels_spec <- list(
            list(name = "1. Unconstrained",                           equal = character(0)),
            list(name = "2. Equal Regressions",                       equal = c("regressions")),
            list(name = "3. Equal Regressions + Intercepts",          equal = c("regressions", "intercepts")),
            list(name = "4. Equal Regressions + Intercepts + Residuals", equal = c("regressions", "intercepts", "residuals"))
        )
    } else {
        levels_spec <- list(
            list(name = "1. Configural (Unconstrained)", equal = character(0)),
            list(name = "2. Metric (Equal Loadings)",    equal = c("loadings")),
            list(name = "3. Scalar (Equal Intercepts)",  equal = c("loadings", "intercepts")),
            list(name = "4. Strict (Equal Residuals)",   equal = c("loadings", "intercepts", "residuals"))
        )
        if (isTRUE(has_regressions)) {
            levels_spec[[5L]] <- list(
                name = "5. Structural (Equal Regressions)",
                equal = c("loadings", "intercepts", "residuals", "regressions")
            )
        }
    }

    fit_level <- function(equal) {
        tryCatch({
            args <- list(
                model = syntax,
                data = data,
                group = group_var,
                estimator = estimator,
                missing = missing,
                std.lv = std_lv
            )
            if (isTRUE(ordered_arg)) {
                args$ordered <- TRUE
                args$parameterization <- "theta"
            }
            if (length(equal) > 0L) args$group.equal <- equal
            suppressWarnings(do.call("sem", args, envir = asNamespace("lavaan")))
        }, error = function(e) NULL)
    }
    is_converged <- function(f) !is.null(f) && isTRUE(lavaan::lavInspect(f, "converged"))

    # Binary indicators have one threshold, so loadings, thresholds, and residual variances
    # cannot be separated across groups (Millsap & Yun-Tein, 2004; Wu & Estabrook, 2016).
    # Test them jointly instead of reporting unidentified Scalar/Strict steps.
    binary_items <- character(0)
    if (isTRUE(ordered_arg)) {
        base_fit <- fit_level(character(0))
        ov_ord <- if (is.null(base_fit)) character(0) else {
            tryCatch(lavaan::lavNames(base_fit, "ov.ord"), error = function(e) character(0))
        }
        ov_ord <- intersect(ov_ord, names(data))
        binary_items <- ov_ord[vapply(ov_ord, function(v) {
            length(unique(stats::na.omit(data[[v]]))) == 2L
        }, logical(1))]
        if (length(binary_items) > 0L) {
            if (!isTRUE(has_latents) && isTRUE(has_regressions)) {
                levels_spec <- levels_spec[c(1L, 2L, 4L)]
                levels_spec[[3L]]$name <- "3. Equal Regressions + Thresholds + Residuals (joint; binary)"
            } else {
                joint <- c("loadings", "thresholds", "intercepts", "residuals")
                levels_spec <- list(
                    levels_spec[[1L]],
                    list(name = "2. Joint (Loadings + Thresholds + Residuals; binary items)", equal = joint)
                )
                if (isTRUE(has_regressions)) {
                    levels_spec[[3L]] <- list(
                        name = "3. Structural (Equal Regressions)",
                        equal = c(joint, "regressions")
                    )
                }
            }
        }
    }

    fits <- lapply(levels_spec, function(spec) fit_level(spec$equal))
    ok <- vapply(fits, is_converged, logical(1))
    fms <- lapply(seq_along(fits), function(i) {
        if (ok[i]) suppressWarnings(lavaan::fitMeasures(fits[[i]])) else numeric(0)
    })

    get_fit_val <- function(fm, keys) {
        for (k in keys) {
            if (k %in% names(fm) && !is.na(fm[[k]])) {
                return(as.numeric(fm[[k]]))
            }
        }
        NA_real_
    }
    # Use one version of CFI/RMSEA for the whole table: a change between, e.g., a robust CFI
    # and a scaled CFI is not a valid delta. Prefer robust, then scaled, then unscaled.
    pick_type <- function() {
        for (sfx in c(".robust", ".scaled", "")) {
            avail <- vapply(fms[ok], function(fm) {
                !is.na(get_fit_val(fm, paste0("cfi", sfx))) && !is.na(get_fit_val(fm, paste0("rmsea", sfx)))
            }, logical(1))
            if (length(avail) > 0L && all(avail)) return(sfx)
        }
        ""
    }
    fit_sfx <- pick_type()

    rows <- list()
    for (i in seq_along(levels_spec)) {
        spec <- levels_spec[[i]]
        fit <- fits[[i]]

        if (!ok[i]) {
            rows[[i]] <- data.frame(
                model = spec$name,
                chisq = NA_real_, df = NA_integer_,
                cfi = NA_real_, rmsea = NA_real_, srmr = NA_real_,
                d_chisq = NA_real_, d_df = NA_integer_, d_pvalue = NA_real_,
                d_cfi = NA_real_, d_rmsea = NA_real_,
                verdict = "Did not converge",
                stringsAsFactors = FALSE
            )
            next
        }

        fm <- fms[[i]]
        chisq <- get_fit_val(fm, c("chisq.scaled", "chisq"))
        df_val <- as.integer(round(get_fit_val(fm, c("df.scaled", "df"))))
        cfi <- get_fit_val(fm, paste0("cfi", fit_sfx))
        rmsea <- get_fit_val(fm, paste0("rmsea", fit_sfx))
        srmr <- get_fit_val(fm, c("srmr"))

        d_chisq <- NA_real_
        d_df <- NA_integer_
        d_pval <- NA_real_
        d_cfi <- NA_real_
        d_rmsea <- NA_real_
        verdict <- "Baseline"

        if (i > 1L) {
            if (!ok[i - 1L]) {
                verdict <- "Previous level did not converge"
            } else {
                prev_row <- rows[[i - 1L]]
                lrt <- tryCatch(
                    suppressWarnings(lavaan::lavTestLRT(fits[[i - 1L]], fit)),
                    error = function(e) NULL
                )
                if (!is.null(lrt) && nrow(lrt) >= 2L) {
                    d_chisq <- as.numeric(lrt[2L, "Chisq diff"])
                    d_df <- as.integer(round(as.numeric(lrt[2L, "Df diff"])))
                    d_pval <- as.numeric(lrt[2L, "Pr(>Chisq)"])
                } else if (!is.na(chisq) && !is.na(prev_row$chisq)) {
                    d_chisq <- chisq - prev_row$chisq
                    d_df <- df_val - prev_row$df
                }

                d_df_raw <- if (!is.na(df_val) && !is.na(prev_row$df)) {
                    as.integer(df_val - prev_row$df)
                } else {
                    NA_integer_
                }
                if (is.na(d_df)) d_df <- d_df_raw

                if (!is.na(cfi) && !is.na(prev_row$cfi)) d_cfi <- cfi - prev_row$cfi
                if (!is.na(rmsea) && !is.na(prev_row$rmsea)) d_rmsea <- rmsea - prev_row$rmsea

                # Strict nesting guard: never report "Supported" if df did not increase
                if ((!is.na(d_df) && d_df < 0L) || (!is.na(d_df_raw) && d_df_raw < 0L)) {
                    verdict <- "Invalid / Non-nested (Δdf < 0)"
                } else if ((!is.na(d_df) && d_df == 0L) || (!is.na(d_df_raw) && d_df_raw == 0L)) {
                    verdict <- "Equivalent / No added constraints (Δdf = 0)"
                } else if (is.na(d_cfi) && is.na(d_rmsea)) {
                    # Chen (2007) practical fit change criteria with NA-safe fallback
                    if (!is.na(d_pval)) {
                        verdict <- if (d_pval >= 0.05) {
                            "Supported (Δχ² p ≥ .05)"
                        } else {
                            "Not Supported (Δχ² p < .05)"
                        }
                    } else {
                        verdict <- "Unavailable"
                    }
                } else {
                    cfi_ok <- is.na(d_cfi) || (d_cfi >= -0.010)
                    rmsea_ok <- is.na(d_rmsea) || (d_rmsea <= 0.015)
                    if (cfi_ok && rmsea_ok) {
                        verdict <- "Supported (ΔCFI ≥ -.010, ΔRMSEA ≤ .015)"
                    } else if (cfi_ok || rmsea_ok) {
                        verdict <- "Partial / Borderline"
                    } else {
                        verdict <- "Not Supported"
                    }
                }
            }
        }

        rows[[i]] <- data.frame(
            model = spec$name,
            chisq = chisq,
            df = df_val,
            cfi = cfi,
            rmsea = rmsea,
            srmr = srmr,
            d_chisq = d_chisq,
            d_df = d_df,
            d_pvalue = d_pval,
            d_cfi = d_cfi,
            d_rmsea = d_rmsea,
            verdict = verdict,
            stringsAsFactors = FALSE
        )
    }

    res <- do.call(rbind, rows)
    attr(res, "fit_type") <- switch(fit_sfx, .robust = "robust", .scaled = "scaled", "unscaled")
    attr(res, "binary_items") <- binary_items
    res
}
