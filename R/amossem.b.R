# ==============================================================================
# AmosSEM: Main jamovi Analysis Implementation (R6 Class) — v1.3.2
# ==============================================================================

amossemClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "amossemClass",
    inherit = amossemBase,
    private = list(
        .init = function() {
            ci_title <- paste0(self$options$ciLevel, "% CI")
            std_ci_title <- paste0(self$options$ciLevel, "% Std. CI")
            set_super <- function(tbl, col_name, title) {
                if (!is.null(tbl) && (col_name %in% names(tbl$columns))) {
                    tbl$getColumn(col_name)$setSuperTitle(title)
                }
            }
            for (tbl_name in c("loadingsTable", "regressionsTable", "indirectTable", "simpleSlopesTable", "modMedTable")) {
                tbl <- self$results[[tbl_name]]
                set_super(tbl, "ci_lower", ci_title)
                set_super(tbl, "ci_upper", ci_title)
            }
            for (tbl_name in c("loadingsTable", "regressionsTable", "indirectTable")) {
                tbl <- self$results[[tbl_name]]
                set_super(tbl, "std_ci_lower", std_ci_title)
                set_super(tbl, "std_ci_upper", std_ci_title)
            }
            if (is.null(self$options$moderations) || length(self$options$moderations) == 0L) {
                self$results$simpleSlopesTable$setVisible(FALSE)
                self$results$modMedTable$setVisible(FALSE)
                self$results$modPlot$setVisible(FALSE)
            }
        },

        .safeFitVal = function(fm, keys) {
            for (k in keys) {
                if (k %in% names(fm) && !is.na(fm[[k]])) {
                    return(as.numeric(fm[[k]]))
                }
            }
            NA_real_
        },

        .formatHtmlNotice = function(title, body_html, tone = "info") {
            border_col <- switch(
                tone,
                error = "#DC2626",
                warn  = "#D97706",
                ok    = "#16A34A",
                "#2563EB"
            )
            bg_col <- switch(
                tone,
                error = "#FEF2F2",
                warn  = "#FFFBEB",
                ok    = "#F0FDF4",
                "#EFF6FF"
            )
            paste0(
                "<div style='border-left:4px solid ", border_col,
                "; background:", bg_col,
                "; padding:10px 14px; border-radius:4px; font-family:sans-serif; font-size:13px; line-height:1.5;'>",
                "<div style='font-weight:bold; margin-bottom:4px;'>", title, "</div>",
                body_html,
                "</div>"
            )
        },

        .mergePaths = function(model_vars, structural_models, manual_paths) {
            merged <- list()
            seen <- character(0)
            add_unique <- function(fr, to, lbl = "") {
                fr <- trimws(as.character(fr))
                to <- trimws(as.character(to))
                lbl <- trimws(as.character(if (is.null(lbl)) "" else lbl))
                if (!nzchar(fr) || !nzchar(to) || identical(fr, to)) return()
                k <- paste0(fr, "->", to)
                if (!(k %in% seen)) {
                    merged[[length(merged) + 1L]] <<- list(from = fr, to = to, label = lbl)
                    seen <<- c(seen, k)
                }
            }

            # 1. Advanced manual paths first (preserve user custom parameter labels if defined)
            if (!is.null(manual_paths) && length(manual_paths) > 0L) {
                for (p in manual_paths) {
                    add_unique(
                        if (is.null(p$from)) "" else p$from,
                        if (is.null(p$to)) "" else p$to,
                        if (is.null(p$label)) "" else p$label
                    )
                }
            }

            # 2. Zero-typing drag-and-drop structuralModels aligned by exact model_vars order
            if (!is.null(structural_models) && length(structural_models) > 0L && length(model_vars) > 0L) {
                n_map <- min(length(structural_models), length(model_vars))
                for (i in seq_len(n_map)) {
                    outcome <- model_vars[i]
                    terms <- structural_models[[i]]
                    if (is.null(terms) || length(terms) == 0L) next
                    for (trm in terms) {
                        u <- unlist(trm, use.names = FALSE)
                        if (length(u) == 0L) next
                        pred <- trimws(as.character(u[1L]))
                        add_unique(pred, outcome, "")
                    }
                }
            }

            merged
        },

        .mergeCovs = function(cov_pairs, manual_covs) {
            merged <- list()
            seen <- character(0)
            add_unique <- function(v1, v2) {
                v1 <- trimws(as.character(if (is.null(v1)) "" else v1))
                v2 <- trimws(as.character(if (is.null(v2)) "" else v2))
                if (!nzchar(v1) || !nzchar(v2)) return()
                k <- paste(sort(c(v1, v2)), collapse = "|||")
                if (!(k %in% seen)) {
                    merged[[length(merged) + 1L]] <<- list(var1 = v1, var2 = v2)
                    seen <<- c(seen, k)
                }
            }

            if (!is.null(cov_pairs) && length(cov_pairs) > 0L) {
                for (cp in cov_pairs) {
                    if (is.list(cp) && !is.null(cp$i1) && !is.null(cp$i2)) {
                        add_unique(cp$i1, cp$i2)
                    } else {
                        u <- unlist(cp, use.names = FALSE)
                        if (length(u) >= 2L) add_unique(u[1L], u[2L])
                    }
                }
            }

            if (!is.null(manual_covs) && length(manual_covs) > 0L) {
                for (cv in manual_covs) {
                    add_unique(cv$var1, cv$var2)
                }
            }

            merged
        },

        .run = function() {
            opts <- self$options
            data <- self$data

            # Check grouping variable
            group_var <- opts$groupVar
            has_group <- !is.null(group_var) && nzchar(as.character(group_var))
            n_groups <- 1L
            group_labels <- character(0)

            if (has_group && group_var %in% names(data)) {
                g_col <- data[[group_var]]
                group_labels <- levels(as.factor(g_col[!is.na(g_col)]))
                n_groups <- max(1L, length(group_labels))
            }

            # Deterministic model_vars ordering matching jamovi/js/amossem.events.js:
            # active_latents (factors with >= 1 indicator) + obsVars
            active_latents <- character(0)
            orig_indicators <- character(0)
            if (!is.null(opts$factors) && length(opts$factors) > 0L) {
                for (f in opts$factors) {
                    lbl <- trimws(as.character(if (is.null(f$label)) "" else f$label))
                    vs <- as.character(if (is.null(f$vars)) character(0) else f$vars)
                    vs <- vs[nzchar(trimws(vs))]
                    if (nzchar(lbl) && length(vs) > 0L) {
                        active_latents <- c(active_latents, lbl)
                    }
                    if (length(vs) > 0L) orig_indicators <- c(orig_indicators, vs)
                }
            }
            active_latents <- unique(active_latents)
            orig_indicators <- unique(orig_indicators)
            obs_vars_opt <- unique(trimws(as.character(if (is.null(opts$obsVars)) character(0) else opts$obsVars)))
            obs_vars_opt <- obs_vars_opt[nzchar(obs_vars_opt)]
            model_vars <- unique(c(active_latents, obs_vars_opt))

            # Merge drag-and-drop paths/covariances with optional advanced manual entries
            merged_paths <- private$.mergePaths(model_vars, opts$structuralModels, opts$paths)
            merged_covs  <- private$.mergeCovs(opts$covPairs, opts$covariances)

            # Record original observed variables BEFORE moderation adds synthetic product columns
            raw_path_vars <- if (length(merged_paths) > 0L) {
                unlist(lapply(merged_paths, function(p) c(p$from, p$to)), use.names = FALSE)
            } else character(0)
            raw_cov_vars <- if (length(merged_covs) > 0L) {
                unlist(lapply(merged_covs, function(c0) c(c0$var1, c0$var2)), use.names = FALSE)
            } else character(0)
            orig_obs_vars <- unique(setdiff(c(orig_indicators, obs_vars_opt, raw_path_vars, raw_cov_vars), active_latents))

            # Manual run / pause gate while editing complex models
            if (isTRUE(opts$doNotRun)) {
                if (isTRUE(opts$showSyntax)) {
                    df_prev <- as.data.frame(data)
                    if (has_group && group_var %in% names(df_prev)) {
                        df_prev[[group_var]] <- as.factor(df_prev[[group_var]])
                    }
                    ctrl_prev <- amos_prepare_controls(
                        data           = df_prev,
                        factors        = opts$factors,
                        paths          = merged_paths,
                        covariances    = merged_covs,
                        control_vars   = opts$controlVars,
                        control_target = opts$controlTarget,
                        covary_exog    = isTRUE(opts$controlCovaryExog),
                        group_var      = if (has_group) group_var else NULL,
                        treat_ordered  = isTRUE(opts$treatOrdered)
                    )
                    preview <- amos_build_model(
                        factors       = opts$factors,
                        paths         = ctrl_prev$paths,
                        covariances   = ctrl_prev$covariances,
                        definedParams = opts$definedParams,
                        customSyntax  = opts$customSyntax,
                        autoIndirect  = isTRUE(opts$autoIndirect),
                        n_groups      = n_groups,
                        control_vars  = ctrl_prev$ctrl_cols
                    )
                    self$results$syntaxOutput$setContent(
                        if (preview$has_model) preview$syntax else "# No model specified yet."
                    )
                }
                self$results$simpleSlopesTable$setVisible(FALSE)
                self$results$modMedTable$setVisible(FALSE)
                self$results$modPlot$setVisible(FALSE)
                self$results$modelInfo$setContent(private$.formatHtmlNotice(
                    "AmosSEM — Editing Paused (Auto-Run Deferred)",
                    paste0(
                        "<p style='margin:0;'>Estimation is paused while <b>Pause auto-run while editing model</b> is checked. ",
                        "Finish dragging latent indicators, structural paths, control variables, or moderations, then uncheck it to estimate the model.</p>"
                    ),
                    tone = "info"
                ))
                return()
            }

            # Prepare base data frame & preserve groupVar as factor
            df_raw <- as.data.frame(data)
            if (has_group && group_var %in% names(df_raw)) {
                df_raw[[group_var]] <- as.factor(df_raw[[group_var]])
            }

            # Run One-Step Zero-Jargon Moderation Preparation (auto-centering, product indicators, dummy coding)
            notes <- character(0)
            mod_prep <- amos_prepare_moderation(
                data        = df_raw,
                factors     = opts$factors,
                paths       = merged_paths,
                moderations = opts$moderations,
                mod_method  = opts$modMethod,
                center      = isTRUE(opts$modCentering)
            )
            df <- mod_prep$data
            if (length(mod_prep$notes) > 0L) {
                notes <- c(notes, mod_prep$notes)
            }

            # Warn if same variable is used simultaneously for multi-group AND as moderator
            if (has_group && length(mod_prep$mod_specs) > 0L) {
                mod_ws <- vapply(mod_prep$mod_specs, function(s) s$w, character(1))
                if (group_var %in% mod_ws) {
                    notes <- c(notes, paste0(
                        "Variable '", group_var, "' is set as both Grouping Variable and Moderator. ",
                        "Remove it from Grouping Variable when testing it as a single-group moderator."
                    ))
                    has_group <- FALSE
                    n_groups <- 1L
                }
            }

            # Run One-Click Control Variables Preparation (auto dummy coding, path injection, exog latent covariances)
            ctrl_prep <- amos_prepare_controls(
                data           = df,
                factors        = mod_prep$factors,
                paths          = mod_prep$paths,
                covariances    = merged_covs,
                control_vars   = opts$controlVars,
                control_target = opts$controlTarget,
                covary_exog    = isTRUE(opts$controlCovaryExog),
                group_var      = if (has_group) group_var else NULL,
                treat_ordered  = isTRUE(opts$treatOrdered)
            )
            df <- ctrl_prep$data
            if (length(ctrl_prep$notes) > 0L) {
                notes <- c(notes, ctrl_prep$notes)
            }

            # Build lavaan syntax from prepared inputs
            built <- amos_build_model(
                factors       = mod_prep$factors,
                paths         = ctrl_prep$paths,
                covariances   = ctrl_prep$covariances,
                definedParams = opts$definedParams,
                customSyntax  = opts$customSyntax,
                autoIndirect  = isTRUE(opts$autoIndirect),
                n_groups      = n_groups,
                control_vars  = ctrl_prep$ctrl_cols
            )

            if (isTRUE(opts$showSyntax)) {
                self$results$syntaxOutput$setContent(
                    if (built$has_model) built$syntax else "# No model specified yet."
                )
            }

            if (!built$has_model) {
                self$results$simpleSlopesTable$setVisible(FALSE)
                self$results$modMedTable$setVisible(FALSE)
                self$results$modPlot$setVisible(FALSE)
                self$results$modelInfo$setContent(private$.formatHtmlNotice(
                    "AmosSEM — Quick Start",
                    paste0(
                        "<p style='margin:0;'>Build your model with zero-typing drag-and-drop on the left panel:</p>",
                        "<ul style='margin:6px 0 0 18px; padding:0;'>",
                        "<li><b>Path Analysis (Observed Variables)</b>: Drag variables into <b>Observed Variables</b>, then drag predictors in <b>1. Structural Paths (&rarr;)</b>.</li>",
                        "<li><b>Latent SEM / CFA</b>: Drag indicators into <b>Latent Variables</b> (scroll smoothly for 4+ factors), then set paths in <b>1. Structural Paths (&rarr;)</b>.</li>",
                        "<li><b>Control Variables (Covariates)</b>: Drag demographic/control variables once — automatically controls structural paths &amp; dummy-codes categories!</li>",
                        "<li><b>2. Moderation (X &rarr; Y by W)</b>: Drag X, Y, and W — auto-centers &amp; creates X&times;W + Simple Slopes!</li>",
                        "<li><b>3. Covariances (&harr;)</b>: Select 2 items and click &rarr; to add error or factor covariances.</li>",
                        "</ul>"
                    ),
                    tone = "info"
                ))
                return()
            }

            # Coerce non-numeric observed model columns safely (never touching groupVar)
            treat_ordered <- isTRUE(opts$treatOrdered)
            obs_vars <- built$all_observed
            obs_present <- obs_vars[obs_vars %in% names(df)]
            orig_obs_present <- orig_obs_vars[orig_obs_vars %in% names(df_raw)]

            if (!treat_ordered) {
                for (vn in obs_present) {
                    if (has_group && identical(vn, group_var)) next
                    if (!is.numeric(df[[vn]])) {
                        df[[vn]] <- if (requireNamespace("jmvcore", quietly = TRUE)) {
                            jmvcore::toNumeric(df[[vn]])
                        } else {
                            suppressWarnings(as.numeric(df[[vn]]))
                        }
                    }
                }
            }

            estimator <- opts$estimator
            missing_opt <- opts$missing
            ml_family <- c("ML", "MLR", "MLM", "MLMVS", "MLMV", "MLF")

            if (treat_ordered && estimator %in% ml_family) {
                notes <- c(notes, paste0(
                    "Ordinal categorical mode enabled; switching estimator from ", estimator, " to WLSMV for categorical indicators."
                ))
                estimator <- "WLSMV"
            }

            if (missing_opt %in% c("fiml", "fiml.x") && !(estimator %in% ml_family)) {
                notes <- c(notes, paste0(
                    "FIML missing data handling requires an ML-family estimator; ",
                    "switched missing handling to listwise deletion for ", estimator, "."
                ))
                missing_opt <- "listwise"
            }

            se_opt <- opts$seType
            if (identical(se_opt, "bootstrap")) {
                if (identical(estimator, "WLSMV")) {
                    notes <- c(notes, "Bootstrap SE requested with WLSMV; using DWLS for bootstrap compatibility.")
                    estimator <- "DWLS"
                } else if (estimator %in% c("MLR", "MLM")) {
                    notes <- c(notes, paste0("Bootstrap SE requested with ", estimator, "; using ML for bootstrap compatibility."))
                    estimator <- "ML"
                }
            }

            lav_args <- list(
                model     = built$syntax,
                data      = df,
                estimator = estimator,
                missing   = missing_opt,
                std.lv    = isTRUE(opts$stdLv)
            )
            if (treat_ordered) {
                lav_args$ordered <- TRUE
            }

            # When seType == "default", omit `se` so lavaan selects the estimator's native SE
            if (identical(se_opt, "bootstrap")) {
                lav_args$se <- "bootstrap"
                lav_args$bootstrap <- as.integer(opts$bootSamples)
                if (!is.null(opts$bootSeed) && as.integer(opts$bootSeed) > 0L) {
                    set.seed(as.integer(opts$bootSeed))
                }
            } else if (!identical(se_opt, "default")) {
                lav_args$se <- se_opt
            }

            if (has_group) {
                lav_args$group <- group_var
                eq_map <- switch(
                    opts$groupEqual,
                    loadings    = c("loadings"),
                    intercepts  = c("loadings", "intercepts"),
                    residuals   = c("loadings", "intercepts", "residuals"),
                    regressions = c("regressions"),
                    means       = c("loadings", "intercepts", "means"),
                    character(0)
                )
                if (length(eq_map) > 0L) {
                    lav_args$group.equal <- eq_map
                }
            }

            if (identical(se_opt, "bootstrap")) {
                private$.checkpoint()
            }

            # Fit model via lavaan::sem
            warn_msgs <- character(0)
            fit <- tryCatch({
                withCallingHandlers(
                    do.call(lavaan::sem, lav_args),
                    warning = function(w) {
                        warn_msgs <<- c(warn_msgs, conditionMessage(w))
                        invokeRestart("muffleWarning")
                    }
                )
            }, error = function(e) {
                self$results$modelInfo$setContent(private$.formatHtmlNotice(
                    "Model Estimation Error",
                    paste0(
                        "<p style='margin:0;'><code>lavaan</code> could not estimate the model:</p>",
                        "<pre style='margin:6px 0 0 0; white-space:pre-wrap; font-size:12px;'>",
                        conditionMessage(e),
                        "</pre>"
                    ),
                    tone = "error"
                ))
                NULL
            })

            if (is.null(fit)) return()

            # --- Extract parameter estimates + standardized CIs safely ---
            converged <- isTRUE(lavaan::lavInspect(fit, "converged"))
            n_obs <- lavaan::lavInspect(fit, "ntotal")
            n_iter <- tryCatch(lavaan::lavInspect(fit, "iterations"), error = function(e) NA)
            n_par <- tryCatch(lavaan::lavInspect(fit, "npar"), error = function(e) NA)
            fm <- tryCatch(lavaan::fitMeasures(fit), error = function(e) numeric(0))
            df_model <- private$.safeFitVal(fm, c("df.scaled", "df"))

            pe_raw <- lavaan::parameterEstimates(
                fit,
                standardized = TRUE,
                ci = TRUE,
                level = opts$ciLevel / 100,
                boot.ci.type = if (identical(se_opt, "bootstrap")) opts$bootCiType else "norm"
            )
            if (!("group" %in% names(pe_raw))) pe_raw$group <- 1L
            if (!("label" %in% names(pe_raw))) pe_raw$label <- ""

            # Safely merge standardizedSolution CIs by composite key
            std_sol <- tryCatch(
                suppressWarnings(lavaan::standardizedSolution(fit, ci = TRUE, level = opts$ciLevel / 100)),
                error = function(e) NULL
            )
            pe_raw$std.ci.lower <- NA_real_
            pe_raw$std.ci.upper <- NA_real_
            if (!is.null(std_sol) && nrow(std_sol) > 0L &&
                ("ci.lower" %in% names(std_sol)) && ("ci.upper" %in% names(std_sol))) {
                if (!("group" %in% names(std_sol))) std_sol$group <- 1L
                if (!("label" %in% names(std_sol))) std_sol$label <- ""
                pe_keys <- make.unique(paste(pe_raw$group, pe_raw$lhs, pe_raw$op, pe_raw$rhs, pe_raw$label, sep = "|||"))
                ss_keys <- make.unique(paste(std_sol$group, std_sol$lhs, std_sol$op, std_sol$rhs, std_sol$label, sep = "|||"))
                m_idx <- match(pe_keys, ss_keys)
                valid_m <- !is.na(m_idx)
                pe_raw$std.ci.lower[valid_m] <- as.numeric(std_sol$ci.lower[m_idx[valid_m]])
                pe_raw$std.ci.upper[valid_m] <- as.numeric(std_sol$ci.upper[m_idx[valid_m]])
            }

            # Check for Heywood cases (negative estimated variances)
            neg_vars <- pe_raw[pe_raw$op == "~~" & pe_raw$lhs == pe_raw$rhs & !is.na(pe_raw$est) & pe_raw$est < 0, , drop = FALSE]
            if (nrow(neg_vars) > 0L) {
                notes <- c(notes, paste0(
                    "<b>Heywood Case Warning:</b> Negative variance estimate detected for: ",
                    paste(unique(neg_vars$lhs), collapse = ", "),
                    ". Interpret results with caution."
                ))
            }

            if (has_group && isTRUE(opts$autoIndirect)) {
                notes <- c(notes, paste0(
                    "Automatic mediation path labeling is disabled in multi-group mode to avoid ",
                    "unintended cross-group equality constraints. Use Custom Defined Parameters for group-specific indirect effects."
                ))
            }

            status_text <- if (converged) {
                paste0("<b>Minimum was achieved</b> (Iterations = ", n_iter, ")")
            } else {
                "<b>WARNING: Model did NOT converge!</b>"
            }

            se_desc <- if (identical(se_opt, "bootstrap")) {
                seed_txt <- if (!is.null(opts$bootSeed) && as.integer(opts$bootSeed) > 0L) {
                    paste0(", seed=", as.integer(opts$bootSeed))
                } else ""
                paste0("Bootstrap (B = ", opts$bootSamples, ", ", opts$bootCiType, " ", opts$ciLevel, "% CI", seed_txt, ")")
            } else if (identical(se_opt, "default")) {
                paste0("Automatic (", estimator, " default)")
            } else {
                se_opt
            }

            # --- 1. Notes for Model (AMOS Style Summary HTML) ---
            info_html <- paste0(
                "<table style='border-collapse:collapse; width:100%; font-size:12.5px;'>",
                "<tr><td style='padding:2px 8px 2px 0;'><b>Status:</b></td><td>", status_text, "</td>",
                "<td style='padding:2px 8px 2px 16px;'><b>Sample Size (N):</b></td><td>", n_obs,
                if (has_group) paste0(" (", n_groups, " groups)") else "", "</td></tr>",
                "<tr><td style='padding:2px 8px 2px 0;'><b>Estimator:</b></td><td>", estimator,
                if (treat_ordered) " [ordered]" else "",
                " (Missing: ", missing_opt, ")</td>",
                "<td style='padding:2px 8px 2px 16px;'><b>SE / CI:</b></td><td>", se_desc, "</td></tr>",
                "<tr><td style='padding:2px 8px 2px 0;'><b>Free Parameters:</b></td><td>", n_par, "</td>",
                "<td style='padding:2px 8px 2px 16px;'><b>Degrees of Freedom:</b></td><td>",
                if (!is.na(df_model)) as.integer(round(df_model)) else "NA", "</td></tr>",
                "</table>"
            )
            if (length(notes) > 0L) {
                info_html <- paste0(
                    info_html,
                    "<ul style='margin:6px 0 0 18px; padding:0; color:#92400E;'>",
                    paste0("<li>", notes, "</li>", collapse = ""),
                    "</ul>"
                )
            }
            if (length(warn_msgs) > 0L) {
                uniq_w <- unique(warn_msgs)
                info_html <- paste0(
                    info_html,
                    "<details style='margin-top:6px; font-size:12px; color:#6B7280;'>",
                    "<summary>lavaan messages (", length(uniq_w), ")</summary>",
                    "<ul style='margin:4px 0 0 18px;'>",
                    paste0("<li>", uniq_w, "</li>", collapse = ""),
                    "</ul></details>"
                )
            }

            self$results$modelInfo$setContent(private$.formatHtmlNotice(
                "Notes for Model (AMOS Summary)",
                info_html,
                tone = if (!converged || nrow(neg_vars) > 0L) "warn" else "ok"
            ))

            # --- 2. Model Fit Summary Table ---
            chisq_val <- private$.safeFitVal(fm, c("chisq.scaled", "chisq"))
            pval_val  <- private$.safeFitVal(fm, c("pvalue.scaled", "pvalue"))
            cmin_df   <- if (!is.na(chisq_val) && !is.na(df_model) && df_model > 0) chisq_val / df_model else NA_real_
            cfi_val   <- private$.safeFitVal(fm, c("cfi.robust", "cfi.scaled", "cfi"))
            tli_val   <- private$.safeFitVal(fm, c("tli.robust", "tli.scaled", "tli"))
            rmsea_val <- private$.safeFitVal(fm, c("rmsea.robust", "rmsea.scaled", "rmsea"))
            rmsea_lo  <- private$.safeFitVal(fm, c("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled", "rmsea.ci.lower"))
            rmsea_hi  <- private$.safeFitVal(fm, c("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled", "rmsea.ci.upper"))
            srmr_val  <- private$.safeFitVal(fm, c("srmr"))
            gfi_val   <- private$.safeFitVal(fm, c("gfi"))
            agfi_val  <- private$.safeFitVal(fm, c("agfi"))
            nfi_val   <- private$.safeFitVal(fm, c("nfi"))
            aic_val   <- private$.safeFitVal(fm, c("aic"))
            bic_val   <- private$.safeFitVal(fm, c("bic"))

            if (isTRUE(opts$showFit)) {
                self$results$fitTable$setRow(rowNo = 1, values = list(
                    chisq = chisq_val,
                    df = if (!is.na(df_model)) as.integer(round(df_model)) else NA_integer_,
                    pvalue = pval_val,
                    cmin_df = cmin_df,
                    cfi = cfi_val,
                    tli = tli_val,
                    rmsea = rmsea_val,
                    rmsea_ci_lower = rmsea_lo,
                    rmsea_ci_upper = rmsea_hi,
                    srmr = srmr_val,
                    gfi = gfi_val,
                    agfi = agfi_val,
                    nfi = nfi_val,
                    aic = aic_val,
                    bic = bic_val
                ))
                self$results$fitTable$setNote(
                    "fitGuide",
                    "Conventional good-fit benchmarks: χ²/df < 3.0, CFI/TLI ≥ .95, RMSEA ≤ .06, SRMR ≤ .08, GFI/AGFI ≥ .90."
                )
            }

            lav_group_labels <- tryCatch(lavaan::lavInspect(fit, "group.label"), error = function(e) character(0))
            if (length(lav_group_labels) > 0L) group_labels <- lav_group_labels
            resolve_grp <- function(g_idx) {
                if (!has_group || is.null(g_idx) || is.na(g_idx)) return("")
                if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
                paste0("Group ", g_idx)
            }

            # --- 3. Reliability & Discriminant Validity (α, CR, AVE, Fornell-Larcker, HTMT) ---
            rel_df <- NULL
            disc_df <- NULL
            if (isTRUE(opts$showReliability) || isTRUE(opts$showApa)) {
                rel_df <- tryCatch(
                    amos_compute_reliability(
                        fit = fit,
                        data = df_raw,
                        group_var = if (has_group) group_var else NULL,
                        group_labels = group_labels
                    ),
                    error = function(e) NULL
                )
                if (!is.null(rel_df) && nrow(rel_df) >= 2L) {
                    disc_df <- tryCatch(
                        amos_compute_discriminant(
                            fit = fit,
                            data = df_raw,
                            rel_df = rel_df,
                            group_var = if (has_group) group_var else NULL,
                            group_labels = group_labels
                        ),
                        error = function(e) NULL
                    )
                }
            }

            if (isTRUE(opts$showReliability)) {
                if (!is.null(rel_df) && nrow(rel_df) > 0L) {
                    for (i in seq_len(nrow(rel_df))) {
                        self$results$reliabilityTable$addRow(rowKey = i, values = as.list(rel_df[i, , drop = FALSE]))
                    }
                    self$results$reliabilityTable$setNote(
                        "relNote",
                        "CR (Raykov's ω) includes within-factor error covariances when present. Recommended thresholds: α ≥ .70, CR ≥ .70, AVE ≥ .50 (Fornell & Larcker, 1981; Hair et al., 2021)."
                    )
                } else {
                    self$results$reliabilityTable$setVisible(FALSE)
                }

                if (!is.null(disc_df) && nrow(disc_df) > 0L) {
                    for (i in seq_len(nrow(disc_df))) {
                        self$results$discriminantTable$addRow(rowKey = i, values = as.list(disc_df[i, , drop = FALSE]))
                    }
                    self$results$discriminantTable$setNote(
                        "discNote",
                        "Fornell-Larcker passes when |r| < √AVE for both factors. HTMT < .85 supports strict discriminant validity; < .90 is acceptable (Henseler et al., 2015)."
                    )
                } else {
                    self$results$discriminantTable$setVisible(FALSE)
                }
            }

            # --- 4. Parameter Estimates Tables ---
            rg <- pe_raw[pe_raw$op == "~", , drop = FALSE]
            if (isTRUE(opts$showEstimates)) {
                ld <- pe_raw[pe_raw$op == "=~", , drop = FALSE]
                if (nrow(ld) > 0L) {
                    for (i in seq_len(nrow(ld))) {
                        self$results$loadingsTable$addRow(rowKey = i, values = list(
                            group = resolve_grp(ld$group[i]),
                            latent = sub("^Mod_(.+)_x_(.+)$", "\\1 × \\2", ld$lhs[i]),
                            indicator = ld$rhs[i],
                            est = ld$est[i],
                            se = ld$se[i],
                            z = ld$z[i],
                            pvalue = ld$pvalue[i],
                            ci_lower = ld$ci.lower[i],
                            ci_upper = ld$ci.upper[i],
                            std_all = ld$std.all[i],
                            std_ci_lower = ld$std.ci.lower[i],
                            std_ci_upper = ld$std.ci.upper[i]
                        ))
                    }
                } else {
                    self$results$loadingsTable$setVisible(FALSE)
                }

                if (nrow(rg) > 0L) {
                    mod_int_names <- if (length(mod_prep$mod_specs) > 0L) {
                        vapply(mod_prep$mod_specs, function(s) s$int_name, character(1))
                    } else character(0)
                    rg_roles <- ifelse(
                        rg$rhs %in% ctrl_prep$ctrl_cols, "Control",
                        ifelse(rg$rhs %in% mod_int_names | grepl("^Mod_.+_x_.+$", rg$rhs), "Moderation", "Focal")
                    )
                    role_rank <- ifelse(rg_roles == "Focal", 1L, ifelse(rg_roles == "Moderation", 2L, 3L))
                    ord_idx <- order(rg$group, role_rank, seq_len(nrow(rg)))
                    rg_ord <- rg[ord_idx, , drop = FALSE]
                    roles_ord <- rg_roles[ord_idx]
                    for (i in seq_len(nrow(rg_ord))) {
                        self$results$regressionsTable$addRow(rowKey = i, values = list(
                            group = resolve_grp(rg_ord$group[i]),
                            from = amos_format_var_display(rg_ord$rhs[i], ctrl_prep$ctrl_display_map),
                            arrow = "→",
                            to = rg_ord$lhs[i],
                            role = roles_ord[i],
                            label = if (!is.null(rg_ord$label[i])) rg_ord$label[i] else "",
                            est = rg_ord$est[i],
                            se = rg_ord$se[i],
                            z = rg_ord$z[i],
                            pvalue = rg_ord$pvalue[i],
                            ci_lower = rg_ord$ci.lower[i],
                            ci_upper = rg_ord$ci.upper[i],
                            std_all = rg_ord$std.all[i],
                            std_ci_lower = rg_ord$std.ci.lower[i],
                            std_ci_upper = rg_ord$std.ci.upper[i]
                        ))
                    }
                    if (length(ctrl_prep$ctrl_orig) > 0L) {
                        self$results$regressionsTable$setNote(
                            "ctrlNote",
                            paste0(
                                "Controlled for: ", paste(ctrl_prep$ctrl_orig, collapse = ", "),
                                " (applied to: ", paste(ctrl_prep$ctrl_targets, collapse = ", "), "). ",
                                "Rows are ordered Focal → Moderation → Control."
                            )
                        )
                    }
                } else {
                    self$results$regressionsTable$setVisible(FALSE)
                }

                cv <- pe_raw[pe_raw$op == "~~" & pe_raw$lhs != pe_raw$rhs, , drop = FALSE]
                if (nrow(cv) > 0L) {
                    for (i in seq_len(nrow(cv))) {
                        self$results$covariancesTable$addRow(rowKey = i, values = list(
                            group = resolve_grp(cv$group[i]),
                            var1 = amos_format_var_display(cv$lhs[i], ctrl_prep$ctrl_display_map),
                            arrow = "↔",
                            var2 = amos_format_var_display(cv$rhs[i], ctrl_prep$ctrl_display_map),
                            est = cv$est[i],
                            se = cv$se[i],
                            z = cv$z[i],
                            pvalue = cv$pvalue[i],
                            std_all = cv$std.all[i]
                        ))
                    }
                } else {
                    self$results$covariancesTable$setVisible(FALSE)
                }

                vr <- pe_raw[pe_raw$op == "~~" & pe_raw$lhs == pe_raw$rhs, , drop = FALSE]
                lat_names <- unique(ld$lhs)
                endo_names <- unique(c(ld$rhs, rg$lhs))
                if (nrow(vr) > 0L) {
                    for (i in seq_len(nrow(vr))) {
                        vnm <- vr$lhs[i]
                        vtype <- if (vnm %in% lat_names) {
                            if (vnm %in% endo_names) "Disturbance (Latent Residual)" else "Exogenous Latent Variance"
                        } else {
                            if (vnm %in% endo_names) "Residual / Error Variance" else "Exogenous Observed Variance"
                        }
                        self$results$variancesTable$addRow(rowKey = i, values = list(
                            group = resolve_grp(vr$group[i]),
                            var = amos_format_var_display(vnm, ctrl_prep$ctrl_display_map),
                            type = vtype,
                            est = vr$est[i],
                            se = vr$se[i],
                            z = vr$z[i],
                            pvalue = vr$pvalue[i],
                            std_all = vr$std.all[i]
                        ))
                    }
                }
            }

            # --- 5. Squared Multiple Correlations (R^2) ---
            r2_raw <- tryCatch(lavaan::lavInspect(fit, "r2"), error = function(e) NULL)
            lat_set <- unique(pe_raw$lhs[pe_raw$op == "=~"])
            if (isTRUE(opts$showR2) && !is.null(r2_raw)) {
                row_k <- 0L
                if (is.list(r2_raw)) {
                    for (g_i in seq_along(r2_raw)) {
                        vec <- r2_raw[[g_i]]
                        g_lbl <- if (!is.null(names(r2_raw)[g_i])) names(r2_raw)[g_i] else resolve_grp(g_i)
                        for (nm in names(vec)) {
                            row_k <- row_k + 1L
                            self$results$r2Table$addRow(rowKey = row_k, values = list(
                                group = g_lbl,
                                var = nm,
                                kind = if (nm %in% lat_set) "Latent" else "Observed",
                                r2 = as.numeric(vec[[nm]])
                            ))
                        }
                    }
                } else if (is.numeric(r2_raw) && length(r2_raw) > 0L) {
                    for (nm in names(r2_raw)) {
                        row_k <- row_k + 1L
                        self$results$r2Table$addRow(rowKey = row_k, values = list(
                            group = "",
                            var = nm,
                            kind = if (nm %in% lat_set) "Latent" else "Observed",
                            r2 = as.numeric(r2_raw[[nm]])
                        ))
                    }
                }
            }

            # --- 6. Direct, Indirect & Total Effects (Mediation + Zhao et al. 2010) ---
            dp_rows <- pe_raw[pe_raw$op == ":=", , drop = FALSE]
            ind_summary_df <- NULL
            if (nrow(dp_rows) > 0L) {
                self$results$indirectTable$setVisible(TRUE)
                meta <- built$indirect_meta
                ci_used <- identical(se_opt, "bootstrap")
                ind_list <- list()

                for (i in seq_len(nrow(dp_rows))) {
                    lbl <- dp_rows$lhs[i]
                    m_idx <- match(lbl, meta$label)
                    eff_type <- if (!is.na(m_idx)) meta$effectType[m_idx] else "Defined"
                    path_desc <- if (!is.na(m_idx)) meta$pathDesc[m_idx] else dp_rows$rhs[i]

                    med_cls <- ""
                    pct_med <- NA_real_
                    if (identical(eff_type, "Specific Indirect") && grepl(" -> ", path_desc, fixed = TRUE)) {
                        node_seq <- strsplit(path_desc, " -> ", fixed = TRUE)[[1L]]
                        src <- node_seq[1L]
                        tgt <- node_seq[length(node_seq)]

                        dir_lbls <- meta$label[meta$effectType == "Direct" & meta$pathDesc == paste0(src, " -> ", tgt)]
                        tot_lbls <- meta$label[meta$effectType == "Total" & meta$pathDesc == paste0(src, " => ", tgt, " (total)")]

                        dir_row <- if (length(dir_lbls) > 0L) dp_rows[dp_rows$lhs == dir_lbls[1L], , drop = FALSE] else NULL
                        tot_row <- if (length(tot_lbls) > 0L) dp_rows[dp_rows$lhs == tot_lbls[1L], , drop = FALSE] else NULL

                        cls_res <- amos_classify_mediation(
                            direct_row = dir_row,
                            ind_row    = dp_rows[i, , drop = FALSE],
                            total_row  = tot_row,
                            ci_used    = ci_used
                        )
                        med_cls <- cls_res$med_class
                        pct_med <- cls_res$pct_mediated
                    }

                    row_vals <- list(
                        label = lbl,
                        effectType = eff_type,
                        pathDesc = path_desc,
                        est = dp_rows$est[i],
                        se = dp_rows$se[i],
                        z = dp_rows$z[i],
                        pvalue = dp_rows$pvalue[i],
                        ci_lower = dp_rows$ci.lower[i],
                        ci_upper = dp_rows$ci.upper[i],
                        std_all = dp_rows$std.all[i],
                        std_ci_lower = dp_rows$std.ci.lower[i],
                        std_ci_upper = dp_rows$std.ci.upper[i],
                        pct_mediated = pct_med,
                        med_class = med_cls
                    )
                    self$results$indirectTable$addRow(rowKey = i, values = row_vals)
                    ind_list[[i]] <- as.data.frame(row_vals, stringsAsFactors = FALSE)
                }
                ind_summary_df <- do.call(rbind, ind_list)

                if (ci_used) {
                    self$results$indirectTable$setNote(
                        "bootNote",
                        paste0("Confidence intervals computed via ", opts$bootSamples,
                               " bootstrap samples (", opts$bootCiType, "). ",
                               "Classification follows Zhao, Lynch, & Chen (2010) evaluated on bootstrap CIs excluding 0.")
                    )
                } else {
                    self$results$indirectTable$setNote(
                        "deltaNote",
                        "Delta-method SEs shown. For AMOS-style mediation testing, switch SE to Bootstrap under Estimation & Bootstrap."
                    )
                }
            } else if (isTRUE(opts$autoIndirect)) {
                self$results$indirectTable$setNote(
                    "noMed",
                    "No indirect paths (length ≥ 2) found in the structural model. Drag predictors across X → M → Y."
                )
            }

            # --- 7. Moderation Simple Slopes, Hayes IMM & Interaction Plot ---
            slopes_df <- NULL
            modmed_df <- NULL
            if (length(mod_prep$mod_specs) == 0L) {
                self$results$simpleSlopesTable$setVisible(FALSE)
                self$results$modMedTable$setVisible(FALSE)
                self$results$modPlot$setVisible(FALSE)
            } else {
                slopes_df <- amos_compute_simple_slopes(
                    fit          = fit,
                    data         = df,
                    mod_specs    = mod_prep$mod_specs,
                    ci_level     = opts$ciLevel,
                    group_var    = if (has_group) group_var else NULL,
                    group_labels = group_labels
                )
                if (isTRUE(opts$showSimpleSlopes)) {
                    if (nrow(slopes_df) > 0L) {
                        self$results$simpleSlopesTable$setVisible(TRUE)
                        for (i in seq_len(nrow(slopes_df))) {
                            self$results$simpleSlopesTable$addRow(rowKey = i, values = list(
                                group     = slopes_df$group[i],
                                path_label = slopes_df$path_label[i],
                                moderator = slopes_df$moderator[i],
                                level     = slopes_df$level[i],
                                w_val     = slopes_df$w_val[i],
                                slope     = slopes_df$slope[i],
                                se        = slopes_df$se[i],
                                z         = slopes_df$z[i],
                                pvalue    = slopes_df$pvalue[i],
                                ci_lower  = slopes_df$ci_lower[i],
                                ci_upper  = slopes_df$ci_upper[i],
                                verdict   = slopes_df$verdict[i]
                            ))
                        }
                        # Interaction test note
                        uniq_u <- !duplicated(paste(slopes_df$group, slopes_df$mod_index, sep = "|||"))
                        iu <- slopes_df[uniq_u, , drop = FALSE]
                        int_txts <- vapply(seq_len(nrow(iu)), function(k) {
                            ptxt <- if (is.na(iu$int_p[k])) "p = NA" else if (iu$int_p[k] < 0.001) "p < .001" else sprintf("p = %.3f", iu$int_p[k])
                            sprintf("%s by %s: B = %.3f (z = %.2f, %s)", iu$path_label[k], iu$moderator[k], iu$int_est[k], iu$int_z[k], ptxt)
                        }, character(1))
                        self$results$simpleSlopesTable$setNote(
                            "intNote",
                            paste0("Interaction test(s) — ", paste(int_txts, collapse = " | "), ". Delta-method SEs.")
                        )
                    } else {
                        self$results$simpleSlopesTable$setVisible(FALSE)
                    }

                    modmed_df <- amos_compute_modmed(
                        fit          = fit,
                        mod_specs    = mod_prep$mod_specs,
                        edges_df     = built$edges,
                        ci_level     = opts$ciLevel,
                        group_labels = group_labels,
                        control_vars = ctrl_prep$ctrl_cols
                    )
                    if (nrow(modmed_df) > 0L) {
                        self$results$modMedTable$setVisible(TRUE)
                        for (i in seq_len(nrow(modmed_df))) {
                            self$results$modMedTable$addRow(rowKey = i, values = as.list(modmed_df[i, , drop = FALSE]))
                        }
                        self$results$modMedTable$setNote(
                            "immNote",
                            "Index of Moderated Mediation (Hayes, 2015) via bivariate Delta-method SE. Significant IMM indicates the indirect effect depends on the moderator."
                        )
                    } else {
                        self$results$modMedTable$setVisible(FALSE)
                    }
                }

                if (isTRUE(opts$showModPlot) && !is.null(slopes_df) && nrow(slopes_df) > 0L) {
                    self$results$modPlot$setVisible(TRUE)
                    sel_m <- max(1L, min(as.integer(opts$modPlotIndex), length(mod_prep$mod_specs)))
                    sel_g <- max(1L, min(as.integer(opts$diagramGroup), n_groups))
                    g_lbl_plot <- if (has_group) resolve_grp(sel_g) else ""
                    sub_sl <- slopes_df[slopes_df$mod_index == sel_m & slopes_df$group == g_lbl_plot, , drop = FALSE]
                    if (nrow(sub_sl) == 0L) sub_sl <- slopes_df[slopes_df$mod_index == sel_m, , drop = FALSE]

                    sp_sel <- mod_prep$mod_specs[[sel_m]]
                    cov_lv_plot <- tryCatch(lavaan::lavInspect(fit, "cov.lv"), error = function(e) NULL)
                    cmat_p <- if (is.list(cov_lv_plot)) {
                        if (sel_g <= length(cov_lv_plot)) cov_lv_plot[[sel_g]] else NULL
                    } else cov_lv_plot

                    sd_x_plot <- if (isTRUE(sp_sel$x_is_lat) && is.matrix(cmat_p) && (sp_sel$x %in% rownames(cmat_p))) {
                        sqrt(max(0, as.numeric(cmat_p[sp_sel$x, sp_sel$x])))
                    } else if (is.finite(sp_sel$x_comp_sd) && sp_sel$x_comp_sd > 0) {
                        sp_sel$x_comp_sd
                    } else {
                        1.0
                    }

                    bw_rows <- rg[rg$lhs == sp_sel$y & rg$rhs == sp_sel$w & rg$group == sel_g, , drop = FALSE]
                    b_w_val <- if (nrow(bw_rows) > 0L && !is.na(bw_rows$est[1L])) as.numeric(bw_rows$est[1L]) else 0.0

                    self$results$modPlot$setState(list(
                        x           = sp_sel$x,
                        y           = sp_sel$y,
                        w           = sp_sel$w,
                        group_label = g_lbl_plot,
                        b_w         = b_w_val,
                        int_est     = sub_sl$int_est[1L],
                        int_z       = sub_sl$int_z[1L],
                        int_p       = sub_sl$int_p[1L],
                        sd_x        = sd_x_plot,
                        slopes_df   = sub_sl
                    ))
                } else {
                    self$results$modPlot$setVisible(FALSE)
                }
            }

            # --- 8. Multi-Group Measurement & Structural Invariance ---
            if (isTRUE(opts$runInvariance)) {
                if (!has_group) {
                    self$results$invarianceTable$setNote(
                        "needGroup",
                        "Select a Grouping Variable in the left panel to run Multi-Group Measurement & Structural Invariance."
                    )
                } else {
                    private$.checkpoint()
                    inv_df <- amos_run_invariance(
                        syntax          = built$syntax,
                        data            = df,
                        group_var       = group_var,
                        estimator       = estimator,
                        missing         = missing_opt,
                        std_lv          = isTRUE(opts$stdLv),
                        has_regressions = nrow(built$edges) > 0L,
                        ordered_arg     = treat_ordered
                    )
                    for (i in seq_len(nrow(inv_df))) {
                        self$results$invarianceTable$addRow(rowKey = i, values = as.list(inv_df[i, , drop = FALSE]))
                    }
                    self$results$invarianceTable$setNote(
                        "invRef",
                        "Practical invariance criteria (Chen, 2007): ΔCFI ≥ -0.010 and ΔRMSEA ≤ +0.015 indicate invariance. Level 5 constrains structural regressions when present."
                    )
                }
            }

            # --- 9. Normality & Mardia Multivariate Test (original observed indicators only) ---
            if (isTRUE(opts$showNormality)) {
                private$.checkpoint()
                norm_res <- amos_compute_normality(df_raw, orig_obs_present)
                if (nrow(norm_res$univariate) > 0L) {
                    for (i in seq_len(nrow(norm_res$univariate))) {
                        self$results$normalityTable$addRow(rowKey = i, values = as.list(norm_res$univariate[i, , drop = FALSE]))
                    }
                }
                if (nrow(norm_res$mardia) > 0L) {
                    for (i in seq_len(nrow(norm_res$mardia))) {
                        self$results$mardiaTable$addRow(rowKey = i, values = as.list(norm_res$mardia[i, , drop = FALSE]))
                    }
                    self$results$mardiaTable$setNote(
                        "mardiaNote",
                        "Bentler (2005) recommends considering MLR/MLM or Bootstrap when multivariate kurtosis |c.r.| > 5.0."
                    )
                }
            }

            # --- 10. Mahalanobis d^2 Multivariate Outliers (original observed indicators only) ---
            if (isTRUE(opts$showOutliers)) {
                out_df <- amos_compute_mahalanobis(df_raw, orig_obs_present, top_n = 15L)
                if (nrow(out_df) > 0L) {
                    for (i in seq_len(nrow(out_df))) {
                        self$results$outliersTable$addRow(rowKey = i, values = as.list(out_df[i, , drop = FALSE]))
                    }
                    self$results$outliersTable$setNote(
                        "mahalNote",
                        "Computed on complete cases (original indicators). p₁ is the chi-square tail probability; p₂ is the AMOS order-statistic probability."
                    )
                }
            }

            # --- 11. Correlation & Standardized Residuals (Local Misfit) ---
            if (isTRUE(opts$showResiduals)) {
                res_df <- amos_extract_residuals(
                    fit = fit,
                    threshold = opts$residThreshold,
                    max_rows = 30L,
                    group_labels = group_labels
                )
                if (nrow(res_df) > 0L) {
                    for (i in seq_len(nrow(res_df))) {
                        self$results$residualsTable$addRow(rowKey = i, values = as.list(res_df[i, , drop = FALSE]))
                    }
                } else {
                    self$results$residualsTable$setNote(
                        "noResid",
                        paste0("No local misfit pairs exceeded |cor. residual| ≥ ", opts$residThreshold, " or |std. residual| ≥ 2.58.")
                    )
                }
            }

            # --- 12. Modification Indices (MI) ---
            if (isTRUE(opts$showModIndices)) {
                mi_df <- tryCatch(
                    lavaan::modificationIndices(fit, sort. = TRUE, minimum.value = opts$miThreshold),
                    error = function(e) NULL
                )
                if (!is.null(mi_df) && nrow(mi_df) > 0L) {
                    max_mi_rows <- min(nrow(mi_df), 50L)
                    for (i in seq_len(max_mi_rows)) {
                        g_val <- if ("group" %in% names(mi_df)) resolve_grp(mi_df$group[i]) else ""
                        self$results$miTable$addRow(rowKey = i, values = list(
                            group = g_val,
                            lhs = mi_df$lhs[i],
                            op = mi_df$op[i],
                            rhs = mi_df$rhs[i],
                            mi = mi_df$mi[i],
                            epc = mi_df$epc[i],
                            sepc_all = if ("sepc.all" %in% names(mi_df)) mi_df$sepc.all[i] else NA_real_
                        ))
                    }
                } else {
                    self$results$miTable$setNote(
                        "noMI",
                        paste0("No modification indices exceeded the threshold (MI ≥ ", opts$miThreshold, ").")
                    )
                }
            }

            # --- 13. APA 7th Style Copy-Ready Summary ---
            if (isTRUE(opts$showApa)) {
                apa_html <- amos_generate_apa(
                    fit_vals = list(
                        chisq = chisq_val, df = df_model, pvalue = pval_val,
                        cmin_df = cmin_df, cfi = cfi_val, tli = tli_val,
                        rmsea = rmsea_val, rmsea_lo = rmsea_lo, rmsea_hi = rmsea_hi,
                        srmr = srmr_val
                    ),
                    n_obs = n_obs,
                    n_groups = n_groups,
                    estimator = estimator,
                    missing_opt = missing_opt,
                    se_desc = se_desc,
                    rel_df = rel_df,
                    disc_df = disc_df,
                    reg_df = rg,
                    ind_df = ind_summary_df,
                    slopes_df = slopes_df,
                    control_vars_desc = ctrl_prep$ctrl_orig,
                    control_cols = ctrl_prep$ctrl_cols,
                    control_targets = ctrl_prep$ctrl_targets
                )
                self$results$apaSummary$setContent(apa_html)
            }

            # --- 14. Prepare State for AMOS Path Diagram ---
            if (isTRUE(opts$showDiagram)) {
                sel_g <- max(1L, min(as.integer(opts$diagramGroup), n_groups))
                pe_plot <- pe_raw[pe_raw$group == sel_g, c("lhs", "op", "rhs", "est", "pvalue", "std.all"), drop = FALSE]
                r2_plot <- if (is.list(r2_raw) && sel_g <= length(r2_raw)) {
                    r2_raw[[sel_g]]
                } else if (is.numeric(r2_raw)) {
                    r2_raw
                } else {
                    NULL
                }

                fmt_f <- function(x) if (is.null(x) || is.na(x)) "NA" else sprintf("%.3f", x)
                fit_badge <- paste0(
                    "χ²(", if (!is.na(df_model)) as.integer(round(df_model)) else "NA", ") = ",
                    if (!is.na(chisq_val)) sprintf("%.2f", chisq_val) else "NA",
                    "  |  χ²/df = ", if (!is.na(cmin_df)) sprintf("%.2f", cmin_df) else "NA",
                    "  |  CFI = ", fmt_f(cfi_val),
                    "  |  TLI = ", fmt_f(tli_val),
                    "  |  RMSEA = ", fmt_f(rmsea_val),
                    "  |  SRMR = ", fmt_f(srmr_val)
                )

                diagram_state <- list(
                    pe             = pe_plot,
                    r2             = r2_plot,
                    fit_badge      = fit_badge,
                    group_label    = if (has_group) resolve_grp(sel_g) else "",
                    control_cols   = ctrl_prep$ctrl_cols,
                    control_orig   = ctrl_prep$ctrl_orig,
                    control_labels = ctrl_prep$ctrl_display_map,
                    opts           = list(
                        estimates    = opts$diagramEstimates,
                        layout       = opts$diagramLayout,
                        theme        = opts$diagramTheme,
                        showErrors   = isTRUE(opts$diagramShowErrors),
                        showR2       = isTRUE(opts$diagramShowR2),
                        showSig      = isTRUE(opts$diagramShowSig),
                        dashNonSig   = isTRUE(opts$diagramDashNonSig),
                        showControls = isTRUE(opts$diagramShowControls)
                    )
                )
                self$results$diagram$setState(diagram_state)
            }
        },

        .plotDiagram = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)
            amos_render_diagram(state)
            TRUE
        },

        .plotModeration = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state)) return(FALSE)
            amos_render_moderation_plot(state)
            TRUE
        }
    )
)
