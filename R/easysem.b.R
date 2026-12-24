# ==============================================================================
# easySEM: Main jamovi Analysis Implementation (R6 Class) — v1.6.0
# ==============================================================================

easysemClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "easysemClass",
    inherit = easysemBase,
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
            if ((is.null(self$options$mediations) || length(self$options$mediations) == 0L) &&
                (is.null(self$options$definedParams) || length(self$options$definedParams) == 0L)) {
                self$results$indirectTable$setVisible(FALSE)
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

        .resolveEstimatorMissing = function(opts) {
            estimator <- opts$estimator
            missing_opt <- opts$missing
            ml_family <- c("ML", "MLR", "MLM", "MLMVS", "MLMV", "MLF")
            notes <- character(0)
            if (isTRUE(opts$treatOrdered) && estimator %in% ml_family) {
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
            list(estimator = estimator, missing_opt = missing_opt, ml_family = ml_family, notes = notes)
        },

        .preparePipeline = function(df_raw, opts, merged_paths, merged_covs, has_group, group_var, n_groups, group_labels = character(0), effective_missing = "listwise", obs_vars_opt = character(0)) {
            notes <- character(0)

            # 0. Internal variable aliasing for names with spaces, hyphens, or symbols (Fix #11)
            aliased <- amos_alias_model_inputs(
                df_raw        = df_raw,
                factors       = opts$factors,
                paths         = merged_paths,
                covariances   = merged_covs,
                mediations    = opts$mediations,
                moderations   = opts$moderations,
                control_vars  = opts$controlVars,
                group_var     = if (has_group) group_var else "",
                custom_syntax = opts$customSyntax,
                obs_vars      = obs_vars_opt
            )
            df_aliased         <- aliased$df
            factors_work       <- aliased$factors
            paths_work         <- aliased$paths
            covs_work          <- aliased$covariances
            meds_work          <- aliased$mediations
            mods_work          <- aliased$moderations
            ctrl_work          <- aliased$control_vars
            group_var_work     <- aliased$group_var
            obs_vars_work      <- aliased$obs_vars
            custom_syntax_work <- aliased$custom_syntax
            alias_map          <- aliased$alias_map
            if (isTRUE(alias_map$has_aliases)) {
                notes <- c(notes, "Variable names containing spaces, hyphens, or special symbols were internally aliased for lavaan compatibility (all tables, summaries, and diagrams display original names).")
            }

            # 1. One-Step Mediation Preparation (X -> M -> Y, parallel M1 ~~ M2, binary X coding)
            med_prep <- amos_prepare_mediation(
                data            = df_aliased,
                factors         = factors_work,
                paths           = paths_work,
                covariances     = covs_work,
                mediations      = meds_work,
                include_direct  = isTRUE(opts$medDirect),
                covary_parallel = isTRUE(opts$autoParallelCov),
                treat_ordered   = isTRUE(opts$treatOrdered),
                orig_name_map   = alias_map$alias_to_orig
            )
            if (length(med_prep$notes) > 0L) {
                notes <- c(notes, med_prep$notes)
            }

            # 1.5 Compute exact analysis-sample mask before moderation centering (Fix #3)
            lat_labels_work <- character(0)
            ind_vars_work <- character(0)
            if (length(factors_work) > 0L) {
                for (fw in factors_work) {
                    flbl <- trimws(as.character(if (is.null(fw$label)) "" else fw$label))
                    fvs <- if (is.null(fw$vars)) character(0) else trimws(as.character(unlist(fw$vars, use.names = FALSE)))
                    fvs <- fvs[!is.na(fvs) & nzchar(fvs)]
                    if (nzchar(flbl) && length(fvs) > 0L) {
                        lat_labels_work <- c(lat_labels_work, flbl)
                        ind_vars_work <- c(ind_vars_work, fvs)
                    }
                }
            }
            path_vars_work <- if (length(med_prep$paths) > 0L) {
                unlist(lapply(med_prep$paths, function(p) c(p$from, p$to)), use.names = FALSE)
            } else character(0)
            cov_vars_work <- if (length(med_prep$covariances) > 0L) {
                unlist(lapply(med_prep$covariances, function(c0) c(c0$var1, c0$var2)), use.names = FALSE)
            } else character(0)
            mod_vars_work <- if (length(mods_work) > 0L) {
                unlist(lapply(mods_work, function(mo) c(mo$predictor, mo$outcome, mo$moderator)), use.names = FALSE)
            } else character(0)
            ctrl_vars_work <- if (is.null(ctrl_work)) character(0) else unlist(ctrl_work, use.names = FALSE)
            model_obs_cols <- unique(setdiff(
                trimws(as.character(c(ind_vars_work, obs_vars_work, path_vars_work, cov_vars_work, mod_vars_work, ctrl_vars_work, if (has_group) group_var_work else character(0)))),
                lat_labels_work
            ))
            model_obs_cols <- model_obs_cols[nzchar(model_obs_cols) & (model_obs_cols %in% names(med_prep$data))]

            sample_idx <- NULL
            if (identical(effective_missing, "listwise") && length(model_obs_cols) > 0L) {
                cc_mask <- stats::complete.cases(med_prep$data[, model_obs_cols, drop = FALSE])
                if (sum(cc_mask) >= 2L) sample_idx <- cc_mask
            } else if (has_group && nzchar(group_var_work) && (group_var_work %in% names(med_prep$data))) {
                non_na_g <- !is.na(med_prep$data[[group_var_work]])
                if (sum(non_na_g) >= 2L) sample_idx <- non_na_g
            }

            # 2. One-Step Zero-Jargon Moderation Preparation (Fixes #1, #3, #11)
            mod_prep <- amos_prepare_moderation(
                data          = med_prep$data,
                factors       = factors_work,
                paths         = med_prep$paths,
                moderations   = mods_work,
                mod_method    = opts$modMethod,
                center        = isTRUE(opts$modCentering),
                covariances   = med_prep$covariances,
                treat_ordered = isTRUE(opts$treatOrdered),
                sample_idx    = sample_idx,
                orig_name_map = alias_map$alias_to_orig
            )
            if (length(mod_prep$notes) > 0L) {
                notes <- c(notes, mod_prep$notes)
            }

            # Guard if same variable is used simultaneously for multi-group AND as moderator
            if (has_group && length(mod_prep$mod_ws) > 0L && (group_var_work %in% mod_prep$mod_ws)) {
                notes <- c(notes, paste0(
                    "Variable '", amos_format_var_display(group_var_work, alias_map$alias_to_orig),
                    "' is set as both Grouping Variable and Moderator. ",
                    "Remove it from Grouping Variable when testing it as a single-group moderator."
                ))
                has_group <- FALSE
                n_groups <- 1L
                group_labels <- character(0)
            }

            # Collect mediation & moderation variables so controls never overlap focal roles
            med_vars_used <- character(0)
            if (length(med_prep$med_specs) > 0L) {
                for (sp in med_prep$med_specs) {
                    med_vars_used <- c(med_vars_used, sp$x, sp$mediators, sp$y)
                }
            }
            exclude_ctrl_vars <- unique(c(mod_prep$mod_ws, med_vars_used))

            # 3. One-Click Control Variables Preparation (pass mod_prep$covariances to keep Fix #1 covariances!)
            ctrl_prep <- amos_prepare_controls(
                data           = mod_prep$data,
                factors        = mod_prep$factors,
                paths          = mod_prep$paths,
                covariances    = mod_prep$covariances,
                control_vars   = ctrl_work,
                control_target = opts$controlTarget,
                covary_exog    = isTRUE(opts$controlCovaryExog),
                group_var      = if (has_group) group_var_work else NULL,
                treat_ordered  = isTRUE(opts$treatOrdered),
                exclude_vars   = exclude_ctrl_vars,
                orig_name_map  = alias_map$alias_to_orig
            )
            if (length(ctrl_prep$notes) > 0L) {
                notes <- c(notes, ctrl_prep$notes)
            }

            # Exclude pure moderators W (unless explicitly named as a focal mediation predictor)
            # from automatic mediation path tracing and 2nd-stage IMM upstream scanning
            pure_mod_ws <- setdiff(mod_prep$mod_ws, med_prep$focal_predictors)

            all_display_map <- c(alias_map$alias_to_orig, ctrl_prep$ctrl_display_map, mod_prep$mod_display_map)

            # 4. Build lavaan syntax from prepared inputs
            built <- amos_build_model(
                factors         = mod_prep$factors,
                paths           = ctrl_prep$paths,
                covariances     = ctrl_prep$covariances,
                definedParams   = opts$definedParams,
                customSyntax    = custom_syntax_work,
                autoIndirect    = isTRUE(opts$autoIndirect),
                autoParallelCov = isTRUE(opts$autoParallelCov),
                n_groups        = n_groups,
                control_vars    = ctrl_prep$ctrl_cols,
                exclude_sources = pure_mod_ws,
                display_map     = all_display_map,
                autoExogCov     = TRUE,
                treat_ordered   = isTRUE(opts$treatOrdered),
                exog_cov_exclude = if (isTRUE(opts$controlCovaryExog)) character(0) else ctrl_prep$ctrl_cols
            )
            if (isTRUE(alias_map$has_aliases) && isTRUE(built$has_model)) {
                pairs_txt <- paste(
                    vapply(names(alias_map$alias_to_orig), function(ak) {
                        paste0(ak, " = '", alias_map$alias_to_orig[[ak]], "'")
                    }, character(1)),
                    collapse = ", "
                )
                built$syntax <- paste0("# Internal lavaan aliases: ", pairs_txt, "\n", built$syntax)
            }
            if (!is.null(built$auto_parallel_covs) && length(built$auto_parallel_covs) > 0L) {
                notes <- c(notes, paste0(
                    "Auto-added parallel mediator disturbance covariance(s): ",
                    paste(built$auto_parallel_covs, collapse = ", "),
                    " (Preacher & Hayes, 2008)."
                ))
            }
            if (length(built$auto_exog_covs) > 0L) {
                notes <- c(notes, paste0(
                    "Auto-added exogenous latent ↔ observed predictor covariance(s): ",
                    paste(built$auto_exog_covs, collapse = ", "),
                    ". Without them these correlations would be fixed to 0."
                ))
            }
            if (length(built$omitted_exog_covs) > 0L) {
                notes <- c(notes, paste0(
                    "<b>Caution (ordinal mode):</b> the model assumes zero correlation for ",
                    paste(built$omitted_exog_covs, collapse = ", "),
                    ". If these predictors are correlated, fit and path estimates may be biased."
                ))
            }

            list(
                df              = ctrl_prep$data,
                df_aliased      = df_aliased,
                med_prep        = med_prep,
                mod_prep        = mod_prep,
                ctrl_prep       = ctrl_prep,
                built           = built,
                all_display_map = all_display_map,
                alias_map       = alias_map,
                group_var_work  = group_var_work,
                pure_mod_ws     = pure_mod_ws,
                has_group       = has_group,
                n_groups        = n_groups,
                group_labels    = group_labels,
                notes           = unique(notes)
            )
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

            # Deterministic model_vars ordering matching jamovi/js/easysem.events.js:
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

            # Prepare base data frame & preserve groupVar as factor
            df_raw <- as.data.frame(data)
            if (has_group && group_var %in% names(df_raw)) {
                df_raw[[group_var]] <- as.factor(df_raw[[group_var]])
            }

            # Resolve effective estimator/missing up front so moderation centering matches analysis sample
            est_cfg <- private$.resolveEstimatorMissing(opts)
            estimator <- est_cfg$estimator
            missing_opt <- est_cfg$missing_opt

            # Manual run / pause gate while editing complex models (uses identical pipeline for syntax preview)
            if (isTRUE(opts$doNotRun)) {
                if (isTRUE(opts$showSyntax)) {
                    pipe_prev <- private$.preparePipeline(
                        df_raw            = df_raw,
                        opts              = opts,
                        merged_paths      = merged_paths,
                        merged_covs       = merged_covs,
                        has_group         = has_group,
                        group_var         = group_var,
                        n_groups          = n_groups,
                        group_labels      = group_labels,
                        effective_missing = missing_opt,
                        obs_vars_opt      = obs_vars_opt
                    )
                    self$results$syntaxOutput$setContent(
                        if (pipe_prev$built$has_model) pipe_prev$built$syntax else "# No model specified yet."
                    )
                }
                self$results$indirectTable$setVisible(FALSE)
                self$results$simpleSlopesTable$setVisible(FALSE)
                self$results$modMedTable$setVisible(FALSE)
                self$results$modPlot$setVisible(FALSE)
                self$results$modelInfo$setContent(private$.formatHtmlNotice(
                    "easySEM — Editing Paused (Auto-Run Deferred)",
                    paste0(
                        "<p style='margin:0;'>Estimation is paused while <b>Pause auto-run while editing model</b> is checked. ",
                        "Finish dragging latent indicators, structural paths, mediations, moderations, or control variables, then uncheck it to estimate the model.</p>"
                    ),
                    tone = "info"
                ))
                return()
            }

            # Execute unified preparation pipeline: aliasing -> mediation -> sample_idx -> moderation -> controls -> model builder
            pipe <- private$.preparePipeline(
                df_raw            = df_raw,
                opts              = opts,
                merged_paths      = merged_paths,
                merged_covs       = merged_covs,
                has_group         = has_group,
                group_var         = group_var,
                n_groups          = n_groups,
                group_labels      = group_labels,
                effective_missing = missing_opt,
                obs_vars_opt      = obs_vars_opt
            )
            df              <- pipe$df
            df_aliased      <- pipe$df_aliased
            med_prep        <- pipe$med_prep
            mod_prep        <- pipe$mod_prep
            ctrl_prep       <- pipe$ctrl_prep
            built           <- pipe$built
            all_display_map <- pipe$all_display_map
            alias_map       <- pipe$alias_map
            group_var_work  <- pipe$group_var_work
            pure_mod_ws     <- pipe$pure_mod_ws
            has_group       <- pipe$has_group
            n_groups        <- pipe$n_groups
            group_labels    <- pipe$group_labels
            notes           <- c(est_cfg$notes, pipe$notes)

            # Collect ORIGINAL unaliased observed variable names for Normality / Outliers tables
            raw_path_vars <- if (length(merged_paths) > 0L) {
                unlist(lapply(merged_paths, function(p) c(p$from, p$to)), use.names = FALSE)
            } else character(0)
            raw_cov_vars <- if (length(merged_covs) > 0L) {
                unlist(lapply(merged_covs, function(c0) c(c0$var1, c0$var2)), use.names = FALSE)
            } else character(0)
            raw_med_vars <- if (!is.null(opts$mediations) && length(opts$mediations) > 0L) {
                unlist(lapply(opts$mediations, function(sp) c(sp$predictor, sp$mediator, sp$outcome)), use.names = FALSE)
            } else character(0)
            raw_mod_vars <- if (!is.null(opts$moderations) && length(opts$moderations) > 0L) {
                unlist(lapply(opts$moderations, function(sp) c(sp$predictor, sp$outcome, sp$moderator)), use.names = FALSE)
            } else character(0)
            orig_obs_vars <- unique(setdiff(
                c(orig_indicators, obs_vars_opt, raw_path_vars, raw_cov_vars, raw_med_vars, raw_mod_vars),
                c(active_latents, if (has_group) group_var else character(0))
            ))

            if (isTRUE(opts$showSyntax)) {
                self$results$syntaxOutput$setContent(
                    if (built$has_model) built$syntax else "# No model specified yet."
                )
            }

            if (!built$has_model) {
                self$results$indirectTable$setVisible(FALSE)
                self$results$simpleSlopesTable$setVisible(FALSE)
                self$results$modMedTable$setVisible(FALSE)
                self$results$modPlot$setVisible(FALSE)
                self$results$modelInfo$setContent(private$.formatHtmlNotice(
                    "easySEM v1.6.0 — Quick Start",
                    paste0(
                        "<p style='margin:0;'>Build your model with zero-typing drag-and-drop on the left panel:</p>",
                        "<ul style='margin:6px 0 0 18px; padding:0;'>",
                        "<li><b>1. Structural Paths &amp; Auto-Mediation (X &rarr; Y)</b>: Just drag predictors into each outcome (just like <i>pathj</i>). easySEM automatically detects <b>all simple, parallel, and serial multiple mediations</b>, adds parallel mediator covariances (M<sub>i</sub> &harr; M<sub>j</sub>), and offers 1-click multi-core Bootstrap CIs!</li>",
                        "<li><b>2. One-Step Moderation (X &rarr; Y by W)</b>: Drag X, Y, and W into the vertical card — auto-centers on the analysis sample &amp; creates X&times;W + Bootstrap/Delta Simple Slopes + Hayes IMM &amp; Dual-Stage (Model 58)!</li>",
                        "<li><b>3. Quick Mediation Shortcut (Optional)</b>: Prefer filling in X, M(1+), Y explicitly? Use the optional shortcut panel — both methods share the same engine.</li>",
                        "<li><b>Control Variables (Covariates)</b>: Drag demographic/control variables once — auto-applies to endogenous variables &amp; dummy-codes categories.</li>",
                        "</ul>"
                    ),
                    tone = "info"
                ))
                return()
            }

            # Coerce non-numeric observed model columns safely (never touching groupVar).
            # In ordinal/WLSMV mode, leave endogenous observed indicators/outcomes as ordered factors
            # while still coercing exogenous observed predictors cleanly.
            treat_ordered <- isTRUE(opts$treatOrdered)
            obs_vars <- built$all_observed
            obs_present <- obs_vars[obs_vars %in% names(df)]
            orig_obs_present <- orig_obs_vars[orig_obs_vars %in% names(df_raw)]
            endo_obs_set <- unique(c(built$observed_indicators, built$edges$to))

            for (vn in obs_present) {
                if (has_group && identical(vn, group_var_work)) next
                if (is.numeric(df[[vn]])) next
                if (treat_ordered && (vn %in% endo_obs_set)) next

                vn_disp <- amos_format_var_display(vn, all_display_map)
                raw_col <- df[[vn]]
                if (is.ordered(raw_col)) {
                    df[[vn]] <- if (requireNamespace("jmvcore", quietly = TRUE)) {
                        jmvcore::toNumeric(raw_col)
                    } else {
                        suppressWarnings(as.numeric(raw_col))
                    }
                } else if (is.factor(raw_col) || is.character(raw_col) || is.logical(raw_col)) {
                    lvls <- if (is.factor(raw_col)) {
                        levels(droplevels(raw_col))
                    } else {
                        sort(unique(as.character(raw_col[!is.na(raw_col)])))
                    }
                    if (length(lvls) == 2L) {
                        df[[vn]] <- ifelse(is.na(raw_col), NA_real_, ifelse(as.character(raw_col) == lvls[2L], 1.0, 0.0))
                        notes <- c(notes, paste0(
                            "Binary observed variable '", vn_disp, "' auto-coded as 0 = ", lvls[1L], ", 1 = ", lvls[2L], "."
                        ))
                    } else if (length(lvls) > 2L) {
                        df[[vn]] <- as.numeric(factor(as.character(raw_col), levels = lvls))
                        notes <- c(notes, paste0(
                            "Observed variable '", vn_disp, "' has ", length(lvls),
                            " unordered categories (numeric level coding applied). For categorical covariates, drag '",
                            vn_disp, "' into Control Variables for automatic dummy coding."
                        ))
                    } else {
                        df[[vn]] <- suppressWarnings(as.numeric(raw_col))
                    }
                } else {
                    df[[vn]] <- if (requireNamespace("jmvcore", quietly = TRUE)) {
                        jmvcore::toNumeric(raw_col)
                    } else {
                        suppressWarnings(as.numeric(raw_col))
                    }
                }
            }

            se_opt <- opts$seType
            if (isTRUE(opts$medBootstrap) && !identical(se_opt, "bootstrap")) {
                se_opt <- "bootstrap"
                notes <- c(notes, paste0(
                    "Mediation bootstrap enabled (B = ", opts$bootSamples, ", ",
                    amos_format_boot_ci_label(opts$bootCiType), " ", opts$ciLevel, "% CI)."
                ))
            }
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

            par_cfg <- if (identical(se_opt, "bootstrap")) {
                amos_resolve_parallel(isTRUE(opts$bootParallel), opts$bootCores)
            } else {
                list(parallel = "no", ncpus = 1L, detected = 1L, max_cpu = 1L, auto = FALSE, note = NULL)
            }
            if (!is.null(par_cfg$note)) {
                notes <- c(notes, par_cfg$note)
            }
            seed_int <- if (!is.null(opts$bootSeed)) suppressWarnings(as.integer(opts$bootSeed)) else 0L
            if (length(seed_int) != 1L || is.na(seed_int)) seed_int <- 0L

            # When seType == "default", omit `se` so lavaan selects the estimator's native SE
            if (identical(se_opt, "bootstrap")) {
                lav_args$se <- "bootstrap"
                lav_args$bootstrap <- as.integer(opts$bootSamples)
                if (!identical(par_cfg$parallel, "no") && par_cfg$ncpus > 1L) {
                    lav_args$parallel <- par_cfg$parallel
                    lav_args$ncpus <- as.integer(par_cfg$ncpus)
                }
                if (seed_int > 0L) {
                    lav_args$iseed <- seed_int
                }
            } else if (!identical(se_opt, "default")) {
                lav_args$se <- se_opt
            }

            if (has_group) {
                lav_args$group <- group_var_work
                if (treat_ordered) {
                    eq_map <- switch(
                        opts$groupEqual,
                        loadings    = c("loadings"),
                        intercepts  = c("loadings", "thresholds", "intercepts"),
                        residuals   = c("loadings", "thresholds", "intercepts", "residuals"),
                        regressions = c("regressions"),
                        means       = c("loadings", "thresholds", "intercepts", "means"),
                        character(0)
                    )
                    if (identical(opts$groupEqual, "residuals")) {
                        lav_args$parameterization <- "theta"
                    }
                } else {
                    eq_map <- switch(
                        opts$groupEqual,
                        loadings    = c("loadings"),
                        intercepts  = c("loadings", "intercepts"),
                        residuals   = c("loadings", "intercepts", "residuals"),
                        regressions = c("regressions"),
                        means       = c("loadings", "intercepts", "means"),
                        character(0)
                    )
                }
                if (length(eq_map) > 0L) {
                    lav_args$group.equal <- eq_map
                }
            }

            cache_key <- list(
                syntax           = built$syntax,
                estimator        = estimator,
                missing          = missing_opt,
                std_lv           = isTRUE(opts$stdLv),
                ordered          = treat_ordered,
                parameterization = if (!is.null(lav_args$parameterization)) lav_args$parameterization else "default",
                se               = se_opt,
                bootstrap        = if (identical(se_opt, "bootstrap")) as.integer(opts$bootSamples) else 0L,
                iseed            = if (identical(se_opt, "bootstrap")) seed_int else 0L,
                parallel         = par_cfg$parallel,
                ncpus            = as.integer(par_cfg$ncpus),
                group            = if (has_group) group_var_work else "",
                group_equal      = if (has_group) opts$groupEqual else "none",
                df               = df
            )
            allow_cache <- !(identical(se_opt, "bootstrap") && (is.na(seed_int) || seed_int <= 0L))
            cached_hit <- if (allow_cache) amos_fit_cache_get(cache_key) else NULL

            par_used <- list(parallel = par_cfg$parallel, ncpus = as.integer(par_cfg$ncpus))
            fallback_note <- NULL
            warn_msgs <- character(0)
            fit_elapsed <- 0
            fit_cached <- FALSE

            if (!is.null(cached_hit)) {
                fit <- cached_hit$fit
                warn_msgs <- cached_hit$warn_msgs
                par_used <- cached_hit$par_used
                fit_elapsed <- cached_hit$elapsed
                fallback_note <- cached_hit$fallback_note
                fit_cached <- TRUE
                if (!is.null(fallback_note)) {
                    notes <- c(notes, fallback_note)
                }
            } else {
                if (identical(se_opt, "bootstrap")) {
                    private$.checkpoint()
                    if (identical(par_cfg$parallel, "no") && seed_int > 0L) {
                        set.seed(seed_int)
                    }
                }

                # Fit model via safe string-named do.call inside lavaan namespace (Fix #13)
                t0 <- proc.time()[["elapsed"]]
                err_msg <- NULL
                fit <- tryCatch({
                    withCallingHandlers(
                        amos_call_lavaan_sem(lav_args),
                        warning = function(w) {
                            warn_msgs <<- c(warn_msgs, conditionMessage(w))
                            invokeRestart("muffleWarning")
                        }
                    )
                }, error = function(e) {
                    err_msg <<- conditionMessage(e)
                    NULL
                })

                if (is.null(fit) && identical(se_opt, "bootstrap") && !identical(par_cfg$parallel, "no")) {
                    par_err_msg <- if (!is.null(err_msg)) err_msg else "unknown parallel error"
                    warn_msgs <- character(0)
                    err_msg <- NULL
                    lav_args_serial <- lav_args
                    lav_args_serial$parallel <- "no"
                    lav_args_serial$ncpus <- 1L
                    if (seed_int > 0L) {
                        set.seed(seed_int)
                    }
                    fit <- tryCatch({
                        withCallingHandlers(
                            amos_call_lavaan_sem(lav_args_serial),
                            warning = function(w) {
                                warn_msgs <<- c(warn_msgs, conditionMessage(w))
                                invokeRestart("muffleWarning")
                            }
                        )
                    }, error = function(e) {
                        err_msg <<- conditionMessage(e)
                        NULL
                    })
                    if (!is.null(fit)) {
                        par_used <- list(parallel = "no", ncpus = 1L)
                        fallback_note <- paste0(
                            "Parallel bootstrap (", par_cfg$parallel, ", ", par_cfg$ncpus,
                            " cores) fell back to single-core execution: ", par_err_msg
                        )
                        notes <- c(notes, fallback_note)
                    }
                }

                fit_elapsed <- max(0, proc.time()[["elapsed"]] - t0)

                if (is.null(fit)) {
                    self$results$modelInfo$setContent(private$.formatHtmlNotice(
                        "Model Estimation Error",
                        paste0(
                            "<p style='margin:0;'><code>lavaan</code> could not estimate the model:</p>",
                            "<pre style='margin:6px 0 0 0; white-space:pre-wrap; font-size:12px;'>",
                            if (!is.null(err_msg)) err_msg else "Unknown estimation error",
                            "</pre>"
                        ),
                        tone = "error"
                    ))
                    self$results$indirectTable$setVisible(FALSE)
                    self$results$simpleSlopesTable$setVisible(FALSE)
                    self$results$modMedTable$setVisible(FALSE)
                    self$results$modPlot$setVisible(FALSE)
                    return()
                }

                if (allow_cache) {
                    amos_fit_cache_set(cache_key, list(
                        fit           = fit,
                        warn_msgs     = warn_msgs,
                        par_used      = par_used,
                        elapsed       = fit_elapsed,
                        fallback_note = fallback_note
                    ))
                }
            }

            # --- Extract parameter estimates + standardized CIs safely ---
            converged <- isTRUE(lavaan::lavInspect(fit, "converged"))
            n_obs <- lavaan::lavInspect(fit, "ntotal")
            n_iter <- tryCatch(lavaan::lavInspect(fit, "iterations"), error = function(e) NA)
            n_par <- tryCatch(lavaan::lavInspect(fit, "npar"), error = function(e) NA)
            fm <- tryCatch(lavaan::fitMeasures(fit), error = function(e) numeric(0))
            df_model <- private$.safeFitVal(fm, c("df.scaled", "df"))
            is_saturated <- !is.na(df_model) && as.integer(round(df_model)) == 0L

            mod_int_names_all <- if (length(mod_prep$mod_specs) > 0L) {
                unique(vapply(mod_prep$mod_specs, function(s) s$int_name, character(1)))
            } else character(0)
            real_latents <- setdiff(names(built$latents), mod_int_names_all)
            has_latents <- length(real_latents) > 0L
            has_regressions <- nrow(built$edges) > 0L

            pe_raw <- lavaan::parameterEstimates(
                fit,
                standardized = TRUE,
                ci = TRUE,
                level = opts$ciLevel / 100,
                boot.ci.type = if (identical(se_opt, "bootstrap")) opts$bootCiType else "norm"
            )
            if (!("group" %in% names(pe_raw))) pe_raw$group <- 1L
            if (!("label" %in% names(pe_raw))) pe_raw$label <- ""

            # Safely merge standardizedSolution CIs by composite key (skip when unused)
            need_std_ci <- isTRUE(opts$showEstimates) || any(pe_raw$op == ":=")
            std_res <- if (need_std_ci) {
                amos_extract_std_solution(
                    fit          = fit,
                    level        = opts$ciLevel / 100,
                    se_opt       = se_opt,
                    boot_ci_type = opts$bootCiType
                )
            } else {
                list(
                    std_sol        = NULL,
                    method_label   = "",
                    lavaan_version = tryCatch(as.character(utils::packageVersion("lavaan")), error = function(e) "unknown"),
                    is_boot_std    = FALSE
                )
            }
            std_sol <- std_res$std_sol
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
                neg_disp <- unique(vapply(neg_vars$lhs, function(nm) amos_format_var_display(nm, all_display_map), character(1)))
                notes <- c(notes, paste0(
                    "<b>Heywood Case Warning:</b> Negative variance estimate detected for: ",
                    paste(neg_disp, collapse = ", "),
                    ". Interpret results with caution."
                ))
            }

            if (has_group && isTRUE(opts$autoIndirect)) {
                has_med_chains <- length(med_prep$med_specs) > 0L ||
                    length(amos_find_mediation_paths(built$edges, exclude_sources = unique(c(ctrl_prep$ctrl_cols, pure_mod_ws)))) > 0L
                if (has_med_chains) {
                    notes <- c(notes, paste0(
                        "Automatic mediation path labeling is disabled in multi-group mode to avoid ",
                        "unintended cross-group equality constraints. Use Custom Defined Parameters for group-specific indirect effects."
                    ))
                }
            }

            status_text <- if (converged) {
                paste0("<b>Minimum was achieved</b> (Iterations = ", n_iter, ")")
            } else {
                "<b>WARNING: Model did NOT converge!</b>"
            }

            boot_ci_lbl <- amos_format_boot_ci_label(opts$bootCiType)
            se_desc <- if (identical(se_opt, "bootstrap")) {
                seed_txt <- if (seed_int > 0L) paste0(", seed=", seed_int) else ""
                core_txt <- if (!identical(par_used$parallel, "no") && par_used$ncpus > 1L) {
                    paste0(", parallel: ", par_used$ncpus, " cores [", par_used$parallel, "]")
                } else {
                    ", 1 core"
                }
                time_txt <- if (fit_cached) {
                    ", cached"
                } else {
                    sprintf(", %.1fs", fit_elapsed)
                }
                paste0(
                    "Bootstrap (B = ", opts$bootSamples, ", ", boot_ci_lbl, " ", opts$ciLevel, "% CI",
                    seed_txt, core_txt, time_txt, "; Std. CI: ", std_res$method_label, ")"
                )
            } else if (identical(se_opt, "default")) {
                paste0("Automatic (", estimator, " default; lavaan ", std_res$lavaan_version, ")", if (fit_cached) " (cached)" else "")
            } else {
                paste0(se_opt, " (lavaan ", std_res$lavaan_version, ")", if (fit_cached) " (cached)" else "")
            }

            model_type_lbl <- if (!has_latents) {
                "Path Analysis (Observed Variables)"
            } else if (!has_regressions) {
                "Confirmatory Factor Analysis (CFA)"
            } else {
                "Structural Equation Model (SEM)"
            }

            disp_v <- function(nm) amos_format_var_display(nm, all_display_map)
            active_tags <- character(0)
            if (length(med_prep$med_specs) > 0L) {
                med_descs <- vapply(med_prep$med_specs, function(sp) {
                    m_txt <- paste(vapply(sp$mediators, disp_v, character(1)), collapse = "+")
                    paste0(disp_v(sp$x), " → ", m_txt, " → ", disp_v(sp$y))
                }, character(1))
                active_tags <- c(active_tags, paste0("<b>Mediations:</b> ", paste(med_descs, collapse = "; ")))
            }
            if (length(mod_prep$mod_specs) > 0L) {
                mod_descs <- vapply(mod_prep$mod_specs, function(sp) {
                    paste0(disp_v(sp$x), " × ", disp_v(sp$w), " → ", disp_v(sp$y))
                }, character(1))
                active_tags <- c(active_tags, paste0("<b>Moderations:</b> ", paste(mod_descs, collapse = "; ")))
            }
            if (length(ctrl_prep$ctrl_orig) > 0L) {
                active_tags <- c(active_tags, paste0("<b>Controls:</b> ", paste(vapply(ctrl_prep$ctrl_orig, disp_v, character(1)), collapse = ", ")))
            }

            # --- 1. Notes for Model (AMOS Style Summary HTML) ---
            info_html <- paste0(
                "<table style='border-collapse:collapse; width:100%; font-size:12.5px;'>",
                "<tr><td style='padding:2px 8px 2px 0;'><b>Status:</b></td><td>", status_text, "</td>",
                "<td style='padding:2px 8px 2px 16px;'><b>Sample Size (N):</b></td><td>", n_obs,
                if (has_group) paste0(" (", n_groups, " groups)") else "", "</td></tr>",
                "<tr><td style='padding:2px 8px 2px 0;'><b>Model Type:</b></td><td>", model_type_lbl, "</td>",
                "<td style='padding:2px 8px 2px 16px;'><b>SE / CI:</b></td><td>", se_desc, "</td></tr>",
                "<tr><td style='padding:2px 8px 2px 0;'><b>Estimator:</b></td><td>", estimator,
                if (treat_ordered) " [ordered]" else "",
                " (Missing: ", missing_opt, ")</td>",
                "<td style='padding:2px 8px 2px 16px;'><b>Parameters / df:</b></td><td>",
                n_par, " free  |  df = ",
                if (!is.na(df_model)) as.integer(round(df_model)) else "NA",
                if (is_saturated) " (saturated)" else "", "</td></tr>",
                "</table>"
            )
            if (length(active_tags) > 0L) {
                info_html <- paste0(
                    info_html,
                    "<div style='margin-top:5px; font-size:12px; color:#1E3A8A;'>",
                    paste(active_tags, collapse = " &nbsp;|&nbsp; "),
                    "</div>"
                )
            }
            if (length(notes) > 0L) {
                info_html <- paste0(
                    info_html,
                    "<ul style='margin:6px 0 0 18px; padding:0; color:#92400E;'>",
                    paste0("<li>", unique(notes), "</li>", collapse = ""),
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
                if (is_saturated) {
                    self$results$fitTable$setNote(
                        "fitGuide",
                        "Model is just-identified (saturated; df = 0). Global fit indices are not testable; interpret path estimates and R²."
                    )
                } else {
                    self$results$fitTable$setNote(
                        "fitGuide",
                        "Conventional good-fit benchmarks: χ²/df < 3.0, CFI/TLI ≥ .95, RMSEA ≤ .06, SRMR ≤ .08, GFI/AGFI ≥ .90."
                    )
                }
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
                        data = df_aliased,
                        group_var = if (has_group) group_var_work else NULL,
                        group_labels = group_labels
                    ),
                    error = function(e) NULL
                )
                if (!is.null(rel_df) && nrow(rel_df) >= 2L) {
                    disc_df <- tryCatch(
                        amos_compute_discriminant(
                            fit = fit,
                            data = df_aliased,
                            rel_df = rel_df,
                            group_var = if (has_group) group_var_work else NULL,
                            group_labels = group_labels
                        ),
                        error = function(e) NULL
                    )
                }
                if (!is.null(rel_df) && nrow(rel_df) > 0L) {
                    rel_df$latent <- vapply(rel_df$latent, disp_v, character(1))
                }
                if (!is.null(disc_df) && nrow(disc_df) > 0L) {
                    disc_df$factor1 <- vapply(disc_df$factor1, disp_v, character(1))
                    disc_df$factor2 <- vapply(disc_df$factor2, disp_v, character(1))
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
                            latent = disp_v(ld$lhs[i]),
                            indicator = disp_v(ld$rhs[i]),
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
                    if (identical(se_opt, "bootstrap") && nzchar(std_res$method_label)) {
                        self$results$loadingsTable$setNote(
                            "stdCiNote",
                            paste0("Std. CI method: ", std_res$method_label, ".")
                        )
                    }
                } else {
                    self$results$loadingsTable$setVisible(FALSE)
                }

                if (nrow(rg) > 0L) {
                    rg_roles <- ifelse(
                        rg$rhs %in% ctrl_prep$ctrl_cols, "Control",
                        ifelse(rg$rhs %in% mod_int_names_all | grepl("^Mod_(.+_x_.+|int_[0-9]+)$", rg$rhs), "Moderation", "Focal")
                    )
                    role_rank <- ifelse(rg_roles == "Focal", 1L, ifelse(rg_roles == "Moderation", 2L, 3L))
                    ord_idx <- order(rg$group, role_rank, seq_len(nrow(rg)))
                    rg_ord <- rg[ord_idx, , drop = FALSE]
                    roles_ord <- rg_roles[ord_idx]
                    for (i in seq_len(nrow(rg_ord))) {
                        self$results$regressionsTable$addRow(rowKey = i, values = list(
                            group = resolve_grp(rg_ord$group[i]),
                            from = disp_v(rg_ord$rhs[i]),
                            arrow = "→",
                            to = disp_v(rg_ord$lhs[i]),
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
                                "Controlled for: ", paste(vapply(ctrl_prep$ctrl_orig, disp_v, character(1)), collapse = ", "),
                                " (applied to: ", paste(vapply(ctrl_prep$ctrl_targets, disp_v, character(1)), collapse = ", "), "). ",
                                "Rows are ordered Focal → Moderation → Control."
                            )
                        )
                    }
                    if (length(mod_prep$mod_specs) > 0L) {
                        # Fix #8: Report product-of-SDs standardized interaction beta alongside lavaan std.all
                        std_int_df <- amos_compute_std_interaction(
                            fit          = fit,
                            data         = df,
                            mod_specs    = mod_prep$mod_specs,
                            display_map  = all_display_map,
                            group_var    = if (has_group) group_var_work else NULL,
                            group_labels = group_labels
                        )
                        if (nrow(std_int_df) > 0L) {
                            si_parts <- vapply(seq_len(nrow(std_int_df)), function(k) {
                                g_pref <- if (nzchar(std_int_df$group[k])) paste0("[", std_int_df$group[k], "] ") else ""
                                b_aw <- if (is.finite(std_int_df$beta_aw[k])) sprintf("%.3f", std_int_df$beta_aw[k]) else "NA"
                                s_al <- if (is.finite(std_int_df$std_all[k])) sprintf("%.3f", std_int_df$std_all[k]) else "NA"
                                paste0(g_pref, std_int_df$label[k], ": β_std = ", b_aw, " (lavaan std.all = ", s_al, ")")
                            }, character(1))
                            self$results$regressionsTable$setNote(
                                "modStdNote",
                                paste0(
                                    "Interaction β note: lavaan's std.all standardizes using SD(X×W)/SD(Y); ",
                                    "Aiken & West / Wen et al. product-of-SDs standardized interaction is β_std = B × SD(X) × SD(W) / SD(Y): ",
                                    paste(si_parts, collapse = "; "), "."
                                )
                            )
                        }
                        # Fix #10: Note centering state on lower-order slopes of moderated paths
                        if (!isTRUE(opts$modCentering)) {
                            self$results$regressionsTable$setNote(
                                "modCenterNote",
                                "Mean-centering is OFF: lower-order conditional slopes on moderated paths reflect effects evaluated at W = 0 (raw scale), not at Mean(W)."
                            )
                        } else {
                            self$results$regressionsTable$setNote(
                                "modCenterNote",
                                "Predictors/moderators are mean-centered on the analysis sample: lower-order conditional slopes on moderated paths reflect effects at Mean(W) (centered = 0)."
                            )
                        }
                    }
                    if (identical(se_opt, "bootstrap") && nzchar(std_res$method_label)) {
                        self$results$regressionsTable$setNote(
                            "stdCiNote",
                            paste0("Std. CI method: ", std_res$method_label, ".")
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
                            var1 = disp_v(cv$lhs[i]),
                            arrow = "↔",
                            var2 = disp_v(cv$rhs[i]),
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
                            var = disp_v(vnm),
                            type = vtype,
                            est = vr$est[i],
                            se = vr$se[i],
                            z = vr$z[i],
                            pvalue = vr$pvalue[i],
                            std_all = vr$std.all[i]
                        ))
                    }
                } else {
                    self$results$variancesTable$setVisible(FALSE)
                }
            }

            # --- 5. Squared Multiple Correlations (R^2) ---
            r2_raw <- tryCatch(lavaan::lavInspect(fit, "r2"), error = function(e) NULL)
            lat_set <- unique(pe_raw$lhs[pe_raw$op == "=~"])
            if (isTRUE(opts$showR2)) {
                row_k <- 0L
                if (!is.null(r2_raw)) {
                    if (is.list(r2_raw)) {
                        for (g_i in seq_along(r2_raw)) {
                            vec <- r2_raw[[g_i]]
                            g_lbl <- if (!is.null(names(r2_raw)[g_i])) names(r2_raw)[g_i] else resolve_grp(g_i)
                            for (nm in names(vec)) {
                                row_k <- row_k + 1L
                                self$results$r2Table$addRow(rowKey = row_k, values = list(
                                    group = g_lbl,
                                    var = disp_v(nm),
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
                                var = disp_v(nm),
                                kind = if (nm %in% lat_set) "Latent" else "Observed",
                                r2 = as.numeric(r2_raw[[nm]])
                            ))
                        }
                    }
                }
                if (row_k == 0L) {
                    self$results$r2Table$setVisible(FALSE)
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
                    if ((eff_type %in% c("Specific Indirect", "Total Indirect")) &&
                        !is.na(m_idx) &&
                        ("source" %in% names(meta)) && ("target" %in% names(meta)) &&
                        nzchar(meta$source[m_idx]) && nzchar(meta$target[m_idx])) {
                        src <- meta$source[m_idx]
                        tgt <- meta$target[m_idx]

                        dir_lbls <- meta$label[meta$effectType == "Direct" & meta$source == src & meta$target == tgt]
                        tot_lbls <- meta$label[meta$effectType == "Total" & meta$source == src & meta$target == tgt]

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
                    core_suffix <- if (!identical(par_used$parallel, "no") && par_used$ncpus > 1L) {
                        paste0(", ", par_used$ncpus, " cores")
                    } else ""
                    self$results$indirectTable$setNote(
                        "bootNote",
                        paste0("Confidence intervals computed via ", opts$bootSamples,
                               " bootstrap samples (", boot_ci_lbl, core_suffix, "). ",
                               "Classification follows Zhao, Lynch, & Chen (2010) evaluated on bootstrap CIs excluding 0. ",
                               "Std. CI method: ", std_res$method_label, ".")
                    )
                } else {
                    self$results$indirectTable$setNote(
                        "deltaNote",
                        "Delta-method SEs shown. For AMOS-style mediation testing, check 'Use Bootstrap CIs (Multi-Core)' under 1. Structural Paths & Auto-Mediation (or switch SE to Bootstrap under 6. Estimation & Bootstrap)."
                    )
                }
                # Fix #10: Clearly state which moderator level W conditional indirect effects reflect
                if (length(mod_prep$mod_specs) > 0L) {
                    mod_w_disp <- paste(unique(vapply(mod_prep$mod_specs, function(s) disp_v(s$w), character(1))), collapse = ", ")
                    if (!isTRUE(opts$modCentering)) {
                        self$results$indirectTable$setNote(
                            "modCenterNote",
                            paste0(
                                "Note: Mean-centering is OFF; conditional direct/indirect effects involving moderated path(s) are evaluated at W = 0 (raw scale of ",
                                mod_w_disp, "), NOT at Mean(W)."
                            )
                        )
                    } else {
                        self$results$indirectTable$setNote(
                            "modCenterNote",
                            paste0(
                                "Note: Predictors/moderators are mean-centered; main/indirect effects on moderated paths are evaluated at Mean(W) (centered ",
                                mod_w_disp, " = 0)."
                            )
                        )
                    }
                }
            } else {
                self$results$indirectTable$setVisible(FALSE)
            }

            # --- 7. Moderation Simple Slopes, Hayes IMM / Dual-Stage (Model 58) & Interaction Plot ---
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
                    group_var    = if (has_group) group_var_work else NULL,
                    group_labels = group_labels,
                    boot_ci_type = opts$bootCiType,
                    display_map  = all_display_map
                )
                slopes_se_method <- attr(slopes_df, "se_method")
                slopes_boot_n <- attr(slopes_df, "boot_n")
                if (isTRUE(opts$showSimpleSlopes)) {
                    if (nrow(slopes_df) > 0L) {
                        self$results$simpleSlopesTable$setVisible(TRUE)
                        for (i in seq_len(nrow(slopes_df))) {
                            self$results$simpleSlopesTable$addRow(rowKey = i, values = list(
                                group      = slopes_df$group[i],
                                path_label = slopes_df$path_label[i],
                                moderator  = slopes_df$moderator[i],
                                level      = slopes_df$level[i],
                                w_val      = slopes_df$w_val[i],
                                slope      = slopes_df$slope[i],
                                se         = slopes_df$se[i],
                                z          = slopes_df$z[i],
                                pvalue     = slopes_df$pvalue[i],
                                ci_lower   = slopes_df$ci_lower[i],
                                ci_upper   = slopes_df$ci_upper[i],
                                verdict    = slopes_df$verdict[i]
                            ))
                        }
                        # Interaction test note (Fix #6: reflects Bootstrap vs Delta-method draws; Fix #4: group-specific mean/SD)
                        uniq_u <- !duplicated(paste(slopes_df$group, slopes_df$mod_index, sep = "|||"))
                        iu <- slopes_df[uniq_u, , drop = FALSE]
                        int_txts <- vapply(seq_len(nrow(iu)), function(k) {
                            ptxt <- if (is.na(iu$int_p[k])) "p = NA" else if (iu$int_p[k] < 0.001) "p < .001" else sprintf("p = %.3f", iu$int_p[k])
                            sprintf("%s by %s: B = %.3f (z = %.2f, %s)", iu$path_label[k], iu$moderator[k], iu$int_est[k], iu$int_z[k], ptxt)
                        }, character(1))
                        se_tag_sl <- if (identical(slopes_se_method, "bootstrap")) {
                            paste0("Bootstrap SEs & ", boot_ci_lbl, " CIs (R = ", slopes_boot_n, " valid draws from fitted bootstrap)")
                        } else {
                            "Delta-method SEs"
                        }
                        mg_tag_sl <- if (has_group) {
                            " Each group's W is probed at that group's own analysis-sample mean and SD."
                        } else {
                            " W is probed at the analysis-sample mean and ±1 SD (or 0/1 levels for binary W)."
                        }
                        self$results$simpleSlopesTable$setNote(
                            "intNote",
                            paste0("Interaction test(s) — ", paste(int_txts, collapse = " | "), ". ", se_tag_sl, ".", mg_tag_sl)
                        )
                    } else {
                        self$results$simpleSlopesTable$setVisible(FALSE)
                    }

                    modmed_df <- amos_compute_modmed(
                        fit              = fit,
                        mod_specs        = mod_prep$mod_specs,
                        edges_df         = built$edges,
                        ci_level         = opts$ciLevel,
                        group_labels     = group_labels,
                        control_vars     = ctrl_prep$ctrl_cols,
                        exclude_upstream = pure_mod_ws,
                        data             = df,
                        group_var        = if (has_group) group_var_work else NULL,
                        boot_ci_type     = opts$bootCiType,
                        display_map      = all_display_map
                    )
                    mm_se_method <- attr(modmed_df, "se_method")
                    mm_boot_n <- attr(modmed_df, "boot_n")
                    mm_has_dual <- isTRUE(attr(modmed_df, "has_dual_stage"))
                    if (nrow(modmed_df) > 0L) {
                        self$results$modMedTable$setVisible(TRUE)
                        for (i in seq_len(nrow(modmed_df))) {
                            self$results$modMedTable$addRow(rowKey = i, values = as.list(modmed_df[i, , drop = FALSE]))
                        }
                        mm_se_txt <- if (identical(mm_se_method, "bootstrap")) {
                            paste0("Bootstrap SEs & ", boot_ci_lbl, " CIs (R = ", mm_boot_n, " valid draws)")
                        } else {
                            "Delta-method SEs"
                        }
                        mm_desc_txt <- if (mm_has_dual) {
                            "Dual-stage moderated mediation (same W on X→M and M→Y; PROCESS Model 58) is nonlinear in W, so conditional indirect effects at Low/Mean/High (or 0/1) W and the High−Low difference are reported instead of a single linear IMM. Single-stage paths report Hayes (2015) IMM."
                        } else {
                            "Index of Moderated Mediation (Hayes, 2015). Significant IMM indicates the indirect effect depends on the moderator."
                        }
                        self$results$modMedTable$setNote(
                            "immNote",
                            paste0(mm_desc_txt, " Inference via ", mm_se_txt, ".")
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

                    df_g_plot <- amos_get_group_fit_data(fit, df_aliased, sel_g, n_groups, if (has_group) group_var_work else NULL, g_lbl_plot)
                    sd_x_plot <- if (isTRUE(sp_sel$x_is_lat) && is.matrix(cmat_p) && (sp_sel$x %in% rownames(cmat_p))) {
                        sqrt(max(0, as.numeric(cmat_p[sp_sel$x, sp_sel$x])))
                    } else if (!is.null(df_g_plot) && (sp_sel$x %in% names(df_g_plot))) {
                        sx_p <- stats::sd(suppressWarnings(as.numeric(df_g_plot[[sp_sel$x]])), na.rm = TRUE)
                        if (is.finite(sx_p) && sx_p > 0) sx_p else if (is.finite(sp_sel$x_comp_sd) && sp_sel$x_comp_sd > 0) sp_sel$x_comp_sd else 1.0
                    } else if (is.finite(sp_sel$x_comp_sd) && sp_sel$x_comp_sd > 0) {
                        sp_sel$x_comp_sd
                    } else {
                        1.0
                    }

                    x_mean_plot <- if (!isTRUE(sp_sel$x_is_lat) && !is.null(df_g_plot) && (sp_sel$x %in% names(df_g_plot))) {
                        mu_x <- mean(suppressWarnings(as.numeric(df_g_plot[[sp_sel$x]])), na.rm = TRUE)
                        if (is.finite(mu_x)) mu_x else 0.0
                    } else {
                        0.0
                    }

                    bw_rows <- rg[rg$lhs == sp_sel$y & rg$rhs == sp_sel$w & rg$group == sel_g, , drop = FALSE]
                    b_w_val <- if (nrow(bw_rows) > 0L && !is.na(bw_rows$est[1L])) as.numeric(bw_rows$est[1L]) else 0.0

                    self$results$modPlot$setState(list(
                        x           = disp_v(sp_sel$x),
                        y           = disp_v(sp_sel$y),
                        w           = disp_v(sp_sel$w),
                        group_label = g_lbl_plot,
                        b_w         = b_w_val,
                        int_est     = sub_sl$int_est[1L],
                        int_z       = sub_sl$int_z[1L],
                        int_p       = sub_sl$int_p[1L],
                        sd_x        = sd_x_plot,
                        centered    = isTRUE(sp_sel$centered),
                        x_mean      = x_mean_plot,
                        se_method   = slopes_se_method,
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
                        group_var       = group_var_work,
                        estimator       = estimator,
                        missing         = missing_opt,
                        std_lv          = isTRUE(opts$stdLv),
                        has_regressions = has_regressions,
                        ordered_arg     = treat_ordered,
                        has_latents     = has_latents
                    )
                    for (i in seq_len(nrow(inv_df))) {
                        self$results$invarianceTable$addRow(rowKey = i, values = as.list(inv_df[i, , drop = FALSE]))
                    }
                    inv_note <- if (treat_ordered && !has_latents && has_regressions) {
                        "Ordinal path invariance (theta parameterization): Unconstrained → Equal Regressions → + Thresholds/Intercepts → + Residuals. Practical criteria (Chen, 2007): ΔCFI ≥ -0.010 and ΔRMSEA ≤ +0.015 (strictly requires Δdf > 0)."
                    } else if (treat_ordered) {
                        "Ordinal invariance (theta parameterization): Configural → Metric (Loadings) → Scalar (Loadings + Thresholds + Intercepts) → Strict (+ Residuals). Practical criteria (Chen, 2007): ΔCFI ≥ -0.010 and ΔRMSEA ≤ +0.015 (strictly requires Δdf > 0)."
                    } else if (!has_latents && has_regressions) {
                        "Observed path invariance sequence: Unconstrained → Equal Regressions → + Intercepts → + Residuals. Practical criteria (Chen, 2007): ΔCFI ≥ -0.010 and ΔRMSEA ≤ +0.015."
                    } else {
                        "Practical invariance criteria (Chen, 2007): ΔCFI ≥ -0.010 and ΔRMSEA ≤ +0.015 indicate invariance. Level 5 constrains structural regressions when present."
                    }
                    bin_items <- attr(inv_df, "binary_items")
                    if (length(bin_items) > 0L) {
                        inv_note <- paste0(
                            "Binary item(s) detected (", paste(vapply(bin_items, disp_v, character(1)), collapse = ", "),
                            "). With one threshold per item, loadings, thresholds, and residual variances cannot be tested separately, ",
                            "so they are constrained jointly. Practical criteria (Chen, 2007): ΔCFI ≥ -0.010 and ΔRMSEA ≤ +0.015."
                        )
                    }
                    inv_note <- paste0(inv_note, " CFI and RMSEA are the ", attr(inv_df, "fit_type"), " versions at every level.")
                    self$results$invarianceTable$setNote("invRef", inv_note)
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
                        row_r <- as.list(res_df[i, , drop = FALSE])
                        row_r$var1 <- disp_v(row_r$var1)
                        row_r$var2 <- disp_v(row_r$var2)
                        self$results$residualsTable$addRow(rowKey = i, values = row_r)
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
                            lhs = disp_v(mi_df$lhs[i]),
                            op = mi_df$op[i],
                            rhs = disp_v(mi_df$rhs[i]),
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
                    control_targets = ctrl_prep$ctrl_targets,
                    ci_level = opts$ciLevel,
                    modmed_df = modmed_df,
                    has_latents = has_latents,
                    has_regressions = has_regressions,
                    display_map = all_display_map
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
                fit_badge <- if (is_saturated) {
                    "Just-identified (saturated; df = 0)  |  Interpret path estimates & R²"
                } else {
                    paste0(
                        "χ²(", if (!is.na(df_model)) as.integer(round(df_model)) else "NA", ") = ",
                        if (!is.na(chisq_val)) sprintf("%.2f", chisq_val) else "NA",
                        "  |  χ²/df = ", if (!is.na(cmin_df)) sprintf("%.2f", cmin_df) else "NA",
                        "  |  CFI = ", fmt_f(cfi_val),
                        "  |  TLI = ", fmt_f(tli_val),
                        "  |  RMSEA = ", fmt_f(rmsea_val),
                        "  |  SRMR = ", fmt_f(srmr_val)
                    )
                }

                diagram_state <- list(
                    pe             = pe_plot,
                    r2             = r2_plot,
                    fit_badge      = fit_badge,
                    group_label    = if (has_group) resolve_grp(sel_g) else "",
                    control_cols   = ctrl_prep$ctrl_cols,
                    control_orig   = vapply(ctrl_prep$ctrl_orig, disp_v, character(1)),
                    control_labels = all_display_map,
                    var_labels     = all_display_map,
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
