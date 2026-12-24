# ==============================================================================
# AmosSEM: One-Click Control Variables (Covariates) Engine (v1.3.0)
# Pure R (zero extra dependencies beyond base R + stats::sd + optional jmvcore).
#
# Users simply drag covariates (continuous or categorical, including Unicode/CJK
# labels) into "Control Variables (Covariates)". Automatically handles:
#   - Auto dummy coding (k - 1 reference-coded 0/1 columns) for factors/text
#   - ASCII-safe, collision-free column names for Unicode/Chinese names & levels
#   - Auto regression injection into either:
#       * "all_endo": all endogenous variables (mediators & outcomes)
#       * "outcomes_only": final outcome variables only (terminal Y)
#   - Auto covariances between controls and exogenous latent factors (when
#     enabled and not in ordinal/WLSMV mode), keeping fixed.x = TRUE intact
#   - Graceful guards (skip pure CFA, groupVar, indicators, endogenous, zero-SD,
#     and >10-level ID-like strings with clear user notes)
# ==============================================================================

#' Format a variable name for display in tables, APA summary, and path diagram
#'
#' @param nm Character scalar raw variable / synthetic column name
#' @param display_map Named list mapping synthetic column/term -> display label
#' @return Character scalar formatted display label
amos_format_var_display <- function(nm, display_map = list()) {
    s <- as.character(nm)
    if (!length(s)) return("")
    s <- s[1L]
    if (!is.null(display_map) && length(display_map) > 0L && (s %in% names(display_map))) {
        return(as.character(display_map[[s]]))
    }
    if (grepl("^Mod_(.+)_x_(.+)$", s)) {
        return(sub("^Mod_(.+)_x_(.+)$", "\\1 × \\2", s))
    }
    s
}

#' Sanitize an identifier fragment to ASCII alphanumerics + underscores
amos_ascii_slug <- function(x) {
    s <- gsub("[^A-Za-z0-9]+", "_", trimws(as.character(x)))
    s <- gsub("^_+|_+$", "", s)
    s
}

#' Prepare data, augmented regression paths, exogenous latent covariances,
#' and control variable metadata from user-selected Control Variables.
#'
#' @param data data.frame
#' @param factors List of factor definitions: list(list(label="F1", vars=c(...)), ...)
#' @param paths List of structural paths: list(list(from="X", to="Y", label=""), ...)
#' @param covariances List of covariances: list(list(var1="a", var2="b"), ...)
#' @param control_vars Character vector (or list) of control variable column names
#' @param control_target Character: "all_endo" or "outcomes_only"
#' @param covary_exog Logical: allow controls to covary with exogenous latent factors
#' @param group_var Optional grouping variable name (excluded from controls)
#' @param treat_ordered Logical: ordinal/WLSMV mode flag
#' @param exclude_vars Optional character vector of variables used in mediation/moderation to skip
#' @param orig_name_map Named list mapping internal aliases back to original display names
#' @return List(data, paths, covariances, ctrl_cols, ctrl_orig, ctrl_targets, ctrl_display_map, notes)
amos_prepare_controls <- function(
    data,
    factors = list(),
    paths = list(),
    covariances = list(),
    control_vars = character(0),
    control_target = "all_endo",
    covary_exog = TRUE,
    group_var = NULL,
    treat_ordered = FALSE,
    exclude_vars = character(0),
    orig_name_map = list()
) {
    df <- as.data.frame(data)
    paths_aug <- if (is.null(paths)) list() else paths
    covs_aug <- if (is.null(covariances)) list() else covariances
    ctrl_cols <- character(0)
    ctrl_orig <- character(0)
    ctrl_targets <- character(0)
    ctrl_display_map <- list()
    notes <- character(0)
    disp_nm <- function(x) {
        s <- as.character(x)[1L]
        if (!is.null(orig_name_map) && length(orig_name_map) > 0L && !is.na(s) && (s %in% names(orig_name_map))) {
            return(as.character(orig_name_map[[s]]))
        }
        s
    }

    cv_vec <- if (is.null(control_vars)) character(0) else unlist(control_vars, use.names = FALSE)
    cv_vec <- unique(trimws(as.character(cv_vec)))
    cv_vec <- cv_vec[!is.na(cv_vec) & nzchar(cv_vec)]

    if (length(cv_vec) == 0L) {
        return(list(
            data = df,
            paths = paths_aug,
            covariances = covs_aug,
            ctrl_cols = ctrl_cols,
            ctrl_orig = ctrl_orig,
            ctrl_targets = ctrl_targets,
            ctrl_display_map = ctrl_display_map,
            notes = notes
        ))
    }

    # Build factor, indicator, and second-order child maps
    latent_names <- character(0)
    indicator_set <- character(0)
    factor_rhs_map <- list()
    if (!is.null(factors) && length(factors) > 0L) {
        for (f in factors) {
            lbl <- trimws(as.character(if (is.null(f$label)) "" else f$label))
            vs <- if (is.null(f$vars)) character(0) else trimws(as.character(unlist(f$vars, use.names = FALSE)))
            vs <- vs[!is.na(vs) & nzchar(vs)]
            if (nzchar(lbl) && length(vs) > 0L) {
                latent_names <- c(latent_names, lbl)
                factor_rhs_map[[lbl]] <- unique(vs)
                indicator_set <- c(indicator_set, vs)
            }
        }
    }
    latent_names <- unique(latent_names)
    indicator_set <- unique(setdiff(indicator_set, latent_names))

    second_order_children <- character(0)
    for (lnm in latent_names) {
        rhs_vs <- factor_rhs_map[[lnm]]
        child_lats <- intersect(rhs_vs, latent_names)
        if (length(child_lats) > 0L) {
            second_order_children <- c(second_order_children, child_lats)
        }
    }
    second_order_children <- unique(second_order_children)

    # Extract non-empty (from, to) pairs from structural paths
    path_froms <- character(0)
    path_tos <- character(0)
    existing_path_keys <- character(0)
    if (length(paths_aug) > 0L) {
        for (p in paths_aug) {
            fr <- trimws(as.character(if (is.null(p$from)) "" else p$from))
            to <- trimws(as.character(if (is.null(p$to)) "" else p$to))
            if (nzchar(fr) && nzchar(to) && !identical(fr, to)) {
                path_froms <- c(path_froms, fr)
                path_tos <- c(path_tos, to)
                existing_path_keys <- c(existing_path_keys, paste0(fr, "->", to))
            }
        }
    }

    is_mod_term <- function(nm) grepl("^Mod_(.+_x_.+|int_[0-9]+)$", nm)
    endo_all <- unique(path_tos[!is_mod_term(path_tos)])
    focal_froms <- unique(path_froms[!is_mod_term(path_froms)])
    excl_clean <- unique(trimws(as.character(if (is.null(exclude_vars)) character(0) else exclude_vars)))

    if (length(endo_all) == 0L) {
        notes <- c(notes, paste0(
            "Control variable(s) specified (", paste(vapply(cv_vec, disp_nm, character(1)), collapse = ", "),
            "), but no structural paths exist yet. Add at least one Structural Path (X → Y) to apply control variables."
        ))
        return(list(
            data = df,
            paths = paths_aug,
            covariances = covs_aug,
            ctrl_cols = ctrl_cols,
            ctrl_orig = ctrl_orig,
            ctrl_targets = ctrl_targets,
            ctrl_display_map = ctrl_display_map,
            notes = notes
        ))
    }

    # Determine target endogenous variables
    if (identical(control_target, "outcomes_only")) {
        term_endos <- setdiff(endo_all, unique(path_froms))
        if (length(term_endos) == 0L) {
            target_endos <- endo_all
            notes <- c(notes, "No terminal outcome variables detected (e.g., feedback loop); control variables were applied to all endogenous variables.")
        } else {
            target_endos <- term_endos
        }
    } else {
        target_endos <- endo_all
    }
    ctrl_targets <- target_endos

    # Helper to allocate collision-free column names
    used_names <- names(df)
    make_unique_col <- function(base_name) {
        cand <- base_name
        suffix <- 2L
        while (cand %in% used_names) {
            cand <- paste0(base_name, "_", suffix)
            suffix <- suffix + 1L
        }
        used_names <<- c(used_names, cand)
        cand
    }

    gv_clean <- if (!is.null(group_var) && length(group_var) > 0L) trimws(as.character(group_var[1L])) else ""

    for (vi in seq_along(cv_vec)) {
        v <- cv_vec[vi]
        v_disp <- disp_nm(v)
        if (!(v %in% names(df))) {
            notes <- c(notes, paste0("Control variable '", v_disp, "' was not found in the dataset; skipped."))
            next
        }
        if (nzchar(gv_clean) && identical(v, gv_clean)) {
            notes <- c(notes, paste0("Control variable '", v_disp, "' matches the Grouping Variable; skipped to avoid collinearity."))
            next
        }
        if (v %in% indicator_set) {
            notes <- c(notes, paste0("Control variable '", v_disp, "' is already used as a latent factor indicator; skipped."))
            next
        }
        if (v %in% endo_all) {
            notes <- c(notes, paste0("Control variable '", v_disp, "' is already an endogenous outcome in the structural model; skipped."))
            next
        }
        if (v %in% focal_froms) {
            notes <- c(notes, paste0("Control variable '", v_disp, "' is already a focal predictor or moderator in the structural model; skipped to avoid collinearity."))
            next
        }
        if (v %in% excl_clean) {
            notes <- c(notes, paste0("Control variable '", v_disp, "' is already used in a mediation or moderation specification; skipped to avoid collinearity."))
            next
        }

        raw <- df[[v]]
        if (is.factor(raw) || is.character(raw) || is.logical(raw)) {
            lvls <- if (is.factor(raw)) {
                levels(droplevels(raw))
            } else {
                sort(unique(as.character(raw[!is.na(raw)])))
            }
            if (length(lvls) < 2L) {
                notes <- c(notes, paste0("Control variable '", v_disp, "' has fewer than 2 categories; skipped."))
                next
            }
            if (length(lvls) > 10L) {
                notes <- c(notes, paste0(
                    "Control variable '", v_disp, "' has ", length(lvls),
                    " categories (> 10). Skipping to prevent over-parameterizing the SEM model."
                ))
                next
            }
            ref_lvl <- lvls[1L]
            sv <- amos_ascii_slug(v)
            created_disp <- character(0)
            added_any <- FALSE
            for (li in seq_along(lvls[-1L])) {
                lvl <- lvls[li + 1L]
                sl <- amos_ascii_slug(lvl)
                base_col <- if (!nzchar(sv) || !nzchar(sl)) {
                    paste0("Ctrl_v", vi, "_c", li)
                } else {
                    paste0("Ctrl_", sv, "_", sl)
                }
                d_col <- make_unique_col(base_col)
                d_vals <- ifelse(is.na(raw), NA_real_, ifelse(as.character(raw) == lvl, 1.0, 0.0))
                sd_val <- stats::sd(d_vals, na.rm = TRUE)
                if (!is.finite(sd_val) || sd_val <= 0) {
                    next
                }
                df[[d_col]] <- d_vals
                ctrl_cols <- c(ctrl_cols, d_col)
                disp_lbl <- paste0(v_disp, " (", lvl, " vs ", ref_lvl, ")")
                ctrl_display_map[[d_col]] <- disp_lbl
                created_disp <- c(created_disp, disp_lbl)
                added_any <- TRUE
            }
            if (added_any) {
                ctrl_orig <- c(ctrl_orig, v_disp)
                notes <- c(notes, paste0(
                    "Categorical control '", v_disp, "' auto dummy-coded (ref: ", ref_lvl, "): ",
                    paste(created_disp, collapse = ", "), "."
                ))
            } else {
                notes <- c(notes, paste0("Control variable '", v_disp, "' had zero-variance dummy codes; skipped."))
            }
        } else {
            num_vals <- if (requireNamespace("jmvcore", quietly = TRUE)) {
                jmvcore::toNumeric(raw)
            } else {
                suppressWarnings(as.numeric(raw))
            }
            sd_val <- stats::sd(num_vals, na.rm = TRUE)
            if (!is.finite(sd_val) || sd_val <= 0) {
                notes <- c(notes, paste0("Control variable '", v_disp, "' has zero variance; skipped."))
                next
            }
            df[[v]] <- num_vals
            ctrl_cols <- c(ctrl_cols, v)
            ctrl_orig <- c(ctrl_orig, v_disp)
            ctrl_display_map[[v]] <- v_disp
        }
    }

    ctrl_cols <- unique(ctrl_cols)
    ctrl_orig <- unique(ctrl_orig)

    if (length(ctrl_cols) > 0L) {
        # Inject regression paths: ctrl_col -> target_endo (deduplicated)
        for (cc in ctrl_cols) {
            for (tgt in target_endos) {
                if (identical(cc, tgt)) next
                k <- paste0(cc, "->", tgt)
                if (!(k %in% existing_path_keys)) {
                    paths_aug[[length(paths_aug) + 1L]] <- list(from = cc, to = tgt, label = "")
                    existing_path_keys <- c(existing_path_keys, k)
                }
            }
        }

        # Allow controls to covary with exogenous latent factors (without mentioning cc ~~ cc
        # or cc1 ~~ cc2 so lavaan keeps fixed.x = TRUE / exo = 1 for observed covariates!)
        if (isTRUE(covary_exog)) {
            if (isTRUE(treat_ordered)) {
                notes <- c(notes, "Ordinal (WLSMV) mode uses conditional exogenous covariates; control ↔ exogenous latent covariances were omitted automatically.")
            } else {
                exog_lats <- setdiff(latent_names, unique(c(endo_all, second_order_children)))
                # Exclude synthetic moderation product latent factors from extra control covariances?
                # No harm keeping non-synthetic exogenous latents clean; exclude ^Mod_.+_x_.+$
                exog_lats <- exog_lats[!is_mod_term(exog_lats)]
                if (length(exog_lats) > 0L) {
                    existing_cov_keys <- character(0)
                    if (length(covs_aug) > 0L) {
                        for (cv in covs_aug) {
                            v1 <- trimws(as.character(if (is.null(cv$var1)) "" else cv$var1))
                            v2 <- trimws(as.character(if (is.null(cv$var2)) "" else cv$var2))
                            if (nzchar(v1) && nzchar(v2)) {
                                existing_cov_keys <- c(existing_cov_keys, paste(sort(c(v1, v2)), collapse = "|||"))
                            }
                        }
                    }
                    for (lv in exog_lats) {
                        for (cc in ctrl_cols) {
                            if (identical(lv, cc)) next
                            ck <- paste(sort(c(lv, cc)), collapse = "|||")
                            if (!(ck %in% existing_cov_keys)) {
                                covs_aug[[length(covs_aug) + 1L]] <- list(var1 = lv, var2 = cc)
                                existing_cov_keys <- c(existing_cov_keys, ck)
                            }
                        }
                    }
                }
            }
        }
    }

    list(
        data = df,
        paths = paths_aug,
        covariances = covs_aug,
        ctrl_cols = ctrl_cols,
        ctrl_orig = ctrl_orig,
        ctrl_targets = target_endos,
        ctrl_display_map = ctrl_display_map,
        notes = unique(notes)
    )
}
