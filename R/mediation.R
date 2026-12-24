# ==============================================================================
# easySEM: Zero-Jargon One-Step Mediation Engine (v1.4.0)
# Pure R (zero extra dependencies beyond base R + stats::sd + optional jmvcore).
#
# Users simply specify:  (Predictor X, Mediator(s) M, Outcome Y)
# Automatically handles:
#   - Simple mediation (X -> M -> Y + optional direct path X -> Y)
#   - Parallel mediation (multiple mediators M1, M2, ... in one row) with
#     automatic disturbance covariance M_i ~~ M_j (Preacher & Hayes, 2008;
#     PROCESS Model 4) whenever no directed edge links M_i and M_j
#   - Serial mediation across multiple rows (deduplicated edges; traced by
#     amos_find_mediation_paths() up to depth 5)
#   - Observed, latent, or mixed (observed + latent) X, M, Y variables
#   - Binary observed X (auto 0/1 coding with note); safe handling of
#     categorical observed M/Y and 3+ level unordered predictors
# ==============================================================================

#' Helper: unwrap a jamovi OptionTerms value, list, or character vector into
#' a unique vector of trimmed non-empty variable names (supports parallel mediators)
#'
#' @param val OptionTerms, list, or character vector
#' @return Character vector of unique non-empty variable names
amos_extract_term_list <- function(val) {
    if (is.null(val)) return(character(0))
    u <- unlist(val, use.names = FALSE)
    if (length(u) == 0L) return(character(0))
    s <- trimws(as.character(u))
    s <- s[!is.na(s) & nzchar(s)]
    unique(s)
}

#' Prepare data, augmented structural paths, parallel mediator covariances,
#' and mediation metadata from user-friendly (predictor, mediator, outcome) specs.
#'
#' @param data data.frame
#' @param factors List of factor definitions: list(list(label="F1", vars=c(...)), ...)
#' @param paths List of structural paths: list(list(from="X", to="Y", label=""), ...)
#' @param covariances List of covariances: list(list(var1="a", var2="b"), ...)
#' @param mediations List of mediation entries: list(list(predictor=..., mediator=..., outcome=...), ...)
#' @param include_direct Logical: inject direct path X -> Y (default TRUE)
#' @param covary_parallel Logical: add M_i ~~ M_j for parallel mediators (default TRUE)
#' @param treat_ordered Logical: ordinal/WLSMV mode flag (default FALSE)
#' @param orig_name_map Named list mapping internal aliases back to original display names
#' @return List(data, paths, covariances, med_specs, focal_predictors, notes)
amos_prepare_mediation <- function(
    data,
    factors = list(),
    paths = list(),
    covariances = list(),
    mediations = list(),
    include_direct = TRUE,
    covary_parallel = TRUE,
    treat_ordered = FALSE,
    orig_name_map = list()
) {
    df <- as.data.frame(data)
    paths_aug <- if (is.null(paths)) list() else paths
    covs_aug <- if (is.null(covariances)) list() else covariances
    med_specs <- list()
    focal_predictors <- character(0)
    notes <- character(0)
    disp_nm <- function(x) {
        s <- as.character(x)[1L]
        if (!is.null(orig_name_map) && length(orig_name_map) > 0L && !is.na(s) && (s %in% names(orig_name_map))) {
            return(as.character(orig_name_map[[s]]))
        }
        s
    }

    if (is.null(mediations) || length(mediations) == 0L) {
        return(list(
            data = df,
            paths = paths_aug,
            covariances = covs_aug,
            med_specs = med_specs,
            focal_predictors = focal_predictors,
            notes = notes
        ))
    }

    # Build set of active latent factor names (both 1st- and 2nd-order)
    latent_names <- character(0)
    if (!is.null(factors) && length(factors) > 0L) {
        for (f in factors) {
            lbl <- trimws(as.character(if (is.null(f$label)) "" else f$label))
            vs <- if (is.null(f$vars)) character(0) else trimws(as.character(unlist(f$vars, use.names = FALSE)))
            vs <- vs[!is.na(vs) & nzchar(vs)]
            if (nzchar(lbl) && length(vs) > 0L) {
                latent_names <- c(latent_names, lbl)
            }
        }
    }
    latent_names <- unique(latent_names)

    # Track existing directed paths (preserving any user-defined path labels)
    existing_path_keys <- character(0)
    if (length(paths_aug) > 0L) {
        for (p in paths_aug) {
            fr <- trimws(as.character(if (is.null(p$from)) "" else p$from))
            to <- trimws(as.character(if (is.null(p$to)) "" else p$to))
            if (nzchar(fr) && nzchar(to) && !identical(fr, to)) {
                existing_path_keys <- c(existing_path_keys, paste0(fr, "->", to))
            }
        }
    }

    add_path_unique <- function(fr, to, lbl = "") {
        if (!nzchar(fr) || !nzchar(to) || identical(fr, to)) return(FALSE)
        k <- paste0(fr, "->", to)
        if (!(k %in% existing_path_keys)) {
            paths_aug[[length(paths_aug) + 1L]] <<- list(from = fr, to = to, label = lbl)
            existing_path_keys <<- c(existing_path_keys, k)
            return(TRUE)
        }
        FALSE
    }

    # Track existing undirected covariances
    existing_cov_keys <- character(0)
    if (length(covs_aug) > 0L) {
        for (cv in covs_aug) {
            v1 <- trimws(as.character(if (is.null(cv$var1)) "" else cv$var1))
            v2 <- trimws(as.character(if (is.null(cv$var2)) "" else cv$var2))
            if (nzchar(v1) && nzchar(v2) && !identical(v1, v2)) {
                existing_cov_keys <- c(existing_cov_keys, paste(sort(c(v1, v2)), collapse = "|||"))
            }
        }
    }

    add_cov_unique <- function(v1, v2) {
        if (!nzchar(v1) || !nzchar(v2) || identical(v1, v2)) return(FALSE)
        ck <- paste(sort(c(v1, v2)), collapse = "|||")
        if (!(ck %in% existing_cov_keys)) {
            covs_aug[[length(covs_aug) + 1L]] <<- list(var1 = v1, var2 = v2)
            existing_cov_keys <<- c(existing_cov_keys, ck)
            return(TRUE)
        }
        FALSE
    }

    # Cache already-validated/coded observed variables to avoid double-coding
    coded_obs <- list()

    validate_var <- function(nm, role_label = "Variable") {
        if (nm %in% latent_names) {
            return(list(ok = TRUE, is_latent = TRUE))
        }
        if (!(nm %in% names(df))) {
            return(list(
                ok = FALSE,
                note = paste0("Mediation skipped: ", role_label, " '", disp_nm(nm), "' was not found as a latent factor or data column.")
            ))
        }
        cache_key <- paste0(role_label, "|||", nm)
        if (cache_key %in% names(coded_obs)) {
            return(coded_obs[[cache_key]])
        }

        raw <- df[[nm]]
        if (is.factor(raw) || is.character(raw) || is.logical(raw)) {
            non_na <- unique(as.character(raw[!is.na(raw)]))
            lvls <- if (is.factor(raw)) levels(droplevels(raw)) else sort(non_na)
            if (length(lvls) < 2L) {
                res <- list(
                    ok = FALSE,
                    note = paste0("Mediation skipped: ", role_label, " '", disp_nm(nm), "' has fewer than 2 categories.")
                )
                coded_obs[[cache_key]] <<- res
                return(res)
            }

            if (identical(role_label, "Predictor")) {
                if (length(lvls) > 2L) {
                    res <- list(
                        ok = FALSE,
                        note = paste0(
                            "Mediation skipped: Predictor '", disp_nm(nm), "' has ", length(lvls),
                            " categories. Multicategorical mediation requires dummy-coded indicator predictors (Hayes & Preacher, 2014)."
                        )
                    )
                    coded_obs[[cache_key]] <<- res
                    return(res)
                }
                # Binary observed predictor X -> clean 0/1 coding
                num_vals <- ifelse(is.na(raw), NA_real_, ifelse(as.character(raw) == lvls[2L], 1.0, 0.0))
                sd_val <- stats::sd(num_vals, na.rm = TRUE)
                if (!is.finite(sd_val) || sd_val <= 0) {
                    res <- list(ok = FALSE, note = paste0("Mediation skipped: Predictor '", disp_nm(nm), "' has zero variance."))
                    coded_obs[[cache_key]] <<- res
                    return(res)
                }
                df[[nm]] <<- num_vals
                notes <<- c(notes, paste0(
                    "Binary mediation predictor '", disp_nm(nm), "' auto-coded as 0 = ", lvls[1L], ", 1 = ", lvls[2L], "."
                ))
                res <- list(ok = TRUE, is_latent = FALSE)
                coded_obs[[cache_key]] <<- res
                return(res)
            } else {
                # Observed Mediator or Outcome
                if (length(lvls) == 2L) {
                    if (!isTRUE(treat_ordered)) {
                        num_vals <- ifelse(is.na(raw), NA_real_, ifelse(as.character(raw) == lvls[2L], 1.0, 0.0))
                        sd_val <- stats::sd(num_vals, na.rm = TRUE)
                        if (!is.finite(sd_val) || sd_val <= 0) {
                            res <- list(ok = FALSE, note = paste0("Mediation skipped: ", role_label, " '", disp_nm(nm), "' has zero variance."))
                            coded_obs[[cache_key]] <<- res
                            return(res)
                        }
                        df[[nm]] <<- num_vals
                        notes <<- c(notes, paste0(
                            "Binary mediation ", tolower(role_label), " '", disp_nm(nm), "' auto-coded as 0 = ", lvls[1L],
                            ", 1 = ", lvls[2L],
                            ". For binary outcomes/mediators, consider enabling 'Treat Ordinal Indicators as Ordered Categorical (WLSMV)' under Estimation."
                        ))
                    } else if (is.character(raw) || is.logical(raw)) {
                        df[[nm]] <<- ordered(as.character(raw), levels = lvls)
                    }
                    res <- list(ok = TRUE, is_latent = FALSE)
                    coded_obs[[cache_key]] <<- res
                    return(res)
                } else {
                    # 3+ categories
                    if (!isTRUE(treat_ordered) && !is.ordered(raw)) {
                        res <- list(
                            ok = FALSE,
                            note = paste0(
                                "Mediation skipped: ", role_label, " '", disp_nm(nm), "' has ", length(lvls),
                                " unordered categories. Enable 'Treat Ordinal Indicators as Ordered Categorical (WLSMV)' if ordinal, or use a numeric variable."
                            )
                        )
                        coded_obs[[cache_key]] <<- res
                        return(res)
                    }
                    if (isTRUE(treat_ordered) && (is.character(raw) || is.logical(raw))) {
                        df[[nm]] <<- ordered(as.character(raw), levels = lvls)
                    }
                    res <- list(ok = TRUE, is_latent = FALSE)
                    coded_obs[[cache_key]] <<- res
                    return(res)
                }
            }
        } else {
            num_vals <- if (requireNamespace("jmvcore", quietly = TRUE)) {
                jmvcore::toNumeric(raw)
            } else {
                suppressWarnings(as.numeric(raw))
            }
            sd_val <- stats::sd(num_vals, na.rm = TRUE)
            if (!is.finite(sd_val) || sd_val <= 0) {
                res <- list(
                    ok = FALSE,
                    note = paste0("Mediation skipped: ", role_label, " '", disp_nm(nm), "' has zero variance.")
                )
                coded_obs[[cache_key]] <<- res
                return(res)
            }
            res <- list(ok = TRUE, is_latent = FALSE)
            coded_obs[[cache_key]] <<- res
            return(res)
        }
    }

    for (i in seq_along(mediations)) {
        m <- mediations[[i]]
        if (is.null(m)) next

        x_vec <- amos_extract_term_list(m$predictor)
        m_vec <- amos_extract_term_list(m$mediator)
        y_vec <- amos_extract_term_list(m$outcome)

        if (length(x_vec) == 0L || length(m_vec) == 0L || length(y_vec) == 0L) next

        if (length(x_vec) > 1L) {
            notes <- c(notes, paste0(
                "Mediation row ", i, " received multiple predictors; using '", disp_nm(x_vec[1L]),
                "'. Add separate rows for additional predictors."
            ))
        }
        if (length(y_vec) > 1L) {
            notes <- c(notes, paste0(
                "Mediation row ", i, " received multiple outcomes; using '", disp_nm(y_vec[1L]),
                "'. Add separate rows for additional outcomes."
            ))
        }

        x <- x_vec[1L]
        y <- y_vec[1L]

        if (identical(x, y)) {
            notes <- c(notes, paste0(
                "Skipped invalid mediation (", disp_nm(x), " → ", paste(vapply(m_vec, disp_nm, character(1)), collapse = ", "), " → ", disp_nm(y),
                "): Predictor (X) and Outcome (Y) must be distinct."
            ))
            next
        }

        # Exclude any mediator identical to X or Y
        overlap_ms <- m_vec[m_vec %in% c(x, y)]
        if (length(overlap_ms) > 0L) {
            notes <- c(notes, paste0(
                "Removed mediator(s) identical to X or Y in mediation (", disp_nm(x), " → ", disp_nm(y), "): ",
                paste(vapply(overlap_ms, disp_nm, character(1)), collapse = ", "), "."
            ))
        }
        m_vec <- setdiff(m_vec, c(x, y))
        if (length(m_vec) == 0L) next

        vx <- validate_var(x, "Predictor")
        if (!isTRUE(vx$ok)) {
            notes <- c(notes, vx$note)
            next
        }
        vy <- validate_var(y, "Outcome")
        if (!isTRUE(vy$ok)) {
            notes <- c(notes, vy$note)
            next
        }

        valid_ms <- character(0)
        for (mj in m_vec) {
            vm <- validate_var(mj, "Mediator")
            if (isTRUE(vm$ok)) {
                valid_ms <- c(valid_ms, mj)
            } else {
                notes <- c(notes, vm$note)
            }
        }
        if (length(valid_ms) == 0L) next

        # Inject X -> M_j and M_j -> Y for every mediator, plus optional X -> Y
        for (mj in valid_ms) {
            add_path_unique(x, mj)
            add_path_unique(mj, y)
        }
        if (isTRUE(include_direct)) {
            add_path_unique(x, y)
        }

        focal_predictors <- c(focal_predictors, x)
        med_specs[[length(med_specs) + 1L]] <- list(
            x = x,
            mediators = valid_ms,
            y = y,
            include_direct = isTRUE(include_direct),
            is_parallel = length(valid_ms) >= 2L
        )
    }

    # For parallel mediators (2+ mediators in one row), auto-add disturbance covariances
    # M_i ~~ M_j ONLY when neither M_i -> M_j nor M_j -> M_i exists in paths
    # (Preacher & Hayes, 2008; PROCESS Model 4). Evaluated after all rows inject edges
    # so serial edges added in other rows are respected.
    if (isTRUE(covary_parallel) && length(med_specs) > 0L) {
        for (sp in med_specs) {
            ms <- sp$mediators
            if (length(ms) < 2L) next
            added_pairs <- character(0)
            for (a in seq_len(length(ms) - 1L)) {
                for (b in seq.int(a + 1L, length(ms))) {
                    m1 <- ms[a]
                    m2 <- ms[b]
                    has_directed <- (paste0(m1, "->", m2) %in% existing_path_keys) ||
                                    (paste0(m2, "->", m1) %in% existing_path_keys)
                    if (!has_directed) {
                        if (add_cov_unique(m1, m2)) {
                            added_pairs <- c(added_pairs, paste0(disp_nm(m1), " ↔ ", disp_nm(m2)))
                        }
                    }
                }
            }
            if (length(added_pairs) > 0L) {
                notes <- c(notes, paste0(
                    "Parallel mediation (", disp_nm(sp$x), " → {", paste(vapply(ms, disp_nm, character(1)), collapse = ", "), "} → ", disp_nm(sp$y),
                    "): auto-added mediator disturbance covariance(s) ",
                    paste(added_pairs, collapse = ", "),
                    " (Preacher & Hayes, 2008; PROCESS Model 4)."
                ))
            }
        }
    }

    list(
        data = df,
        paths = paths_aug,
        covariances = covs_aug,
        med_specs = med_specs,
        focal_predictors = unique(focal_predictors),
        notes = unique(notes)
    )
}
