# ==============================================================================
# AmosSEM: Zero-Jargon One-Step Moderation Engine (v1.2.0)
# Pure R + lavaan + grid (zero extra dependencies).
#
# Users only specify:  (Predictor X, Outcome Y, Moderator W)
# Automatically handles:
#   - Mean-centering (or Double-Mean-Centering for product indicators;
#     Lin et al., 2010; Marsh et al., 2004 matched-pair strategy)
#   - All 4 types: Obs x Obs, Latent x Obs, Obs x Latent, Latent x Latent
#   - Binary categorical moderators (auto 0/1 dummy coding + level labels)
#   - Automatic injection of X -> Y, W -> Y, (X x W) -> Y without duplicates
#   - Delta-method Simple Slopes (-1 SD, Mean, +1 SD or binary group levels)
#   - Hayes (2015) Index of Moderated Mediation (IMM) for 1st/2nd stage
#   - Pure-R `grid` Simple Slopes Interaction Plot
# ==============================================================================

#' Helper: unwrap a jamovi OptionTerms value or plain string into a single trimmed name
amos_extract_term_name <- function(val) {
    if (is.null(val)) return("")
    u <- unlist(val, use.names = FALSE)
    if (length(u) == 0L) return("")
    s <- trimws(as.character(u[1L]))
    if (is.na(s)) "" else s
}

#' Helper: safely center a numeric vector (returns centered vector + mean/sd)
amos_center_vec <- function(x, do_center = TRUE, idx = NULL) {
    xn <- suppressWarnings(as.numeric(x))
    x_ref <- if (!is.null(idx)) xn[idx] else xn
    mu <- mean(x_ref, na.rm = TRUE)
    sd_val <- stats::sd(x_ref, na.rm = TRUE)
    if (!is.finite(mu)) mu <- 0
    if (!is.finite(sd_val)) sd_val <- NA_real_
    xc <- if (isTRUE(do_center)) xn - mu else xn
    list(x = xc, mean = mu, sd = sd_val)
}

#' Helper: order indicators of a latent factor by descending corrected item-total r
amos_rank_indicators <- function(df, inds) {
    if (length(inds) <= 1L) return(inds)
    mat <- as.data.frame(lapply(df[, inds, drop = FALSE], function(col) {
        suppressWarnings(as.numeric(col))
    }))
    scores <- vapply(seq_along(inds), function(j) {
        rest <- rowMeans(mat[, -j, drop = FALSE], na.rm = TRUE)
        r <- tryCatch(
            suppressWarnings(stats::cor(mat[[j]], rest, use = "pairwise.complete.obs")),
            error = function(e) 0
        )
        if (!is.finite(r)) 0 else abs(r)
    }, numeric(1))
    inds[order(scores, decreasing = TRUE)]
}

#' Helper: double-mean-center product of two numeric vectors
amos_make_product <- function(x, y, do_center = TRUE, idx = NULL) {
    xc <- amos_center_vec(x, do_center = do_center, idx = idx)$x
    yc <- amos_center_vec(y, do_center = do_center, idx = idx)$x
    prod_raw <- xc * yc
    if (isTRUE(do_center)) {
        p_ref <- if (!is.null(idx)) prod_raw[idx] else prod_raw
        mu_p <- mean(p_ref, na.rm = TRUE)
        if (is.finite(mu_p)) prod_raw <- prod_raw - mu_p
    }
    prod_raw
}

#' Prepare data, augmented factors, augmented paths, covariances, and moderation metadata
#' from user-friendly (predictor, outcome, moderator) triples.
#'
#' @param data data.frame
#' @param factors List of factor definitions: list(list(label="F1", vars=c(...)), ...)
#' @param paths List of structural paths: list(list(from="X", to="Y", label=""), ...)
#' @param moderations List of moderations: list(list(predictor="X", outcome="Y", moderator="W"), ...)
#' @param mod_method Character: "double_mean" or "composite"
#' @param center Logical: whether to mean-center / double-mean-center
#' @param covariances List of existing covariances: list(list(var1="a", var2="b"), ...)
#' @param treat_ordered Logical: ordinal/WLSMV mode flag
#' @param sample_idx Optional logical/integer vector identifying the analysis sample for centering
#' @param orig_name_map Optional named list mapping internal aliases back to display names
#' @return List(data, factors, paths, covariances, mod_specs, mod_display_map, mod_ws, notes)
amos_prepare_moderation <- function(
    data,
    factors = list(),
    paths = list(),
    moderations = list(),
    mod_method = "double_mean",
    center = TRUE,
    covariances = list(),
    treat_ordered = FALSE,
    sample_idx = NULL,
    orig_name_map = list()
) {
    df <- as.data.frame(data)
    factors_aug <- if (is.null(factors)) list() else factors
    paths_aug <- if (is.null(paths)) list() else paths
    covs_aug <- if (is.null(covariances)) list() else covariances
    mod_specs <- list()
    mod_display_map <- list()
    mod_notes <- character(0)
    disp_nm <- function(nm) {
        s <- as.character(nm)[1L]
        if (!is.null(orig_name_map) && length(orig_name_map) > 0L && !is.na(s) && (s %in% names(orig_name_map))) {
            return(as.character(orig_name_map[[s]]))
        }
        s
    }

    idx_use <- NULL
    if (!is.null(sample_idx) && nrow(df) > 0L) {
        if (is.logical(sample_idx) && length(sample_idx) == nrow(df)) {
            sm <- !is.na(sample_idx) & sample_idx
            if (sum(sm) >= 2L) idx_use <- sm
        } else if (is.numeric(sample_idx)) {
            ii <- unique(as.integer(sample_idx))
            ii <- ii[!is.na(ii) & ii >= 1L & ii <= nrow(df)]
            if (length(ii) >= 2L) idx_use <- ii
        }
    }

    if (is.null(moderations) || length(moderations) == 0L) {
        return(list(
            data = df,
            factors = factors_aug,
            paths = paths_aug,
            covariances = covs_aug,
            mod_specs = mod_specs,
            mod_display_map = mod_display_map,
            mod_ws = character(0),
            notes = mod_notes
        ))
    }

    # Local ASCII slug helper (avoids load-order dependency on controls.R)
    slug_ascii <- function(x) {
        s <- gsub("[^A-Za-z0-9]+", "_", trimws(as.character(x)))
        s <- gsub("^_+|_+$", "", s)
        s
    }

    # Build map of first-order latent factors -> valid observed indicator column names,
    # and also track all latent names & second-order latent factors for validation
    all_latent_names <- character(0)
    factor_rhs_raw <- list()
    if (length(factors_aug) > 0L) {
        for (f in factors_aug) {
            lbl <- trimws(as.character(if (is.null(f$label)) "" else f$label))
            vs_all <- if (is.null(f$vars)) character(0) else trimws(as.character(unlist(f$vars, use.names = FALSE)))
            vs_all <- vs_all[!is.na(vs_all) & nzchar(vs_all)]
            if (nzchar(lbl) && length(vs_all) > 0L) {
                all_latent_names <- c(all_latent_names, lbl)
                factor_rhs_raw[[lbl]] <- unique(vs_all)
            }
        }
    }
    all_latent_names <- unique(all_latent_names)

    latent_map <- list()
    second_order_latents <- character(0)
    for (lbl in all_latent_names) {
        vs_all <- factor_rhs_raw[[lbl]]
        if (any(vs_all %in% all_latent_names)) {
            second_order_latents <- c(second_order_latents, lbl)
        } else {
            vs_obs <- vs_all[vs_all %in% names(df)]
            if (length(vs_obs) > 0L) {
                latent_map[[lbl]] <- unique(vs_obs)
            }
        }
    }

    # Helper to check & append path without duplicating existing edges
    existing_keys <- character(0)
    if (length(paths_aug) > 0L) {
        for (p in paths_aug) {
            fr <- trimws(as.character(if (is.null(p$from)) "" else p$from))
            to <- trimws(as.character(if (is.null(p$to)) "" else p$to))
            if (nzchar(fr) && nzchar(to)) {
                existing_keys <- c(existing_keys, paste0(fr, "->", to))
            }
        }
    }

    add_path_unique <- function(fr, to, lbl = "") {
        k <- paste0(fr, "->", to)
        if (!(k %in% existing_keys)) {
            paths_aug[[length(paths_aug) + 1L]] <<- list(from = fr, to = to, label = lbl)
            existing_keys <<- c(existing_keys, k)
        }
    }

    # Track created interaction terms keyed by exact "x|||w" (collision-free for CJK/Unicode)
    created_ints <- list()
    used_int_names <- unique(c(names(df), all_latent_names))
    int_counter <- 0L
    alloc_int_name <- function(x_nm, w_nm) {
        int_counter <<- int_counter + 1L
        sx <- slug_ascii(x_nm)
        sw <- slug_ascii(w_nm)
        base <- if (nzchar(sx) && nzchar(sw)) {
            paste0("Mod_", sx, "_x_", sw)
        } else {
            paste0("Mod_int_", int_counter)
        }
        cand <- base
        suffix <- 2L
        while (cand %in% used_int_names) {
            cand <- paste0(base, "_", suffix)
            suffix <- suffix + 1L
        }
        used_int_names <<- c(used_int_names, cand)
        cand
    }

    # Track binary/centered observed columns safely so we don't double-transform
    obs_info_cache <- list()
    prepare_obs_col <- function(nm, role_label = "Moderator") {
        if (nm %in% names(obs_info_cache)) {
            return(obs_info_cache[[nm]])
        }
        nm_disp <- disp_nm(nm)
        if (!(nm %in% names(df))) {
            return(list(ok = FALSE, note = paste0(role_label, " '", nm_disp, "' was not found in the dataset.")))
        }
        raw <- df[[nm]]
        is_binary <- FALSE
        lvls <- character(0)
        if (is.factor(raw) || is.character(raw) || is.logical(raw)) {
            non_na <- unique(as.character(raw[!is.na(raw)]))
            lvls <- if (is.factor(raw)) levels(droplevels(raw)) else sort(non_na)
            if (length(lvls) < 2L) {
                return(list(ok = FALSE, note = paste0(role_label, " '", nm_disp, "' has fewer than 2 categories; skipped.")))
            }
            if (length(lvls) > 2L) {
                return(list(
                    ok = FALSE,
                    note = paste0(
                        role_label, " '", nm_disp, "' has ", length(lvls),
                        " categories. For 3+ category moderators, please drag '", nm_disp,
                        "' into Grouping Variable (Multi-Group Analysis) instead."
                    )
                ))
            }
            num_raw <- ifelse(is.na(raw), NA_real_, ifelse(as.character(raw) == lvls[2L], 1.0, 0.0))
            is_binary <- TRUE
        } else {
            num_raw <- if (requireNamespace("jmvcore", quietly = TRUE)) {
                jmvcore::toNumeric(raw)
            } else {
                suppressWarnings(as.numeric(raw))
            }
        }

        num_ref <- if (!is.null(idx_use)) num_raw[idx_use] else num_raw
        mu_raw <- mean(num_ref, na.rm = TRUE)
        sd_raw <- stats::sd(num_ref, na.rm = TRUE)
        if (!is.finite(mu_raw)) mu_raw <- 0
        if (!is.finite(sd_raw) || sd_raw <= 0) {
            return(list(ok = FALSE, note = paste0(role_label, " '", nm_disp, "' has zero variance in the analysis sample; skipped.")))
        }

        # Store centered values computed strictly on the analysis sample when provided
        centered_vals <- if (isTRUE(center)) num_raw - mu_raw else num_raw
        df[[nm]] <<- centered_vals

        info <- list(
            ok = TRUE,
            vals = centered_vals,
            raw_vals = num_raw,
            is_binary = is_binary,
            levels = lvls,
            mean_raw = mu_raw,
            sd_raw = sd_raw,
            centered = isTRUE(center)
        )
        obs_info_cache[[nm]] <<- info
        info
    }

    for (i in seq_along(moderations)) {
        m <- moderations[[i]]
        x <- amos_extract_term_name(m$predictor)
        y <- amos_extract_term_name(m$outcome)
        w <- amos_extract_term_name(m$moderator)

        if (!nzchar(x) || !nzchar(y) || !nzchar(w)) next
        x_disp <- disp_nm(x)
        y_disp <- disp_nm(y)
        w_disp <- disp_nm(w)
        if (identical(x, y) || identical(w, y) || identical(x, w)) {
            mod_notes <- c(mod_notes, paste0(
                "Skipped invalid moderation triple (", x_disp, " → ", y_disp, " by ", w_disp, "): variables must be distinct."
            ))
            next
        }

        # Specific guard for second-order latent factors as predictor/moderator
        if (x %in% second_order_latents) {
            mod_notes <- c(mod_notes, paste0(
                "Moderation skipped: Predictor '", x_disp,
                "' is a second-order latent factor, which is not yet supported as a moderation predictor. Use a first-order latent factor or observed variable."
            ))
            next
        }
        if (w %in% second_order_latents) {
            mod_notes <- c(mod_notes, paste0(
                "Moderation skipped: Moderator '", w_disp,
                "' is a second-order latent factor, which is not yet supported as a moderator. Use a first-order latent factor or observed variable."
            ))
            next
        }

        x_is_lat <- x %in% names(latent_map)
        w_is_lat <- w %in% names(latent_map)
        y_is_lat <- y %in% all_latent_names

        # Validate X, W, and Y exist either as latent factor or dataset column
        if (!x_is_lat && !(x %in% names(df))) {
            mod_notes <- c(mod_notes, paste0("Moderation skipped: Predictor '", x_disp, "' not found as a latent factor or data column."))
            next
        }
        if (!w_is_lat && !(w %in% names(df))) {
            mod_notes <- c(mod_notes, paste0("Moderation skipped: Moderator '", w_disp, "' not found as a latent factor or data column."))
            next
        }
        if (!y_is_lat && !(y %in% names(df))) {
            mod_notes <- c(mod_notes, paste0("Moderation skipped: Outcome '", y_disp, "' not found as a latent factor or data column."))
            next
        }

        pair_key <- paste0(x, "|||", w)
        disp_label <- paste0(x_disp, " × ", w_disp)

        # Reuse interaction metadata if exact same (X, W) was already constructed for another outcome Y2
        if (pair_key %in% names(created_ints)) {
            spec <- created_ints[[pair_key]]
            spec$y <- y
            add_path_unique(x, y)
            add_path_unique(w, y)
            add_path_unique(spec$int_name, y)
            mod_specs[[length(mod_specs) + 1L]] <- spec
            next
        }

        # Prepare observed X / W if non-latent
        x_info <- NULL
        w_info <- NULL
        if (!x_is_lat) {
            x_info <- prepare_obs_col(x, role_label = "Predictor")
            if (!isTRUE(x_info$ok)) {
                mod_notes <- c(mod_notes, x_info$note)
                next
            }
        }
        if (!w_is_lat) {
            w_info <- prepare_obs_col(w, role_label = "Moderator")
            if (!isTRUE(w_info$ok)) {
                mod_notes <- c(mod_notes, w_info$note)
                next
            }
            if (isTRUE(w_info$is_binary)) {
                mod_notes <- c(mod_notes, paste0(
                    "Binary moderator '", w_disp, "' auto-coded as 0 = ", w_info$levels[1L],
                    ", 1 = ", w_info$levels[2L],
                    if (isTRUE(center)) " (mean-centered on analysis sample)." else "."
                ))
            }
        }

        int_name <- alloc_int_name(x, w)
        mod_display_map[[int_name]] <- disp_label

        int_is_lat <- FALSE
        method_used <- mod_method
        w_comp_sd <- if (!w_is_lat) w_info$sd_raw else NA_real_
        x_comp_sd <- if (!x_is_lat) x_info$sd_raw else NA_real_
        w_is_binary <- (!w_is_lat) && isTRUE(w_info$is_binary)
        w_levels <- if (w_is_binary) w_info$levels else character(0)
        w_mean_raw <- if (!w_is_lat) w_info$mean_raw else 0
        w_sd_raw <- if (!w_is_lat) w_info$sd_raw else NA_real_

        # Pre-compute centered composite scores on analysis sample if needed
        compute_comp <- function(inds) {
            sub_df <- as.data.frame(lapply(df[, inds, drop = FALSE], function(col) {
                if (requireNamespace("jmvcore", quietly = TRUE)) jmvcore::toNumeric(col) else suppressWarnings(as.numeric(col))
            }))
            rm_vals <- rowMeans(sub_df, na.rm = TRUE)
            rm_vals[is.nan(rm_vals)] <- NA_real_
            amos_center_vec(rm_vals, do_center = isTRUE(center), idx = idx_use)
        }

        if (!x_is_lat && !w_is_lat) {
            # Case 1: Observed X x Observed W
            df[[int_name]] <- amos_make_product(x_info$raw_vals, w_info$raw_vals, do_center = isTRUE(center), idx = idx_use)
            method_used <- "observed_product"
        } else if (x_is_lat && !w_is_lat) {
            # Case 2a: Latent X x Observed W
            inds_x <- latent_map[[x]]
            x_comp <- compute_comp(inds_x)
            x_comp_sd <- x_comp$sd
            if (identical(mod_method, "double_mean") && length(inds_x) >= 2L) {
                p_cols <- character(length(inds_x))
                for (j in seq_along(inds_x)) {
                    pc <- paste0(int_name, "_p", j)
                    df[[pc]] <- amos_make_product(df[[inds_x[j]]], w_info$raw_vals, do_center = isTRUE(center), idx = idx_use)
                    p_cols[j] <- pc
                }
                factors_aug[[length(factors_aug) + 1L]] <- list(label = int_name, vars = p_cols)
                int_is_lat <- TRUE
            } else {
                df[[int_name]] <- amos_make_product(x_comp$x, w_info$raw_vals, do_center = isTRUE(center), idx = idx_use)
                method_used <- "composite"
            }
        } else if (!x_is_lat && w_is_lat) {
            # Case 2b: Observed X x Latent W
            inds_w <- latent_map[[w]]
            w_comp <- compute_comp(inds_w)
            w_comp_sd <- w_comp$sd
            if (identical(mod_method, "double_mean") && length(inds_w) >= 2L) {
                p_cols <- character(length(inds_w))
                for (j in seq_along(inds_w)) {
                    pc <- paste0(int_name, "_p", j)
                    df[[pc]] <- amos_make_product(x_info$raw_vals, df[[inds_w[j]]], do_center = isTRUE(center), idx = idx_use)
                    p_cols[j] <- pc
                }
                factors_aug[[length(factors_aug) + 1L]] <- list(label = int_name, vars = p_cols)
                int_is_lat <- TRUE
            } else {
                df[[int_name]] <- amos_make_product(x_info$raw_vals, w_comp$x, do_center = isTRUE(center), idx = idx_use)
                method_used <- "composite"
            }
        } else {
            # Case 3: Latent X x Latent W
            inds_x <- latent_map[[x]]
            inds_w <- latent_map[[w]]
            x_comp <- compute_comp(inds_x)
            w_comp <- compute_comp(inds_w)
            x_comp_sd <- x_comp$sd
            w_comp_sd <- w_comp$sd
            if (identical(mod_method, "double_mean") && length(inds_x) >= 2L && length(inds_w) >= 2L) {
                # Marsh et al. (2004) matched-pair strategy: keep marker pair (inds_x[1], inds_w[1])
                # first so the product factor's reference loading aligns with X and W markers,
                # and rank remaining indicators by descending corrected item-total r
                rx <- c(inds_x[1L], amos_rank_indicators(df, inds_x[-1L]))
                rw <- c(inds_w[1L], amos_rank_indicators(df, inds_w[-1L]))
                m_pairs <- min(length(rx), length(rw))
                p_cols <- character(m_pairs)
                for (j in seq_len(m_pairs)) {
                    pc <- paste0(int_name, "_p", j)
                    df[[pc]] <- amos_make_product(df[[rx[j]]], df[[rw[j]]], do_center = isTRUE(center), idx = idx_use)
                    p_cols[j] <- pc
                }
                factors_aug[[length(factors_aug) + 1L]] <- list(label = int_name, vars = p_cols)
                int_is_lat <- TRUE
            } else {
                df[[int_name]] <- amos_make_product(x_comp$x, w_comp$x, do_center = isTRUE(center), idx = idx_use)
                method_used <- "composite"
                mod_notes <- c(mod_notes, paste0(
                    "Moderation ", disp_label, " used composite score interaction (fewer than 2 indicators on a latent factor)."
                ))
            }
        }

        # Automatically ensure X -> Y, W -> Y, and (X x W) -> Y exist without duplicating
        add_path_unique(x, y)
        add_path_unique(w, y)
        add_path_unique(int_name, y)

        spec <- list(
            x = x,
            y = y,
            w = w,
            int_name = int_name,
            disp_label = disp_label,
            x_is_lat = x_is_lat,
            w_is_lat = w_is_lat,
            int_is_lat = int_is_lat,
            w_is_binary = w_is_binary,
            w_levels = w_levels,
            w_mean_raw = w_mean_raw,
            w_sd_raw = w_sd_raw,
            w_comp_sd = w_comp_sd,
            x_comp_sd = x_comp_sd,
            centered = isTRUE(center),
            method_used = method_used
        )
        created_ints[[pair_key]] <- spec
        mod_specs[[length(mod_specs) + 1L]] <- spec
    }

    # Fix #1: Ensure exogenous latent factors (including latent interaction product factors)
    # are allowed to covary with exogenous observed moderation terms (e.g., Latent X x Obs W),
    # keeping lavaan's fixed.x = TRUE intact by never mentioning obs1 ~~ obs2.
    if (length(mod_specs) > 0L) {
        all_lat_aug <- character(0)
        so_children <- character(0)
        rhs_aug_map <- list()
        if (length(factors_aug) > 0L) {
            for (f in factors_aug) {
                lbl <- trimws(as.character(if (is.null(f$label)) "" else f$label))
                vs_all <- if (is.null(f$vars)) character(0) else trimws(as.character(unlist(f$vars, use.names = FALSE)))
                vs_all <- vs_all[!is.na(vs_all) & nzchar(vs_all)]
                if (nzchar(lbl) && length(vs_all) > 0L) {
                    all_lat_aug <- c(all_lat_aug, lbl)
                    rhs_aug_map[[lbl]] <- unique(vs_all)
                }
            }
        }
        all_lat_aug <- unique(all_lat_aug)
        for (lbl in all_lat_aug) {
            cl <- intersect(rhs_aug_map[[lbl]], all_lat_aug)
            if (length(cl) > 0L) so_children <- c(so_children, cl)
        }
        so_children <- unique(so_children)

        endo_aug <- if (length(paths_aug) > 0L) {
            unique(vapply(paths_aug, function(p) trimws(as.character(if (is.null(p$to)) "" else p$to)), character(1)))
        } else character(0)
        exog_lats <- setdiff(all_lat_aug, unique(c(endo_aug, so_children)))

        mod_obs_cands <- unique(unlist(lapply(mod_specs, function(sp) {
            c(
                if (!isTRUE(sp$x_is_lat)) sp$x else character(0),
                if (!isTRUE(sp$w_is_lat)) sp$w else character(0),
                if (!isTRUE(sp$int_is_lat)) sp$int_name else character(0)
            )
        }), use.names = FALSE))
        exog_mod_obs <- setdiff(mod_obs_cands, unique(c(endo_aug, all_lat_aug)))

        if (length(exog_lats) > 0L && length(exog_mod_obs) > 0L) {
            if (isTRUE(treat_ordered)) {
                mod_notes <- c(mod_notes, "Ordinal (WLSMV) mode uses conditional exogenous covariates; exogenous latent ↔ observed moderation covariances were omitted automatically.")
            } else {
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
                added_mod_covs <- character(0)
                for (lv in exog_lats) {
                    for (ov in exog_mod_obs) {
                        if (identical(lv, ov)) next
                        ck <- paste(sort(c(lv, ov)), collapse = "|||")
                        if (!(ck %in% existing_cov_keys)) {
                            covs_aug[[length(covs_aug) + 1L]] <- list(var1 = lv, var2 = ov)
                            existing_cov_keys <- c(existing_cov_keys, ck)
                            lv_d <- if (lv %in% names(mod_display_map)) mod_display_map[[lv]] else disp_nm(lv)
                            ov_d <- if (ov %in% names(mod_display_map)) mod_display_map[[ov]] else disp_nm(ov)
                            added_mod_covs <- c(added_mod_covs, paste0(lv_d, " ↔ ", ov_d))
                        }
                    }
                }
                if (length(added_mod_covs) > 0L) {
                    mod_notes <- c(mod_notes, paste0(
                        "Auto-added exogenous latent ↔ observed moderation covariance(s): ",
                        paste(added_mod_covs, collapse = ", "), "."
                    ))
                }
            }
        }
    }

    mod_ws <- if (length(mod_specs) > 0L) {
        unique(vapply(mod_specs, function(s) s$w, character(1)))
    } else {
        character(0)
    }

    list(
        data = df,
        factors = factors_aug,
        paths = paths_aug,
        covariances = covs_aug,
        mod_specs = mod_specs,
        mod_display_map = mod_display_map,
        mod_ws = mod_ws,
        notes = unique(mod_notes)
    )
}

#' Helper: extract parameter variance-covariance matrix reliably via lavaan::lavInspect
#' (stats::vcov fails when lavaan is imported without being attached because lavaan only
#' registers vcov as an S4 method, not an S3 method.)
amos_extract_vcov <- function(fit) {
    V <- tryCatch(lavaan::lavInspect(fit, "vcov"), error = function(e) NULL)
    if (is.null(V)) return(NULL)
    V_mat <- tryCatch(as.matrix(V), error = function(e) NULL)
    if (is.null(V_mat) || !is.matrix(V_mat) || nrow(V_mat) == 0L) return(NULL)
    V_mat
}

#' Helper: get parameter estimate, free-index, and vcov entry from partable + vcov
amos_get_param_vcov <- function(pt, V, lhs, op, rhs, group_idx = 1L) {
    idx <- which(pt$lhs == lhs & pt$op == op & pt$rhs == rhs & pt$group == group_idx)
    if (length(idx) == 0L) {
        return(list(found = FALSE, est = NA_real_, free = 0L, var = NA_real_))
    }
    row_i <- idx[1L]
    est_val <- as.numeric(pt$est[row_i])
    free_i <- as.integer(pt$free[row_i])
    var_val <- 0
    if (!is.null(V) && is.matrix(V) && free_i > 0L && free_i <= nrow(V)) {
        var_val <- as.numeric(V[free_i, free_i])
    } else if (free_i > 0L) {
        var_val <- NA_real_
    }
    if (free_i > 0L && is.na(var_val) && ("se" %in% names(pt)) && is.finite(pt$se[row_i])) {
        var_val <- as.numeric(pt$se[row_i])^2
    }
    list(found = TRUE, est = est_val, free = free_i, var = var_val)
}

amos_get_cov_vcov <- function(V, free1, free2) {
    if (is.null(V) || !is.matrix(V) || free1 <= 0L || free2 <= 0L) return(0)
    if (free1 > nrow(V) || free2 > ncol(V)) return(NA_real_)
    as.numeric(V[free1, free2])
}

#' Extract the exact fitted analysis-sample rows for group g via lavInspect("case.idx")
#'
#' @param fit Fitted lavaan object
#' @param data data.frame passed to lavaan
#' @param g Integer group index
#' @param n_groups Integer total number of groups
#' @param group_var Optional grouping column name
#' @param g_lbl Optional group label string
#' @return data.frame subset matching the exact cases analyzed in group g
amos_get_group_fit_data <- function(fit, data, g = 1L, n_groups = 1L, group_var = NULL, g_lbl = "") {
    if (is.null(data) || !is.data.frame(data) || nrow(data) == 0L) {
        return(NULL)
    }
    case_idx <- tryCatch(lavaan::lavInspect(fit, "case.idx"), error = function(e) NULL)
    idx_g <- NULL
    if (is.list(case_idx)) {
        if (g >= 1L && g <= length(case_idx)) idx_g <- case_idx[[g]]
    } else if (is.numeric(case_idx) && n_groups <= 1L) {
        idx_g <- case_idx
    }
    if (!is.null(idx_g) && length(idx_g) > 0L) {
        ii <- as.integer(idx_g)
        ii <- ii[!is.na(ii) & ii >= 1L & ii <= nrow(data)]
        if (length(ii) > 0L) {
            return(data[ii, , drop = FALSE])
        }
    }
    if (!is.null(group_var) && nzchar(as.character(group_var)) && (group_var %in% names(data)) && nzchar(g_lbl)) {
        return(data[!is.na(data[[group_var]]) & as.character(data[[group_var]]) == g_lbl, , drop = FALSE])
    }
    data
}

#' Resolve probing values of W for group g on the exact scale entered into lavaan
#'
#' Uses group g's actual analysis-sample mean and SD (or FIML sampstat / latent mean.lv)
#' so "Mean" in single-group missing-data and multi-group models truly equals group g's mean.
amos_resolve_w_probes <- function(
    sp,
    fit,
    data,
    g = 1L,
    df_g_fit = NULL,
    cmat = NULL,
    mean_lv_g = NULL,
    sampstat_g = NULL,
    has_group = FALSE
) {
    if (isTRUE(sp$w_is_binary) && length(sp$w_levels) == 2L) {
        w_vals <- if (isTRUE(sp$centered)) {
            c(-sp$w_mean_raw, 1.0 - sp$w_mean_raw)
        } else {
            c(0.0, 1.0)
        }
        lvl_names <- c(
            paste0(sp$w_levels[1L], " (0)"),
            paste0(sp$w_levels[2L], " (1)")
        )
        return(list(
            w_vals = w_vals,
            lvl_names = lvl_names,
            w_center = mean(w_vals),
            sd_w = abs(w_vals[2L] - w_vals[1L]),
            diff_label = paste0("Diff (", sp$w_levels[2L], " − ", sp$w_levels[1L], ")"),
            is_binary = TRUE
        ))
    }

    if (isTRUE(sp$w_is_lat)) {
        sd_w <- NA_real_
        if (isTRUE(sp$int_is_lat) && is.matrix(cmat) && (sp$w %in% rownames(cmat))) {
            v_w <- as.numeric(cmat[sp$w, sp$w])
            if (is.finite(v_w) && v_w > 0) sd_w <- sqrt(v_w)
        } else if (is.finite(sp$w_comp_sd) && sp$w_comp_sd > 0) {
            sd_w <- sp$w_comp_sd
        }
        if (!is.finite(sd_w) || sd_w <= 0) {
            sd_w <- if (is.finite(sp$w_sd_raw) && sp$w_sd_raw > 0) sp$w_sd_raw else 1.0
        }
        w_center <- if (!is.null(mean_lv_g) && (sp$w %in% names(mean_lv_g)) && is.finite(mean_lv_g[[sp$w]])) {
            as.numeric(mean_lv_g[[sp$w]])
        } else {
            0.0
        }
    } else {
        w_vec <- if (!is.null(df_g_fit) && (sp$w %in% names(df_g_fit))) {
            suppressWarnings(as.numeric(df_g_fit[[sp$w]]))
        } else {
            numeric(0)
        }
        has_na_w <- length(w_vec) > 0L && anyNA(w_vec)

        w_center <- NA_real_
        if (has_na_w && !is.null(sampstat_g$mean) && (sp$w %in% names(sampstat_g$mean)) && is.finite(sampstat_g$mean[[sp$w]])) {
            w_center <- as.numeric(sampstat_g$mean[[sp$w]])
        } else if (length(w_vec) > 0L && any(is.finite(w_vec))) {
            w_center <- mean(w_vec, na.rm = TRUE)
        }
        if (!is.finite(w_center)) w_center <- 0.0

        sd_w <- NA_real_
        if (has_na_w && !is.null(sampstat_g$cov) && is.matrix(sampstat_g$cov) && (sp$w %in% rownames(sampstat_g$cov))) {
            vv <- as.numeric(sampstat_g$cov[sp$w, sp$w])
            if (is.finite(vv) && vv > 0) sd_w <- sqrt(vv)
        } else if (sum(is.finite(w_vec)) >= 2L) {
            sd_w <- stats::sd(w_vec, na.rm = TRUE)
        }
        if (!is.finite(sd_w) || sd_w <= 0) {
            sd_w <- if (is.finite(sp$w_sd_raw) && sp$w_sd_raw > 0) sp$w_sd_raw else 1.0
        }
    }

    lvl_names <- if (isTRUE(has_group)) {
        c("Group Low (-1 SD)", "Group Mean", "Group High (+1 SD)")
    } else {
        c("Low (-1 SD)", "Mean (0 SD)", "High (+1 SD)")
    }
    list(
        w_vals = c(w_center - sd_w, w_center, w_center + sd_w),
        lvl_names = lvl_names,
        w_center = w_center,
        sd_w = sd_w,
        diff_label = "Diff (High − Low)",
        is_binary = FALSE
    )
}

#' Compute Simple Slopes (Bootstrap draws when available, otherwise Delta-method)
#'
#' @param fit Fitted lavaan object
#' @param data data.frame returned by amos_prepare_moderation()
#' @param mod_specs List of moderation metadata objects
#' @param ci_level Numeric confidence level (default 95)
#' @param group_var Optional grouping column name
#' @param group_labels Optional character vector of group labels
#' @param boot_ci_type Character: "perc", "bca.simple" (BC), or "norm"
#' @param display_map Optional named list mapping internal aliases to display names
#' @return data.frame of simple slopes (with se_method, boot_n, boot_ci_type attributes)
amos_compute_simple_slopes <- function(
    fit,
    data,
    mod_specs,
    ci_level = 95,
    group_var = NULL,
    group_labels = character(0),
    boot_ci_type = "perc",
    display_map = list()
) {
    empty_df <- data.frame(
        group = character(0), mod_index = integer(0), path_label = character(0),
        moderator = character(0), level = character(0), w_val = numeric(0),
        slope = numeric(0), se = numeric(0), z = numeric(0), pvalue = numeric(0),
        ci_lower = numeric(0), ci_upper = numeric(0),
        int_est = numeric(0), int_z = numeric(0), int_p = numeric(0),
        verdict = character(0), stringsAsFactors = FALSE
    )

    if (is.null(mod_specs) || length(mod_specs) == 0L) return(empty_df)

    pt <- tryCatch(lavaan::partable(fit), error = function(e) NULL)
    if (is.null(pt) || nrow(pt) == 0L) return(empty_df)
    if (!("group" %in% names(pt))) pt$group <- 1L

    disp_nm <- function(nm) {
        s <- as.character(nm)[1L]
        if (!is.null(display_map) && length(display_map) > 0L && !is.na(s) && (s %in% names(display_map))) {
            return(as.character(display_map[[s]]))
        }
        s
    }

    boot_mat <- if (exists("amos_extract_boot_draws", mode = "function")) amos_extract_boot_draws(fit) else NULL
    use_boot <- !is.null(boot_mat) && exists("amos_boot_ci", mode = "function")

    V <- amos_extract_vcov(fit)
    cov_lv_raw <- tryCatch(lavaan::lavInspect(fit, "cov.lv"), error = function(e) NULL)
    mean_lv_raw <- tryCatch(lavaan::lavInspect(fit, "mean.lv"), error = function(e) NULL)
    sampstat_raw <- tryCatch(lavaan::lavInspect(fit, "sampstat"), error = function(e) NULL)

    ci_lvl_dec <- ci_level / 100
    z_crit <- stats::qnorm(1 - (1 - ci_lvl_dec) / 2)
    has_group <- !is.null(group_var) && nzchar(as.character(group_var)) && (group_var %in% names(data))
    groups <- sort(unique(pt$group[pt$group > 0L]))
    if (length(groups) == 0L) groups <- 1L
    n_groups <- length(groups)

    resolve_grp <- function(g_idx) {
        if (!has_group) return("")
        if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
        paste0("Group ", g_idx)
    }

    get_g_elem <- function(obj, g) {
        if (is.null(obj)) return(NULL)
        if (is.list(obj) && !is.matrix(obj) && !is.data.frame(obj)) {
            # sampstat in single-group mode is a named list with $cov/$mean
            if (all(c("cov") %in% names(obj)) && n_groups == 1L) return(obj)
            if (g >= 1L && g <= length(obj)) return(obj[[g]])
            return(NULL)
        }
        obj
    }

    rows <- list()
    r_idx <- 0L

    for (g in groups) {
        g_lbl <- resolve_grp(g)
        cmat <- get_g_elem(cov_lv_raw, g)
        mean_lv_g <- get_g_elem(mean_lv_raw, g)
        sampstat_g <- get_g_elem(sampstat_raw, g)
        df_g_fit <- amos_get_group_fit_data(fit, data, g, n_groups, group_var, g_lbl)

        for (mi in seq_along(mod_specs)) {
            sp <- mod_specs[[mi]]
            px <- amos_get_param_vcov(pt, V, sp$y, "~", sp$x, g)
            pi_term <- amos_get_param_vcov(pt, V, sp$y, "~", sp$int_name, g)
            if (!isTRUE(px$found) || !isTRUE(pi_term$found)) next

            b_x <- px$est
            b_int <- pi_term$est
            var_x <- px$var
            var_int <- pi_term$var
            cov_x_int <- amos_get_cov_vcov(V, px$free, pi_term$free)

            if (use_boot) {
                dx <- if (px$free > 0L && px$free <= ncol(boot_mat)) boot_mat[, px$free] else rep(b_x, nrow(boot_mat))
                di <- if (pi_term$free > 0L && pi_term$free <= ncol(boot_mat)) boot_mat[, pi_term$free] else rep(b_int, nrow(boot_mat))
                ib <- amos_boot_ci(di, b_int, level = ci_lvl_dec, boot_ci_type = boot_ci_type)
                int_se <- ib$se
                int_z <- ib$z
                int_p <- ib$pvalue
            } else {
                dx <- NULL
                di <- NULL
                int_se <- if (!is.na(var_int) && var_int >= 0) sqrt(var_int) else NA_real_
                int_z <- if (!is.na(int_se) && int_se > 0) b_int / int_se else NA_real_
                int_p <- if (!is.na(int_z)) 2 * stats::pnorm(-abs(int_z)) else NA_real_
            }

            probes <- amos_resolve_w_probes(
                sp = sp, fit = fit, data = data, g = g, df_g_fit = df_g_fit,
                cmat = cmat, mean_lv_g = mean_lv_g, sampstat_g = sampstat_g, has_group = has_group
            )
            w_vals <- probes$w_vals
            lvl_names <- probes$lvl_names
            path_lbl <- paste0(disp_nm(sp$x), " → ", disp_nm(sp$y))
            mod_lbl <- disp_nm(sp$w)

            for (k in seq_along(w_vals)) {
                wv <- w_vals[k]
                slope <- b_x + b_int * wv

                if (use_boot) {
                    sl_draws <- dx + di * wv
                    sb <- amos_boot_ci(sl_draws, slope, level = ci_lvl_dec, boot_ci_type = boot_ci_type)
                    se_val <- sb$se
                    z_val <- sb$z
                    p_val <- sb$pvalue
                    ci_lo <- sb$ci_lower
                    ci_hi <- sb$ci_upper
                    verdict <- if (is.na(ci_lo) || is.na(ci_hi)) {
                        "Unavailable"
                    } else if (ci_lo > 0 || ci_hi < 0) {
                        if (slope >= 0) "Significant (+)" else "Significant (-)"
                    } else {
                        "Not Significant"
                    }
                } else {
                    se_sq <- if (!is.na(var_x) && !is.na(var_int) && !is.na(cov_x_int)) {
                        var_x + (wv^2) * var_int + 2 * wv * cov_x_int
                    } else {
                        NA_real_
                    }
                    se_val <- if (!is.na(se_sq)) sqrt(max(0, se_sq)) else NA_real_
                    z_val <- if (!is.na(se_val) && se_val > 0) slope / se_val else NA_real_
                    p_val <- if (!is.na(z_val)) 2 * stats::pnorm(-abs(z_val)) else NA_real_
                    ci_lo <- if (!is.na(se_val)) slope - z_crit * se_val else NA_real_
                    ci_hi <- if (!is.na(se_val)) slope + z_crit * se_val else NA_real_
                    verdict <- if (is.na(p_val)) {
                        "Unavailable"
                    } else if (p_val < 0.05) {
                        if (slope >= 0) "Significant (+)" else "Significant (-)"
                    } else {
                        "Not Significant"
                    }
                }

                r_idx <- r_idx + 1L
                rows[[r_idx]] <- data.frame(
                    group = g_lbl,
                    mod_index = as.integer(mi),
                    path_label = path_lbl,
                    moderator = mod_lbl,
                    level = lvl_names[k],
                    w_val = wv,
                    slope = slope,
                    se = se_val,
                    z = z_val,
                    pvalue = p_val,
                    ci_lower = ci_lo,
                    ci_upper = ci_hi,
                    int_est = b_int,
                    int_z = int_z,
                    int_p = int_p,
                    verdict = verdict,
                    stringsAsFactors = FALSE
                )
            }
        }
    }

    res <- if (length(rows) == 0L) empty_df else do.call(rbind, rows)
    attr(res, "se_method") <- if (use_boot) "bootstrap" else "delta"
    attr(res, "boot_n") <- if (use_boot) nrow(boot_mat) else 0L
    attr(res, "boot_ci_type") <- boot_ci_type
    res
}

#' Compute Hayes (2015) IMM (1st/2nd stage) and Dual-Stage Model 58 conditional indirect effects
#'
#' Automatically switches to Bootstrap CIs using lavInspect(fit, "boot") draws when present.
#' When the same moderator W moderates both X -> M and M -> Y, reports conditional indirect
#' effects at Low/Mean/High (or binary levels) of W plus the High - Low difference instead of
#' invalid linear IMMs.
#'
#' @param fit Fitted lavaan object
#' @param mod_specs List of moderation metadata objects
#' @param edges_df data.frame of model regressions (columns: from, to)
#' @param ci_level Numeric confidence level (default 95)
#' @param group_labels Optional character vector of group labels
#' @param control_vars Optional character vector of control variable columns to ignore
#' @param exclude_upstream Optional character vector of additional upstream variables (e.g. pure moderators W) to exclude
#' @param data Optional data.frame passed to lavaan (used for exact analysis-sample W probing in Model 58)
#' @param group_var Optional grouping column name
#' @param boot_ci_type Character: "perc", "bca.simple" (BC), or "norm"
#' @param display_map Optional named list mapping internal aliases to display names
#' @return data.frame with group, stage, med_path, moderator, imm, se, z, pvalue, ci_lower, ci_upper, verdict
amos_compute_modmed <- function(
    fit,
    mod_specs,
    edges_df,
    ci_level = 95,
    group_labels = character(0),
    control_vars = character(0),
    exclude_upstream = character(0),
    data = NULL,
    group_var = NULL,
    boot_ci_type = "perc",
    display_map = list()
) {
    empty_df <- data.frame(
        group = character(0), stage = character(0), med_path = character(0),
        moderator = character(0), imm = numeric(0), se = numeric(0),
        z = numeric(0), pvalue = numeric(0), ci_lower = numeric(0),
        ci_upper = numeric(0), verdict = character(0), stringsAsFactors = FALSE
    )

    if (is.null(mod_specs) || length(mod_specs) == 0L || is.null(edges_df) || nrow(edges_df) == 0L) {
        return(empty_df)
    }

    pt <- tryCatch(lavaan::partable(fit), error = function(e) NULL)
    if (is.null(pt) || nrow(pt) == 0L) return(empty_df)
    if (!("group" %in% names(pt))) pt$group <- 1L

    disp_nm <- function(nm) {
        s <- as.character(nm)[1L]
        if (!is.null(display_map) && length(display_map) > 0L && !is.na(s) && (s %in% names(display_map))) {
            return(as.character(display_map[[s]]))
        }
        s
    }

    boot_mat <- if (exists("amos_extract_boot_draws", mode = "function")) amos_extract_boot_draws(fit) else NULL
    use_boot <- !is.null(boot_mat) && exists("amos_boot_ci", mode = "function")

    V <- amos_extract_vcov(fit)
    cov_lv_raw <- tryCatch(lavaan::lavInspect(fit, "cov.lv"), error = function(e) NULL)
    mean_lv_raw <- tryCatch(lavaan::lavInspect(fit, "mean.lv"), error = function(e) NULL)
    sampstat_raw <- tryCatch(lavaan::lavInspect(fit, "sampstat"), error = function(e) NULL)

    ci_lvl_dec <- ci_level / 100
    z_crit <- stats::qnorm(1 - (1 - ci_lvl_dec) / 2)
    groups <- sort(unique(pt$group[pt$group > 0L]))
    if (length(groups) == 0L) groups <- 1L
    n_groups <- length(groups)
    has_multi <- n_groups > 1L || length(group_labels) > 1L

    resolve_grp <- function(g_idx) {
        if (!has_multi) return("")
        if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
        paste0("Group ", g_idx)
    }

    get_g_elem <- function(obj, g) {
        if (is.null(obj)) return(NULL)
        if (is.list(obj) && !is.matrix(obj) && !is.data.frame(obj)) {
            if (all(c("cov") %in% names(obj)) && n_groups == 1L) return(obj)
            if (g >= 1L && g <= length(obj)) return(obj[[g]])
            return(NULL)
        }
        obj
    }

    # Ignore interaction terms when looking for upstream X0 or downstream Y2 mediators
    is_mod_term <- function(nm) grepl("^Mod_(.+_x_.+|int_[0-9]+)$", nm)
    all_exclude_up <- unique(c(as.character(control_vars), as.character(exclude_upstream)))

    get_draws <- function(p_obj) {
        if (p_obj$free > 0L && p_obj$free <= ncol(boot_mat)) {
            boot_mat[, p_obj$free]
        } else {
            rep(p_obj$est, nrow(boot_mat))
        }
    }

    eval_imm <- function(g_lbl, stage_lbl, med_desc, mod_nm, p_a, p_b) {
        if (!isTRUE(p_a$found) || !isTRUE(p_b$found)) return(NULL)
        a <- p_a$est
        b <- p_b$est
        imm <- a * b
        if (use_boot) {
            bc <- amos_boot_ci(get_draws(p_a) * get_draws(p_b), imm, level = ci_lvl_dec, boot_ci_type = boot_ci_type)
            se_val <- bc$se
            z_val <- bc$z
            p_val <- bc$pvalue
            ci_lo <- bc$ci_lower
            ci_hi <- bc$ci_upper
            verdict <- if (is.na(ci_lo) || is.na(ci_hi)) {
                "Unavailable"
            } else if (ci_lo > 0 || ci_hi < 0) {
                "Supported (CI ≠ 0)"
            } else {
                "Not Significant"
            }
        } else {
            cov_ab <- amos_get_cov_vcov(V, p_a$free, p_b$free)
            se_sq <- if (!is.na(p_a$var) && !is.na(p_b$var) && !is.na(cov_ab)) {
                (b^2) * p_a$var + (a^2) * p_b$var + 2 * a * b * cov_ab
            } else {
                NA_real_
            }
            se_val <- if (!is.na(se_sq)) sqrt(max(0, se_sq)) else NA_real_
            z_val <- if (!is.na(se_val) && se_val > 0) imm / se_val else NA_real_
            p_val <- if (!is.na(z_val)) 2 * stats::pnorm(-abs(z_val)) else NA_real_
            ci_lo <- if (!is.na(se_val)) imm - z_crit * se_val else NA_real_
            ci_hi <- if (!is.na(se_val)) imm + z_crit * se_val else NA_real_
            verdict <- if (is.na(p_val)) {
                "Unavailable"
            } else if (p_val < 0.05) {
                "Supported (p < .05)"
            } else {
                "Not Significant"
            }
        }
        data.frame(
            group = g_lbl, stage = stage_lbl, med_path = med_desc,
            moderator = mod_nm, imm = imm, se = se_val, z = z_val,
            pvalue = p_val, ci_lower = ci_lo, ci_upper = ci_hi,
            verdict = verdict, stringsAsFactors = FALSE
        )
    }

    rows <- list()
    r_idx <- 0L
    seen_keys <- character(0)
    dual_keys <- character(0)

    for (g in groups) {
        g_lbl <- resolve_grp(g)
        cmat <- get_g_elem(cov_lv_raw, g)
        mean_lv_g <- get_g_elem(mean_lv_raw, g)
        sampstat_g <- get_g_elem(sampstat_raw, g)
        df_g_fit <- amos_get_group_fit_data(fit, data, g, n_groups, group_var, g_lbl)

        # Fix #5: Detect Dual-Stage Moderated Mediation (Hayes Model 58) where the same W
        # moderates both 1st stage (X -> M) and 2nd stage (M -> Y).
        for (i1 in seq_along(mod_specs)) {
            sp1 <- mod_specs[[i1]]
            for (i2 in seq_along(mod_specs)) {
                if (i1 == i2) next
                sp2 <- mod_specs[[i2]]
                if (!identical(sp1$w, sp2$w) || !identical(sp1$y, sp2$x)) next
                if (identical(sp1$x, sp2$y) || identical(sp1$x, sp1$w) || identical(sp2$y, sp1$w)) next
                if (is_mod_term(sp1$x) || is_mod_term(sp2$y) || (sp1$x %in% all_exclude_up)) next

                d_key <- paste(g, sp1$x, sp1$y, sp2$y, sp1$w, sep = "|||")
                if (d_key %in% dual_keys) next
                dual_keys <- c(dual_keys, d_key)

                p_a1 <- amos_get_param_vcov(pt, V, sp1$y, "~", sp1$x, g)
                p_a3 <- amos_get_param_vcov(pt, V, sp1$y, "~", sp1$int_name, g)
                p_b1 <- amos_get_param_vcov(pt, V, sp2$y, "~", sp2$x, g)
                p_b3 <- amos_get_param_vcov(pt, V, sp2$y, "~", sp2$int_name, g)
                if (!isTRUE(p_a1$found) || !isTRUE(p_a3$found) || !isTRUE(p_b1$found) || !isTRUE(p_b3$found)) {
                    next
                }

                probes <- amos_resolve_w_probes(
                    sp = sp1, fit = fit, data = data, g = g, df_g_fit = df_g_fit,
                    cmat = cmat, mean_lv_g = mean_lv_g, sampstat_g = sampstat_g, has_group = has_multi
                )
                w_vals <- probes$w_vals
                lvl_names <- probes$lvl_names
                med_desc <- paste0(disp_nm(sp1$x), " → ", disp_nm(sp1$y), " → ", disp_nm(sp2$y))
                mod_desc <- disp_nm(sp1$w)

                a1 <- p_a1$est; a3 <- p_a3$est; b1 <- p_b1$est; b3 <- p_b3$est
                grad_fn <- function(wv) c(b1 + b3 * wv, wv * (b1 + b3 * wv), a1 + a3 * wv, wv * (a1 + a3 * wv))

                # Build 4x4 parameter covariance submatrix for exact multivariate Delta SE
                params4 <- list(p_a1, p_a3, p_b1, p_b3)
                S4 <- matrix(0, nrow = 4L, ncol = 4L)
                s4_ok <- TRUE
                for (r_p in 1:4) {
                    for (c_p in 1:4) {
                        cv_val <- amos_get_cov_vcov(V, params4[[r_p]]$free, params4[[c_p]]$free)
                        if (is.na(cv_val)) s4_ok <- FALSE else S4[r_p, c_p] <- cv_val
                    }
                }

                if (use_boot) {
                    da1 <- get_draws(p_a1); da3 <- get_draws(p_a3)
                    db1 <- get_draws(p_b1); db3 <- get_draws(p_b3)
                }

                theta_draws_list <- vector("list", length(w_vals))
                theta_ests <- numeric(length(w_vals))

                for (k in seq_along(w_vals)) {
                    wv <- w_vals[k]
                    th <- (a1 + a3 * wv) * (b1 + b3 * wv)
                    theta_ests[k] <- th
                    if (use_boot) {
                        th_d <- (da1 + da3 * wv) * (db1 + db3 * wv)
                        theta_draws_list[[k]] <- th_d
                        bc <- amos_boot_ci(th_d, th, level = ci_lvl_dec, boot_ci_type = boot_ci_type)
                        se_val <- bc$se; z_val <- bc$z; p_val <- bc$pvalue
                        ci_lo <- bc$ci_lower; ci_hi <- bc$ci_upper
                        verdict <- if (is.na(ci_lo) || is.na(ci_hi)) {
                            "Unavailable"
                        } else if (ci_lo > 0 || ci_hi < 0) {
                            if (th >= 0) "Significant (+)" else "Significant (-)"
                        } else {
                            "Not Significant"
                        }
                    } else {
                        gv <- grad_fn(wv)
                        se_sq <- if (s4_ok) as.numeric(t(gv) %*% S4 %*% gv) else NA_real_
                        se_val <- if (!is.na(se_sq)) sqrt(max(0, se_sq)) else NA_real_
                        z_val <- if (!is.na(se_val) && se_val > 0) th / se_val else NA_real_
                        p_val <- if (!is.na(z_val)) 2 * stats::pnorm(-abs(z_val)) else NA_real_
                        ci_lo <- if (!is.na(se_val)) th - z_crit * se_val else NA_real_
                        ci_hi <- if (!is.na(se_val)) th + z_crit * se_val else NA_real_
                        verdict <- if (is.na(p_val)) {
                            "Unavailable"
                        } else if (p_val < 0.05) {
                            if (th >= 0) "Significant (+)" else "Significant (-)"
                        } else {
                            "Not Significant"
                        }
                    }
                    r_idx <- r_idx + 1L
                    rows[[r_idx]] <- data.frame(
                        group = g_lbl,
                        stage = paste0("Dual-Stage (", lvl_names[k], ")"),
                        med_path = med_desc,
                        moderator = mod_desc,
                        imm = th,
                        se = se_val,
                        z = z_val,
                        pvalue = p_val,
                        ci_lower = ci_lo,
                        ci_upper = ci_hi,
                        verdict = verdict,
                        stringsAsFactors = FALSE
                    )
                }

                # High - Low (or 1 - 0) conditional indirect effect difference test
                if (length(w_vals) >= 2L) {
                    hi_i <- length(w_vals)
                    lo_i <- 1L
                    diff_est <- theta_ests[hi_i] - theta_ests[lo_i]
                    if (use_boot) {
                        diff_d <- theta_draws_list[[hi_i]] - theta_draws_list[[lo_i]]
                        bc_d <- amos_boot_ci(diff_d, diff_est, level = ci_lvl_dec, boot_ci_type = boot_ci_type)
                        se_val <- bc_d$se; z_val <- bc_d$z; p_val <- bc_d$pvalue
                        ci_lo <- bc_d$ci_lower; ci_hi <- bc_d$ci_upper
                        verdict <- if (is.na(ci_lo) || is.na(ci_hi)) {
                            "Unavailable"
                        } else if (ci_lo > 0 || ci_hi < 0) {
                            "Moderated Mediation Supported"
                        } else {
                            "Not Significant"
                        }
                    } else {
                        gd <- grad_fn(w_vals[hi_i]) - grad_fn(w_vals[lo_i])
                        se_sq <- if (s4_ok) as.numeric(t(gd) %*% S4 %*% gd) else NA_real_
                        se_val <- if (!is.na(se_sq)) sqrt(max(0, se_sq)) else NA_real_
                        z_val <- if (!is.na(se_val) && se_val > 0) diff_est / se_val else NA_real_
                        p_val <- if (!is.na(z_val)) 2 * stats::pnorm(-abs(z_val)) else NA_real_
                        ci_lo <- if (!is.na(se_val)) diff_est - z_crit * se_val else NA_real_
                        ci_hi <- if (!is.na(se_val)) diff_est + z_crit * se_val else NA_real_
                        verdict <- if (is.na(p_val)) {
                            "Unavailable"
                        } else if (p_val < 0.05) {
                            "Moderated Mediation Supported"
                        } else {
                            "Not Significant"
                        }
                    }
                    r_idx <- r_idx + 1L
                    rows[[r_idx]] <- data.frame(
                        group = g_lbl,
                        stage = paste0("Dual-Stage: ", probes$diff_label),
                        med_path = med_desc,
                        moderator = mod_desc,
                        imm = diff_est,
                        se = se_val,
                        z = z_val,
                        pvalue = p_val,
                        ci_lower = ci_lo,
                        ci_upper = ci_hi,
                        verdict = verdict,
                        stringsAsFactors = FALSE
                    )
                }
            }
        }

        for (sp in mod_specs) {
            # 1st-stage moderated mediation: X -> M (sp$y = M) moderated by W, followed by M -> Y2
            downstream <- unique(edges_df$to[
                edges_df$from == sp$y &
                edges_df$to != sp$x &
                edges_df$to != sp$w &
                !is_mod_term(edges_df$to)
            ])
            for (y2 in downstream) {
                # Skip linear 1st-stage IMM when this exact quartet is dual-stage (Model 58)
                if (paste(g, sp$x, sp$y, y2, sp$w, sep = "|||") %in% dual_keys) next
                key <- paste("1st", g, sp$x, sp$y, y2, sp$w, sep = "|||")
                if (key %in% seen_keys) next
                seen_keys <- c(seen_keys, key)
                p_int <- amos_get_param_vcov(pt, V, sp$y, "~", sp$int_name, g)
                p_b <- amos_get_param_vcov(pt, V, y2, "~", sp$y, g)
                row_df <- eval_imm(
                    g_lbl, "1st Stage",
                    paste0(disp_nm(sp$x), " → ", disp_nm(sp$y), " → ", disp_nm(y2)),
                    disp_nm(sp$w), p_int, p_b
                )
                if (!is.null(row_df)) {
                    r_idx <- r_idx + 1L
                    rows[[r_idx]] <- row_df
                }
            }

            # 2nd-stage moderated mediation: X0 -> M (sp$x = M), M -> Y (sp$y = Y) moderated by W
            upstream <- unique(edges_df$from[
                edges_df$to == sp$x &
                edges_df$from != sp$y &
                edges_df$from != sp$w &
                !is_mod_term(edges_df$from) &
                !(edges_df$from %in% all_exclude_up)
            ])
            for (x0 in upstream) {
                # Skip linear 2nd-stage IMM when this exact quartet is dual-stage (Model 58)
                if (paste(g, x0, sp$x, sp$y, sp$w, sep = "|||") %in% dual_keys) next
                key <- paste("2nd", g, x0, sp$x, sp$y, sp$w, sep = "|||")
                if (key %in% seen_keys) next
                seen_keys <- c(seen_keys, key)
                p_a <- amos_get_param_vcov(pt, V, sp$x, "~", x0, g)
                p_int <- amos_get_param_vcov(pt, V, sp$y, "~", sp$int_name, g)
                row_df <- eval_imm(
                    g_lbl, "2nd Stage",
                    paste0(disp_nm(x0), " → ", disp_nm(sp$x), " → ", disp_nm(sp$y)),
                    disp_nm(sp$w), p_a, p_int
                )
                if (!is.null(row_df)) {
                    r_idx <- r_idx + 1L
                    rows[[r_idx]] <- row_df
                }
            }
        }
    }

    res <- if (length(rows) == 0L) empty_df else do.call(rbind, rows)
    attr(res, "se_method") <- if (use_boot) "bootstrap" else "delta"
    attr(res, "boot_n") <- if (use_boot) nrow(boot_mat) else 0L
    attr(res, "boot_ci_type") <- boot_ci_type
    attr(res, "has_dual_stage") <- length(dual_keys) > 0L
    res
}

#' Compute Aiken & West / Wen et al. product-of-SDs standardized interaction beta
#'
#' Contrasts lavaan's std.all = B * SD(X*W) / SD(Y) against
#' beta_std = B * SD(X) * SD(W) / SD(Y).
#'
#' @return data.frame(group, label, std_all, beta_aw)
amos_compute_std_interaction <- function(
    fit,
    data,
    mod_specs,
    display_map = list(),
    group_var = NULL,
    group_labels = character(0)
) {
    empty_df <- data.frame(
        group = character(0), label = character(0),
        std_all = numeric(0), beta_aw = numeric(0),
        stringsAsFactors = FALSE
    )
    if (is.null(mod_specs) || length(mod_specs) == 0L) return(empty_df)

    pe <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE), error = function(e) NULL)
    if (is.null(pe) || nrow(pe) == 0L) return(empty_df)
    if (!("group" %in% names(pe))) pe$group <- 1L

    disp_nm <- function(nm) {
        s <- as.character(nm)[1L]
        if (!is.null(display_map) && length(display_map) > 0L && !is.na(s) && (s %in% names(display_map))) {
            return(as.character(display_map[[s]]))
        }
        s
    }

    cov_lv_raw <- tryCatch(lavaan::lavInspect(fit, "cov.lv"), error = function(e) NULL)
    cov_ov_raw <- tryCatch(lavaan::lavInspect(fit, "cov.ov"), error = function(e) NULL)
    groups <- sort(unique(pe$group[pe$group > 0L]))
    if (length(groups) == 0L) groups <- 1L
    n_groups <- length(groups)
    has_group <- !is.null(group_var) && nzchar(as.character(group_var)) && (group_var %in% names(data))

    get_mat <- function(obj, g) {
        if (is.null(obj)) return(NULL)
        if (is.list(obj) && !is.matrix(obj)) {
            if (g >= 1L && g <= length(obj)) return(obj[[g]])
            return(NULL)
        }
        if (is.matrix(obj)) return(obj)
        NULL
    }
    get_sd <- function(nm, cmat_lv, cmat_ov, df_g) {
        if (is.matrix(cmat_lv) && (nm %in% rownames(cmat_lv))) {
            vv <- as.numeric(cmat_lv[nm, nm])
            if (is.finite(vv) && vv > 0) return(sqrt(vv))
        }
        if (is.matrix(cmat_ov) && (nm %in% rownames(cmat_ov))) {
            vv <- as.numeric(cmat_ov[nm, nm])
            if (is.finite(vv) && vv > 0) return(sqrt(vv))
        }
        if (!is.null(df_g) && (nm %in% names(df_g))) {
            s <- stats::sd(suppressWarnings(as.numeric(df_g[[nm]])), na.rm = TRUE)
            if (is.finite(s) && s > 0) return(s)
        }
        NA_real_
    }

    rows <- list()
    r_idx <- 0L
    for (g in groups) {
        g_lbl <- if (!has_group) "" else if (g <= length(group_labels)) group_labels[g] else paste0("Group ", g)
        cmat_lv <- get_mat(cov_lv_raw, g)
        cmat_ov <- get_mat(cov_ov_raw, g)
        df_g <- amos_get_group_fit_data(fit, data, g, n_groups, group_var, g_lbl)
        for (sp in mod_specs) {
            rr <- pe[pe$group == g & pe$op == "~" & pe$lhs == sp$y & pe$rhs == sp$int_name, , drop = FALSE]
            if (nrow(rr) == 0L) next
            b_int <- as.numeric(rr$est[1L])
            std_a <- as.numeric(rr$std.all[1L])
            sd_x <- get_sd(sp$x, cmat_lv, cmat_ov, df_g)
            sd_w <- get_sd(sp$w, cmat_lv, cmat_ov, df_g)
            sd_y <- get_sd(sp$y, cmat_lv, cmat_ov, df_g)
            beta_aw <- if (all(is.finite(c(b_int, sd_x, sd_w, sd_y))) && sd_y > 0) {
                b_int * sd_x * sd_w / sd_y
            } else {
                NA_real_
            }
            r_idx <- r_idx + 1L
            rows[[r_idx]] <- data.frame(
                group = g_lbl,
                label = paste0(disp_nm(sp$x), " × ", disp_nm(sp$w), " → ", disp_nm(sp$y)),
                std_all = std_a,
                beta_aw = beta_aw,
                stringsAsFactors = FALSE
            )
        }
    }
    if (length(rows) == 0L) return(empty_df)
    do.call(rbind, rows)
}

#' Render pure-R `grid` Simple Slopes Interaction Plot
#'
#' @param state List(x, y, w, group_label, b_w, int_est, int_z, int_p, sd_x, slopes_df, centered, x_mean, se_method)
amos_render_moderation_plot <- function(state) {
    grid::grid.newpage()
    grid::grid.rect(gp = grid::gpar(fill = "#FFFFFF", col = NA))

    if (is.null(state) || is.null(state$slopes_df) || nrow(state$slopes_df) == 0L) {
        grid::grid.text(
            "Add at least one moderation entry (X → Y moderated by W) to display the Simple Slopes Interaction Plot.",
            gp = grid::gpar(col = "#475569", fontsize = 11)
        )
        return(invisible(NULL))
    }

    sl <- state$slopes_df
    sd_x <- if (!is.null(state$sd_x) && is.finite(state$sd_x) && state$sd_x > 0) state$sd_x else 1.0
    b_w <- if (!is.null(state$b_w) && is.finite(state$b_w)) state$b_w else 0.0
    is_centered <- if (is.null(state$centered)) TRUE else isTRUE(state$centered)
    x_mean_disp <- if (!is_centered && !is.null(state$x_mean) && is.finite(state$x_mean)) state$x_mean else 0.0

    xs <- c(-sd_x, sd_x)
    x_ticks <- c(-sd_x, 0, sd_x)
    x_tick_labels <- if (is_centered) {
        c(
            sprintf("-1 SD\n(%.2f)", -sd_x),
            "Mean\n(0.00)",
            sprintf("+1 SD\n(%.2f)", sd_x)
        )
    } else {
        c(
            sprintf("-1 SD\n(%.2f)", x_mean_disp - sd_x),
            sprintf("Mean\n(%.2f)", x_mean_disp),
            sprintf("+1 SD\n(%.2f)", x_mean_disp + sd_x)
        )
    }

    # Relative predicted Outcome Y across X levels for each moderator line
    line_ys <- lapply(seq_len(nrow(sl)), function(i) {
        b_w * sl$w_val[i] + sl$slope[i] * xs
    })
    all_y <- unlist(line_ys, use.names = FALSE)
    y_min <- min(all_y, na.rm = TRUE)
    y_max <- max(all_y, na.rm = TRUE)
    span <- max(0.2, y_max - y_min)
    y_pad <- span * 0.22
    y_lo <- y_min - y_pad
    y_hi <- y_max + y_pad

    # Title & interaction test subtitle
    title_str <- paste0("Simple Slopes: ", state$x, " → ", state$y, " moderated by ", state$w)
    if (!is.null(state$group_label) && nzchar(state$group_label)) {
        title_str <- paste0(title_str, " [", state$group_label, "]")
    }
    p_str <- if (is.na(state$int_p)) {
        "p = NA"
    } else if (state$int_p < 0.001) {
        "p < .001"
    } else {
        sprintf("p = %.3f", state$int_p)
    }
    sub_str <- sprintf(
        "Interaction (%s × %s): B = %.3f, z = %.2f, %s",
        state$x, state$w, state$int_est, state$int_z, p_str
    )

    grid::grid.text(
        label = title_str,
        x = grid::unit(0.5, "npc"), y = grid::unit(0.945, "npc"),
        gp = grid::gpar(col = "#0F172A", fontsize = 11.5, fontface = "bold")
    )
    grid::grid.text(
        label = sub_str,
        x = grid::unit(0.5, "npc"), y = grid::unit(0.895, "npc"),
        gp = grid::gpar(col = if (!is.na(state$int_p) && state$int_p < 0.05) "#0F766E" else "#64748B", fontsize = 9.2)
    )

    # Plot panel viewport
    vp <- grid::viewport(
        x = grid::unit(0.53, "npc"), y = grid::unit(0.49, "npc"),
        width = grid::unit(0.76, "npc"), height = grid::unit(0.62, "npc"),
        xscale = c(-sd_x * 1.15, sd_x * 1.15),
        yscale = c(y_lo, y_hi)
    )
    grid::pushViewport(vp)

    # Subtle horizontal gridlines
    y_breaks <- pretty(c(y_lo, y_hi), n = 5L)
    y_breaks <- y_breaks[y_breaks >= y_lo & y_breaks <= y_hi]
    for (yb in y_breaks) {
        grid::grid.lines(
            x = grid::unit(c(0, 1), "npc"),
            y = grid::unit(yb, "native"),
            gp = grid::gpar(col = "#E2E8F0", lwd = 0.8)
        )
    }

    # Plot border & axes
    grid::grid.lines(x = grid::unit(c(0, 1), "npc"), y = grid::unit(c(0, 0), "npc"), gp = grid::gpar(col = "#334155", lwd = 1.2))
    grid::grid.lines(x = grid::unit(c(0, 0), "npc"), y = grid::unit(c(0, 1), "npc"), gp = grid::gpar(col = "#334155", lwd = 1.2))

    # Y ticks & labels
    for (yb in y_breaks) {
        grid::grid.lines(x = grid::unit(c(-0.015, 0), "npc"), y = grid::unit(yb, "native"), gp = grid::gpar(col = "#334155", lwd = 1.0))
        grid::grid.text(
            label = sprintf("%.2f", yb),
            x = grid::unit(-0.025, "npc"), y = grid::unit(yb, "native"),
            just = c("right", "center"),
            gp = grid::gpar(col = "#334155", fontsize = 8.2)
        )
    }

    # X ticks & labels
    for (i in seq_along(x_ticks)) {
        xt <- x_ticks[i]
        grid::grid.lines(x = grid::unit(xt, "native"), y = grid::unit(c(-0.02, 0), "npc"), gp = grid::gpar(col = "#334155", lwd = 1.0))
        grid::grid.text(
            label = x_tick_labels[i],
            x = grid::unit(xt, "native"), y = grid::unit(-0.055, "npc"),
            just = c("center", "top"),
            gp = grid::gpar(col = "#334155", fontsize = 8.2)
        )
    }

    # Axis titles
    x_axis_lbl <- if (is_centered) {
        paste0("Predictor: ", state$x, " (centered)")
    } else {
        paste0("Predictor: ", state$x)
    }
    grid::grid.text(
        label = x_axis_lbl,
        x = grid::unit(0.5, "npc"), y = grid::unit(-0.175, "npc"),
        gp = grid::gpar(col = "#0F172A", fontsize = 9.5, fontface = "bold")
    )
    grid::grid.text(
        label = paste0("Predicted ", state$y, " (relative)"),
        x = grid::unit(-0.13, "npc"), y = grid::unit(0.5, "npc"),
        rot = 90,
        gp = grid::gpar(col = "#0F172A", fontsize = 9.5, fontface = "bold")
    )

    # Colorblind-friendly palette (dashed blue, solid slate, solid teal/red)
    cols <- c("#2563EB", "#475569", "#0F766E")
    ltys <- c("dashed", "solid", "solid")
    pchs <- c(15L, 16L, 17L)
    if (nrow(sl) == 2L) {
        cols <- c("#2563EB", "#DC2626")
        ltys <- c("dashed", "solid")
        pchs <- c(15L, 17L)
    }

    stars_fn <- function(p) {
        if (is.na(p)) return("")
        if (p < 0.001) return("***")
        if (p < 0.01) return("**")
        if (p < 0.05) return("*")
        " (n.s.)"
    }

    for (i in seq_len(nrow(sl))) {
        yv <- line_ys[[i]]
        ci_idx <- ((i - 1L) %% length(cols)) + 1L
        grid::grid.lines(
            x = grid::unit(xs, "native"),
            y = grid::unit(yv, "native"),
            gp = grid::gpar(col = cols[ci_idx], lwd = 2.4, lty = ltys[ci_idx])
        )
        grid::grid.points(
            x = grid::unit(xs, "native"),
            y = grid::unit(yv, "native"),
            pch = pchs[ci_idx],
            size = grid::unit(0.18, "inches"),
            gp = grid::gpar(col = cols[ci_idx], fill = cols[ci_idx])
        )
    }

    # Legend box (top-left inside plot area, dynamically sized so binary labels never clip)
    leg_labels <- vapply(seq_len(nrow(sl)), function(i) {
        sprintf("%s: B = %.2f%s", sl$level[i], sl$slope[i], stars_fn(sl$pvalue[i]))
    }, character(1))
    max_chars <- max(nchar(leg_labels), 12L)
    box_w <- min(0.92, max(0.38, 0.12 + max_chars * 0.0145))

    leg_x <- 0.03
    leg_y_start <- 0.94
    leg_step <- 0.075
    box_h <- nrow(sl) * leg_step + 0.04
    grid::grid.rect(
        x = grid::unit(leg_x, "npc"), y = grid::unit(leg_y_start + 0.02, "npc"),
        width = grid::unit(box_w, "npc"), height = grid::unit(box_h, "npc"),
        just = c("left", "top"),
        gp = grid::gpar(fill = "#FFFFFF", col = "#CBD5E1", lwd = 0.9)
    )
    for (i in seq_len(nrow(sl))) {
        ci_idx <- ((i - 1L) %% length(cols)) + 1L
        ly <- leg_y_start - (i - 1L) * leg_step - 0.018
        grid::grid.lines(
            x = grid::unit(c(leg_x + 0.02, leg_x + 0.08), "npc"),
            y = grid::unit(c(ly, ly), "npc"),
            gp = grid::gpar(col = cols[ci_idx], lwd = 2.2, lty = ltys[ci_idx])
        )
        grid::grid.text(
            label = leg_labels[i],
            x = grid::unit(leg_x + 0.10, "npc"), y = grid::unit(ly, "npc"),
            just = c("left", "center"),
            gp = grid::gpar(col = "#0F172A", fontsize = 8.0)
        )
    }

    grid::popViewport()

    se_note_lbl <- if (!is.null(state$se_method) && identical(state$se_method, "bootstrap")) {
        "Bootstrap simple slopes"
    } else {
        "Delta-method simple slopes"
    }
    grid::grid.text(
        label = paste0("* p < .05, ** p < .01, *** p < .001  |  n.s. = not significant (", se_note_lbl, ")"),
        x = grid::unit(0.96, "npc"), y = grid::unit(0.02, "npc"),
        just = c("right", "bottom"),
        gp = grid::gpar(col = "#64748B", fontsize = 7.4)
    )

    invisible(TRUE)
}
