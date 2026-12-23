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
amos_center_vec <- function(x, do_center = TRUE) {
    xn <- suppressWarnings(as.numeric(x))
    mu <- mean(xn, na.rm = TRUE)
    sd_val <- stats::sd(xn, na.rm = TRUE)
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
amos_make_product <- function(x, y, do_center = TRUE) {
    xc <- amos_center_vec(x, do_center = do_center)$x
    yc <- amos_center_vec(y, do_center = do_center)$x
    prod_raw <- xc * yc
    if (isTRUE(do_center)) {
        mu_p <- mean(prod_raw, na.rm = TRUE)
        if (is.finite(mu_p)) prod_raw <- prod_raw - mu_p
    }
    prod_raw
}

#' Prepare data, augmented factors, augmented paths, and moderation metadata
#' from user-friendly (predictor, outcome, moderator) triples.
#'
#' @param data data.frame
#' @param factors List of factor definitions: list(list(label="F1", vars=c(...)), ...)
#' @param paths List of structural paths: list(list(from="X", to="Y", label=""), ...)
#' @param moderations List of moderations: list(list(predictor="X", outcome="Y", moderator="W"), ...)
#' @param mod_method Character: "double_mean" or "composite"
#' @param center Logical: whether to mean-center / double-mean-center
#' @return List(data, factors, paths, mod_specs, mod_display_map, mod_ws, notes)
amos_prepare_moderation <- function(
    data,
    factors = list(),
    paths = list(),
    moderations = list(),
    mod_method = "double_mean",
    center = TRUE
) {
    df <- as.data.frame(data)
    factors_aug <- if (is.null(factors)) list() else factors
    paths_aug <- if (is.null(paths)) list() else paths
    mod_specs <- list()
    mod_display_map <- list()
    mod_notes <- character(0)

    if (is.null(moderations) || length(moderations) == 0L) {
        return(list(
            data = df,
            factors = factors_aug,
            paths = paths_aug,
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
        if (!(nm %in% names(df))) {
            return(list(ok = FALSE, note = paste0(role_label, " '", nm, "' was not found in the dataset.")))
        }
        raw <- df[[nm]]
        is_binary <- FALSE
        lvls <- character(0)
        if (is.factor(raw) || is.character(raw) || is.logical(raw)) {
            non_na <- unique(as.character(raw[!is.na(raw)]))
            lvls <- if (is.factor(raw)) levels(droplevels(raw)) else sort(non_na)
            if (length(lvls) < 2L) {
                return(list(ok = FALSE, note = paste0(role_label, " '", nm, "' has fewer than 2 categories; skipped.")))
            }
            if (length(lvls) > 2L) {
                return(list(
                    ok = FALSE,
                    note = paste0(
                        role_label, " '", nm, "' has ", length(lvls),
                        " categories. For 3+ category moderators, please drag '", nm,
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

        mu_raw <- mean(num_raw, na.rm = TRUE)
        sd_raw <- stats::sd(num_raw, na.rm = TRUE)
        if (!is.finite(mu_raw)) mu_raw <- 0
        if (!is.finite(sd_raw) || sd_raw <= 0) {
            return(list(ok = FALSE, note = paste0(role_label, " '", nm, "' has zero variance; skipped.")))
        }

        # Store raw-scale dummy/numeric values in df[[nm]] (keeping centering clean in centered copy)
        centered_vals <- if (isTRUE(center)) num_raw - mu_raw else num_raw
        # For obs x obs or interaction modeling: replace column with numeric (and centered if requested)
        # Keep uncentered column only if user disabled centering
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
        if (identical(x, y) || identical(w, y) || identical(x, w)) {
            mod_notes <- c(mod_notes, paste0(
                "Skipped invalid moderation triple (", x, " → ", y, " by ", w, "): variables must be distinct."
            ))
            next
        }

        # Specific guard for second-order latent factors as predictor/moderator
        if (x %in% second_order_latents) {
            mod_notes <- c(mod_notes, paste0(
                "Moderation skipped: Predictor '", x,
                "' is a second-order latent factor, which is not yet supported as a moderation predictor. Use a first-order latent factor or observed variable."
            ))
            next
        }
        if (w %in% second_order_latents) {
            mod_notes <- c(mod_notes, paste0(
                "Moderation skipped: Moderator '", w,
                "' is a second-order latent factor, which is not yet supported as a moderator. Use a first-order latent factor or observed variable."
            ))
            next
        }

        x_is_lat <- x %in% names(latent_map)
        w_is_lat <- w %in% names(latent_map)
        y_is_lat <- y %in% all_latent_names

        # Validate X, W, and Y exist either as latent factor or dataset column
        if (!x_is_lat && !(x %in% names(df))) {
            mod_notes <- c(mod_notes, paste0("Moderation skipped: Predictor '", x, "' not found as a latent factor or data column."))
            next
        }
        if (!w_is_lat && !(w %in% names(df))) {
            mod_notes <- c(mod_notes, paste0("Moderation skipped: Moderator '", w, "' not found as a latent factor or data column."))
            next
        }
        if (!y_is_lat && !(y %in% names(df))) {
            mod_notes <- c(mod_notes, paste0("Moderation skipped: Outcome '", y, "' not found as a latent factor or data column."))
            next
        }

        pair_key <- paste0(x, "|||", w)
        disp_label <- paste0(x, " × ", w)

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
                    "Binary moderator '", w, "' auto-coded as 0 = ", w_info$levels[1L],
                    ", 1 = ", w_info$levels[2L],
                    if (isTRUE(center)) " (mean-centered)." else "."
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

        # Pre-compute centered composite scores if needed
        compute_comp <- function(inds) {
            sub_df <- as.data.frame(lapply(df[, inds, drop = FALSE], function(col) {
                if (requireNamespace("jmvcore", quietly = TRUE)) jmvcore::toNumeric(col) else suppressWarnings(as.numeric(col))
            }))
            rm_vals <- rowMeans(sub_df, na.rm = TRUE)
            rm_vals[is.nan(rm_vals)] <- NA_real_
            amos_center_vec(rm_vals, do_center = isTRUE(center))
        }

        if (!x_is_lat && !w_is_lat) {
            # Case 1: Observed X x Observed W
            df[[int_name]] <- amos_make_product(x_info$raw_vals, w_info$raw_vals, do_center = isTRUE(center))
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
                    df[[pc]] <- amos_make_product(df[[inds_x[j]]], w_info$raw_vals, do_center = isTRUE(center))
                    p_cols[j] <- pc
                }
                factors_aug[[length(factors_aug) + 1L]] <- list(label = int_name, vars = p_cols)
                int_is_lat <- TRUE
            } else {
                df[[int_name]] <- amos_make_product(x_comp$x, w_info$raw_vals, do_center = isTRUE(center))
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
                    df[[pc]] <- amos_make_product(x_info$raw_vals, df[[inds_w[j]]], do_center = isTRUE(center))
                    p_cols[j] <- pc
                }
                factors_aug[[length(factors_aug) + 1L]] <- list(label = int_name, vars = p_cols)
                int_is_lat <- TRUE
            } else {
                df[[int_name]] <- amos_make_product(x_info$raw_vals, w_comp$x, do_center = isTRUE(center))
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
                    df[[pc]] <- amos_make_product(df[[rx[j]]], df[[rw[j]]], do_center = isTRUE(center))
                    p_cols[j] <- pc
                }
                factors_aug[[length(factors_aug) + 1L]] <- list(label = int_name, vars = p_cols)
                int_is_lat <- TRUE
            } else {
                df[[int_name]] <- amos_make_product(x_comp$x, w_comp$x, do_center = isTRUE(center))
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

    mod_ws <- if (length(mod_specs) > 0L) {
        unique(vapply(mod_specs, function(s) s$w, character(1)))
    } else {
        character(0)
    }

    list(
        data = df,
        factors = factors_aug,
        paths = paths_aug,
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

#' Compute Delta-Method Simple Slopes for all specified moderations
#'
#' @param fit Fitted lavaan object
#' @param data data.frame returned by amos_prepare_moderation()
#' @param mod_specs List of moderation metadata objects
#' @param ci_level Numeric confidence level (default 95)
#' @param group_var Optional grouping column name
#' @param group_labels Optional character vector of group labels
#' @return data.frame of simple slopes
amos_compute_simple_slopes <- function(
    fit,
    data,
    mod_specs,
    ci_level = 95,
    group_var = NULL,
    group_labels = character(0)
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

    V <- amos_extract_vcov(fit)
    cov_lv_raw <- tryCatch(lavaan::lavInspect(fit, "cov.lv"), error = function(e) NULL)

    z_crit <- stats::qnorm(1 - (1 - ci_level / 100) / 2)
    has_group <- !is.null(group_var) && nzchar(as.character(group_var)) && (group_var %in% names(data))
    groups <- sort(unique(pt$group[pt$group > 0L]))
    if (length(groups) == 0L) groups <- 1L

    resolve_grp <- function(g_idx) {
        if (!has_group) return("")
        if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
        paste0("Group ", g_idx)
    }

    rows <- list()
    r_idx <- 0L

    for (g in groups) {
        g_lbl <- resolve_grp(g)
        cmat <- if (is.list(cov_lv_raw)) {
            if (g <= length(cov_lv_raw)) cov_lv_raw[[g]] else NULL
        } else {
            cov_lv_raw
        }

        if (has_group && nzchar(g_lbl)) {
            df_g <- data[!is.na(data[[group_var]]) & as.character(data[[group_var]]) == g_lbl, , drop = FALSE]
        } else {
            df_g <- data
        }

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

            int_se <- if (!is.na(var_int) && var_int >= 0) sqrt(var_int) else NA_real_
            int_z <- if (!is.na(int_se) && int_se > 0) b_int / int_se else NA_real_
            int_p <- if (!is.na(int_z)) 2 * stats::pnorm(-abs(int_z)) else NA_real_

            # Determine probing values matching the exact scale used in interaction construction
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
            } else {
                sd_w <- NA_real_
                if (isTRUE(sp$w_is_lat) && isTRUE(sp$int_is_lat) && is.matrix(cmat) && (sp$w %in% rownames(cmat))) {
                    v_w <- as.numeric(cmat[sp$w, sp$w])
                    if (is.finite(v_w) && v_w > 0) sd_w <- sqrt(v_w)
                } else if (isTRUE(sp$w_is_lat) && is.finite(sp$w_comp_sd) && sp$w_comp_sd > 0) {
                    sd_w <- sp$w_comp_sd
                } else if (sp$w %in% names(df_g)) {
                    sd_w <- stats::sd(suppressWarnings(as.numeric(df_g[[sp$w]])), na.rm = TRUE)
                }
                if (!is.finite(sd_w) || sd_w <= 0) {
                    sd_w <- if (is.finite(sp$w_sd_raw) && sp$w_sd_raw > 0) sp$w_sd_raw else 1.0
                }
                w_center <- if (isTRUE(sp$centered) || isTRUE(sp$w_is_lat)) {
                    0.0
                } else if (sp$w %in% names(df_g)) {
                    mu_g <- mean(suppressWarnings(as.numeric(df_g[[sp$w]])), na.rm = TRUE)
                    if (is.finite(mu_g)) mu_g else 0.0
                } else {
                    0.0
                }
                w_vals <- c(w_center - sd_w, w_center, w_center + sd_w)
                lvl_names <- c("Low (-1 SD)", "Mean (0 SD)", "High (+1 SD)")
            }

            path_lbl <- paste0(sp$x, " → ", sp$y)
            for (k in seq_along(w_vals)) {
                wv <- w_vals[k]
                slope <- b_x + b_int * wv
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

                r_idx <- r_idx + 1L
                rows[[r_idx]] <- data.frame(
                    group = g_lbl,
                    mod_index = as.integer(mi),
                    path_label = path_lbl,
                    moderator = sp$w,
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

    if (length(rows) == 0L) return(empty_df)
    do.call(rbind, rows)
}

#' Compute Hayes (2015) Index of Moderated Mediation (IMM) for 1st- and 2nd-stage paths
#'
#' @param fit Fitted lavaan object
#' @param mod_specs List of moderation metadata objects
#' @param edges_df data.frame of model regressions (columns: from, to)
#' @param ci_level Numeric confidence level (default 95)
#' @param group_labels Optional character vector of group labels
#' @param control_vars Optional character vector of control variable columns to ignore
#' @param exclude_upstream Optional character vector of additional upstream variables (e.g. pure moderators W) to exclude from 2nd-stage IMM
#' @return data.frame with group, stage, med_path, moderator, imm, se, z, pvalue, ci_lower, ci_upper, verdict
amos_compute_modmed <- function(
    fit,
    mod_specs,
    edges_df,
    ci_level = 95,
    group_labels = character(0),
    control_vars = character(0),
    exclude_upstream = character(0)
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

    V <- amos_extract_vcov(fit)
    z_crit <- stats::qnorm(1 - (1 - ci_level / 100) / 2)
    groups <- sort(unique(pt$group[pt$group > 0L]))
    if (length(groups) == 0L) groups <- 1L
    has_multi <- length(groups) > 1L || length(group_labels) > 1L

    resolve_grp <- function(g_idx) {
        if (!has_multi) return("")
        if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
        paste0("Group ", g_idx)
    }

    # Ignore interaction terms when looking for upstream X0 or downstream Y2 mediators
    is_mod_term <- function(nm) grepl("^Mod_(.+_x_.+|int_[0-9]+)$", nm)
    all_exclude_up <- unique(c(as.character(control_vars), as.character(exclude_upstream)))

    eval_imm <- function(g_lbl, stage_lbl, med_desc, mod_nm, p_a, p_b) {
        if (!isTRUE(p_a$found) || !isTRUE(p_b$found)) return(NULL)
        a <- p_a$est
        b <- p_b$est
        imm <- a * b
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

    for (g in groups) {
        g_lbl <- resolve_grp(g)
        for (sp in mod_specs) {
            # 1st-stage moderated mediation: X -> M (sp$y = M) moderated by W, followed by M -> Y2
            downstream <- unique(edges_df$to[
                edges_df$from == sp$y &
                edges_df$to != sp$x &
                edges_df$to != sp$w &
                !is_mod_term(edges_df$to)
            ])
            for (y2 in downstream) {
                key <- paste("1st", g, sp$x, sp$y, y2, sp$w, sep = "|||")
                if (key %in% seen_keys) next
                seen_keys <- c(seen_keys, key)
                p_int <- amos_get_param_vcov(pt, V, sp$y, "~", sp$int_name, g)
                p_b <- amos_get_param_vcov(pt, V, y2, "~", sp$y, g)
                row_df <- eval_imm(
                    g_lbl, "1st Stage",
                    paste0(sp$x, " → ", sp$y, " → ", y2),
                    sp$w, p_int, p_b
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
                key <- paste("2nd", g, x0, sp$x, sp$y, sp$w, sep = "|||")
                if (key %in% seen_keys) next
                seen_keys <- c(seen_keys, key)
                p_a <- amos_get_param_vcov(pt, V, sp$x, "~", x0, g)
                p_int <- amos_get_param_vcov(pt, V, sp$y, "~", sp$int_name, g)
                row_df <- eval_imm(
                    g_lbl, "2nd Stage",
                    paste0(x0, " → ", sp$x, " → ", sp$y),
                    sp$w, p_a, p_int
                )
                if (!is.null(row_df)) {
                    r_idx <- r_idx + 1L
                    rows[[r_idx]] <- row_df
                }
            }
        }
    }

    if (length(rows) == 0L) return(empty_df)
    do.call(rbind, rows)
}

#' Render pure-R `grid` Simple Slopes Interaction Plot
#'
#' @param state List(x, y, w, group_label, b_w, int_est, int_z, int_p, sd_x, slopes_df, centered, x_mean)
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

    grid::grid.text(
        label = "* p < .05, ** p < .01, *** p < .001  |  n.s. = not significant (Delta-method simple slopes)",
        x = grid::unit(0.96, "npc"), y = grid::unit(0.02, "npc"),
        just = c("right", "bottom"),
        gp = grid::gpar(col = "#64748B", fontsize = 7.4)
    )

    invisible(TRUE)
}
