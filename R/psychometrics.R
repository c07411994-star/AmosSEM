# ==============================================================================
# easySEM: Pure-R Psychometrics, Diagnostics, Mediation & APA 7th Summary
# Zero extra dependencies beyond `lavaan` and base `stats`.
# Covers:
#   - Reliability & Convergent Validity: Cronbach's alpha, CR (Raykov's omega),
#     AVE, sqrt(AVE)
#   - Discriminant Validity: Fornell-Larcker criterion & HTMT ratio
#   - Univariate & Multivariate Normality: AMOS-style skew/kurt c.r. & Mardia
#   - Multivariate Outliers: Mahalanobis d^2 with p1 & order-statistic p2
#   - Local Misfit Diagnostics: Correlation & standardized residual pairs
#   - Mediation Classification: Zhao, Lynch, & Chen (2010) + % Mediated
#   - APA 7th Style Copy-Ready Results Summary
# ==============================================================================

#' Compute first-order factor reliability & convergent validity (alpha, CR, AVE)
#'
#' @param fit Fitted lavaan object
#' @param data data.frame containing observed variables (and optional group_var)
#' @param group_var Optional character scalar grouping column name
#' @param group_labels Optional character vector of group labels
#' @return data.frame with columns group, latent, n_items, alpha, cr, ave, sqrt_ave, verdict
amos_compute_reliability <- function(fit, data, group_var = NULL, group_labels = character(0)) {
    empty_df <- data.frame(
        group = character(0),
        latent = character(0),
        n_items = integer(0),
        alpha = numeric(0),
        cr = numeric(0),
        ave = numeric(0),
        sqrt_ave = numeric(0),
        verdict = character(0),
        stringsAsFactors = FALSE
    )

    pe <- tryCatch(
        lavaan::parameterEstimates(fit, standardized = TRUE),
        error = function(e) NULL
    )
    if (is.null(pe) || nrow(pe) == 0L) return(empty_df)
    if (!("group" %in% names(pe))) pe$group <- 1L

    load_all <- pe[pe$op == "=~", , drop = FALSE]
    if (nrow(load_all) == 0L) return(empty_df)

    all_latents <- unique(load_all$lhs)
    # First-order loadings: rhs is observed (not another latent); exclude synthetic interaction latents
    load_fo <- load_all[!(load_all$rhs %in% all_latents) & !grepl("^Mod_(.+_x_.+|int_[0-9]+)$", load_all$lhs), , drop = FALSE]
    if (nrow(load_fo) == 0L) return(empty_df)

    has_group <- !is.null(group_var) && nzchar(as.character(group_var)) && (group_var %in% names(data))
    groups <- sort(unique(load_fo$group))

    resolve_grp <- function(g_idx) {
        if (!has_group) return("")
        if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
        paste0("Group ", g_idx)
    }

    rows <- list()
    row_idx <- 0L

    for (g in groups) {
        g_lbl <- resolve_grp(g)
        pe_g <- pe[pe$group == g, , drop = FALSE]
        ld_g <- load_fo[load_fo$group == g, , drop = FALSE]
        lat_names <- unique(ld_g$lhs)

        if (has_group && nzchar(g_lbl)) {
            df_g <- data[!is.na(data[[group_var]]) & as.character(data[[group_var]]) == g_lbl, , drop = FALSE]
        } else {
            df_g <- data
        }

        for (lv in lat_names) {
            sub <- ld_g[ld_g$lhs == lv, , drop = FALSE]
            inds <- unique(sub$rhs)
            k <- length(inds)
            if (k < 1L) next

            # Standardized loadings (std.all)
            lam <- vapply(inds, function(ind) {
                idx <- match(ind, sub$rhs)
                if (is.na(idx)) NA_real_ else as.numeric(sub$std.all[idx])
            }, numeric(1))

            # Standardized residual variances (theta_ii)
            theta_diag <- vapply(inds, function(ind) {
                rr <- pe_g[pe_g$op == "~~" & pe_g$lhs == ind & pe_g$rhs == ind, , drop = FALSE]
                if (nrow(rr) > 0L && !is.na(rr$std.all[1L])) {
                    as.numeric(rr$std.all[1L])
                } else {
                    # Fallback if not listed: 1 - lambda^2
                    idx <- match(ind, inds)
                    if (!is.na(lam[idx])) max(0, 1 - lam[idx]^2) else NA_real_
                }
            }, numeric(1))

            # Within-factor standardized residual covariances (2 * sum_{i<j} theta_ij)
            err_cov_sum <- 0
            if (k >= 2L) {
                cv_g <- pe_g[pe_g$op == "~~" & pe_g$lhs != pe_g$rhs &
                             (pe_g$lhs %in% inds) & (pe_g$rhs %in% inds), , drop = FALSE]
                if (nrow(cv_g) > 0L) {
                    # Deduplicate unordered pairs defensively
                    seen_pairs <- character(0)
                    for (ci in seq_len(nrow(cv_g))) {
                        a <- cv_g$lhs[ci]
                        b <- cv_g$rhs[ci]
                        key <- paste(sort(c(a, b)), collapse = "|||")
                        if (key %in% seen_pairs) next
                        seen_pairs <- c(seen_pairs, key)
                        val <- as.numeric(cv_g$std.all[ci])
                        if (!is.na(val)) err_cov_sum <- err_cov_sum + 2 * val
                    }
                }
            }

            cr <- NA_real_
            ave <- NA_real_
            sqrt_ave <- NA_real_
            if (all(!is.na(lam)) && all(!is.na(theta_diag))) {
                sum_l <- sum(lam)
                sum_l2 <- sum(lam^2)
                sum_t <- sum(theta_diag)
                denom_cr <- sum_l^2 + sum_t + err_cov_sum
                denom_ave <- sum_l2 + sum_t
                if (denom_cr > 0) cr <- sum_l^2 / denom_cr
                if (denom_ave > 0) {
                    ave <- sum_l2 / denom_ave
                    sqrt_ave <- sqrt(max(0, ave))
                }
            }

            # Cronbach's alpha from observed pairwise covariance matrix
            alpha_val <- NA_real_
            present_inds <- inds[inds %in% names(df_g)]
            if (k >= 2L && length(present_inds) == k) {
                x_mat <- as.data.frame(lapply(df_g[, present_inds, drop = FALSE], function(col) {
                    suppressWarnings(as.numeric(col))
                }))
                cov_mat <- tryCatch(
                    stats::cov(x_mat, use = "pairwise.complete.obs"),
                    error = function(e) NULL
                )
                if (!is.null(cov_mat) && all(is.finite(cov_mat))) {
                    total_var <- sum(cov_mat)
                    item_var <- sum(diag(cov_mat))
                    if (total_var > 0) {
                        alpha_val <- (k / (k - 1)) * (1 - item_var / total_var)
                    }
                }
            }

            verdict <- if (is.na(cr) || is.na(ave)) {
                "Unavailable"
            } else if (cr >= 0.70 && ave >= 0.50) {
                "Good (CR ≥ .70, AVE ≥ .50)"
            } else if (cr >= 0.60 && ave < 0.50) {
                "Acceptable CR, Low AVE (< .50)"
            } else {
                "Needs Review (CR < .70)"
            }

            row_idx <- row_idx + 1L
            rows[[row_idx]] <- data.frame(
                group = g_lbl,
                latent = lv,
                n_items = as.integer(k),
                alpha = alpha_val,
                cr = cr,
                ave = ave,
                sqrt_ave = sqrt_ave,
                verdict = verdict,
                stringsAsFactors = FALSE
            )
        }
    }

    if (length(rows) == 0L) return(empty_df)
    do.call(rbind, rows)
}

#' Compute discriminant validity (Fornell-Larcker & HTMT ratio)
#'
#' @param fit Fitted lavaan object
#' @param data data.frame containing observed indicators
#' @param rel_df Output of amos_compute_reliability()
#' @param group_var Optional character scalar grouping column name
#' @param group_labels Optional character vector of group labels
#' @return data.frame with group, factor1, factor2, cor_lv, sqrt_ave1, sqrt_ave2, fl_verdict, htmt, htmt_verdict
amos_compute_discriminant <- function(fit, data, rel_df, group_var = NULL, group_labels = character(0)) {
    empty_df <- data.frame(
        group = character(0),
        factor1 = character(0),
        factor2 = character(0),
        cor_lv = numeric(0),
        sqrt_ave1 = numeric(0),
        sqrt_ave2 = numeric(0),
        fl_verdict = character(0),
        htmt = numeric(0),
        htmt_verdict = character(0),
        stringsAsFactors = FALSE
    )

    if (is.null(rel_df) || nrow(rel_df) < 2L) return(empty_df)

    pe <- tryCatch(lavaan::parameterEstimates(fit), error = function(e) NULL)
    if (is.null(pe) || nrow(pe) == 0L) return(empty_df)
    if (!("group" %in% names(pe))) pe$group <- 1L

    load_all <- pe[pe$op == "=~", , drop = FALSE]
    all_latents <- unique(load_all$lhs)
    load_fo <- load_all[!(load_all$rhs %in% all_latents), , drop = FALSE]

    cor_lv_raw <- tryCatch(lavaan::lavInspect(fit, "cor.lv"), error = function(e) NULL)
    if (is.null(cor_lv_raw)) return(empty_df)

    has_group <- !is.null(group_var) && nzchar(as.character(group_var)) && (group_var %in% names(data))
    groups <- sort(unique(load_fo$group))

    resolve_grp <- function(g_idx) {
        if (!has_group) return("")
        if (g_idx >= 1L && g_idx <= length(group_labels)) return(group_labels[g_idx])
        paste0("Group ", g_idx)
    }

    rows <- list()
    row_idx <- 0L

    for (g in groups) {
        g_lbl <- resolve_grp(g)
        cmat <- if (is.list(cor_lv_raw)) {
            if (g <= length(cor_lv_raw)) cor_lv_raw[[g]] else NULL
        } else {
            cor_lv_raw
        }
        if (is.null(cmat) || !is.matrix(cmat)) next

        rel_g <- rel_df[rel_df$group == g_lbl, , drop = FALSE]
        fo_lats <- intersect(rel_g$latent, rownames(cmat))
        if (length(fo_lats) < 2L) next

        ld_g <- load_fo[load_fo$group == g, , drop = FALSE]
        ind_map <- lapply(stats::setNames(fo_lats, fo_lats), function(lv) {
            unique(ld_g$rhs[ld_g$lhs == lv])
        })

        if (has_group && nzchar(g_lbl)) {
            df_g <- data[!is.na(data[[group_var]]) & as.character(data[[group_var]]) == g_lbl, , drop = FALSE]
        } else {
            df_g <- data
        }

        all_inds <- unique(unlist(ind_map))
        present_inds <- all_inds[all_inds %in% names(df_g)]
        cor_obs <- NULL
        if (length(present_inds) >= 2L) {
            x_mat <- as.data.frame(lapply(df_g[, present_inds, drop = FALSE], function(col) {
                suppressWarnings(as.numeric(col))
            }))
            cor_obs <- tryCatch(
                stats::cor(x_mat, use = "pairwise.complete.obs"),
                error = function(e) NULL
            )
        }

        for (i in seq_len(length(fo_lats) - 1L)) {
            for (j in seq.int(i + 1L, length(fo_lats))) {
                f1 <- fo_lats[i]
                f2 <- fo_lats[j]
                r_lv <- as.numeric(cmat[f1, f2])
                sa1 <- rel_g$sqrt_ave[match(f1, rel_g$latent)]
                sa2 <- rel_g$sqrt_ave[match(f2, rel_g$latent)]

                fl_verdict <- if (is.na(r_lv) || is.na(sa1) || is.na(sa2)) {
                    "NA"
                } else if (abs(r_lv) < sa1 && abs(r_lv) < sa2) {
                    "Pass"
                } else {
                    "Fail"
                }

                # HTMT ratio (Henseler et al., 2015)
                htmt_val <- NA_real_
                i1 <- ind_map[[f1]]
                i2 <- ind_map[[f2]]
                if (!is.null(cor_obs) && length(i1) >= 2L && length(i2) >= 2L &&
                    all(i1 %in% rownames(cor_obs)) && all(i2 %in% rownames(cor_obs))) {
                    hetero <- abs(cor_obs[i1, i2, drop = FALSE])
                    m1 <- abs(cor_obs[i1, i1, drop = FALSE])
                    m2 <- abs(cor_obs[i2, i2, drop = FALSE])
                    v1 <- m1[lower.tri(m1)]
                    v2 <- m2[lower.tri(m2)]
                    v_h <- as.numeric(hetero)
                    if (all(is.finite(v_h)) && all(is.finite(v1)) && all(is.finite(v2))) {
                        mean_m1 <- mean(v1)
                        mean_m2 <- mean(v2)
                        if (mean_m1 > 0 && mean_m2 > 0) {
                            htmt_val <- mean(v_h) / sqrt(mean_m1 * mean_m2)
                        }
                    }
                }

                htmt_verdict <- if (is.na(htmt_val)) {
                    "NA"
                } else if (htmt_val < 0.85) {
                    "Established (< .85)"
                } else if (htmt_val < 0.90) {
                    "Acceptable (< .90)"
                } else {
                    "Concern (≥ .90)"
                }

                row_idx <- row_idx + 1L
                rows[[row_idx]] <- data.frame(
                    group = g_lbl,
                    factor1 = f1,
                    factor2 = f2,
                    cor_lv = r_lv,
                    sqrt_ave1 = sa1,
                    sqrt_ave2 = sa2,
                    fl_verdict = fl_verdict,
                    htmt = htmt_val,
                    htmt_verdict = htmt_verdict,
                    stringsAsFactors = FALSE
                )
            }
        }
    }

    if (length(rows) == 0L) return(empty_df)
    do.call(rbind, rows)
}

#' Compute AMOS-style univariate normality and Mardia's (1970) multivariate normality
#'
#' @param data data.frame containing observed variables
#' @param vars character vector of variable names
#' @return list(univariate = data.frame, mardia = data.frame)
amos_compute_normality <- function(data, vars) {
    empty_uni <- data.frame(
        var = character(0), min_val = numeric(0), max_val = numeric(0),
        skew = numeric(0), skew_cr = numeric(0),
        kurt = numeric(0), kurt_cr = numeric(0),
        flag = character(0), stringsAsFactors = FALSE
    )
    empty_mardia <- data.frame(
        metric = character(0), value = numeric(0), df = integer(0),
        cr = numeric(0), pvalue = numeric(0), assessment = character(0),
        stringsAsFactors = FALSE
    )

    vars <- unique(vars[vars %in% names(data)])
    if (length(vars) == 0L) {
        return(list(univariate = empty_uni, mardia = empty_mardia))
    }

    num_df <- as.data.frame(lapply(data[, vars, drop = FALSE], function(col) {
        suppressWarnings(as.numeric(col))
    }))

    uni_rows <- list()
    for (i in seq_along(vars)) {
        vnm <- vars[i]
        x <- num_df[[i]]
        x <- x[is.finite(x)]
        n <- length(x)
        if (n < 4L) {
            uni_rows[[i]] <- data.frame(
                var = vnm, min_val = NA_real_, max_val = NA_real_,
                skew = NA_real_, skew_cr = NA_real_,
                kurt = NA_real_, kurt_cr = NA_real_,
                flag = "Too few cases", stringsAsFactors = FALSE
            )
            next
        }
        mu <- mean(x)
        dx <- x - mu
        m2 <- mean(dx^2)
        if (m2 <= 0) {
            uni_rows[[i]] <- data.frame(
                var = vnm, min_val = min(x), max_val = max(x),
                skew = 0, skew_cr = 0, kurt = 0, kurt_cr = 0,
                flag = "Constant", stringsAsFactors = FALSE
            )
            next
        }
        m3 <- mean(dx^3)
        m4 <- mean(dx^4)
        # Moment skewness and excess kurtosis matching AMOS default formulas
        skew_val <- m3 / (m2^1.5)
        kurt_val <- (m4 / (m2^2)) - 3.0
        skew_cr <- skew_val / sqrt(6 / n)
        kurt_cr <- kurt_val / sqrt(24 / n)

        flag <- if (abs(skew_val) > 2.0 || abs(kurt_val) > 7.0) {
            "Severe (|Skew|>2 or |Kurt|>7)"
        } else if (abs(skew_val) > 1.0 || abs(kurt_val) > 2.0) {
            "Mild"
        } else {
            "Normal"
        }

        uni_rows[[i]] <- data.frame(
            var = vnm,
            min_val = min(x),
            max_val = max(x),
            skew = skew_val,
            skew_cr = skew_cr,
            kurt = kurt_val,
            kurt_cr = kurt_cr,
            flag = flag,
            stringsAsFactors = FALSE
        )
    }
    uni_df <- do.call(rbind, uni_rows)

    # Mardia's (1970) Multivariate Skewness & Kurtosis on complete cases
    cc_idx <- stats::complete.cases(num_df)
    X <- as.matrix(num_df[cc_idx, , drop = FALSE])
    n_cc <- nrow(X)
    p <- ncol(X)

    if (p < 1L || n_cc <= p + 2L) {
        return(list(univariate = uni_df, mardia = empty_mardia))
    }

    Xc <- scale(X, center = TRUE, scale = FALSE)
    # Use population MLE covariance (1/n) per Mardia (1970)
    S <- crossprod(Xc) / n_cc
    S_inv <- tryCatch(solve(S), error = function(e) NULL)
    if (is.null(S_inv)) {
        mardia_df <- data.frame(
            metric = c("Mardia Skewness", "Mardia Kurtosis"),
            value = c(NA_real_, NA_real_),
            df = c(NA_integer_, NA_integer_),
            cr = c(NA_real_, NA_real_),
            pvalue = c(NA_real_, NA_real_),
            assessment = c("Singular covariance matrix", "Singular covariance matrix"),
            stringsAsFactors = FALSE
        )
        return(list(univariate = uni_df, mardia = mardia_df))
    }

    # Transform via eigendecomposition so U U^T = Xc S^{-1} Xc^T cleanly
    eig <- eigen(S, symmetric = TRUE)
    if (any(eig$values <= 1e-10)) {
        mardia_df <- data.frame(
            metric = c("Mardia Skewness", "Mardia Kurtosis"),
            value = c(NA_real_, NA_real_),
            df = c(NA_integer_, NA_integer_),
            cr = c(NA_real_, NA_real_),
            pvalue = c(NA_real_, NA_real_),
            assessment = c("Near-singular covariance matrix", "Near-singular covariance matrix"),
            stringsAsFactors = FALSE
        )
        return(list(univariate = uni_df, mardia = mardia_df))
    }

    inv_sqrt_S <- eig$vectors %*% diag(1 / sqrt(eig$values), nrow = p) %*% t(eig$vectors)
    U <- Xc %*% inv_sqrt_S
    d2 <- rowSums(U^2)

    # Chunked block summation to keep memory small even for large sample sizes
    block_size <- 250L
    b1p_sum <- 0
    idx_starts <- seq.int(1L, n_cc, by = block_size)
    for (s_i in idx_starts) {
        e_i <- min(n_cc, s_i + block_size - 1L)
        G_block <- tcrossprod(U[s_i:e_i, , drop = FALSE], U)
        b1p_sum <- b1p_sum + sum(G_block^3)
    }

    b1p <- b1p_sum / (n_cc^2)
    kappa1 <- (n_cc / 6.0) * b1p
    df_skew <- as.integer(round(p * (p + 1) * (p + 2) / 6.0))
    p_skew <- stats::pchisq(kappa1, df = df_skew, lower.tail = FALSE)

    b2p <- mean(d2^2)
    exp_kurt <- p * (p + 2)
    z_kurt <- (b2p - exp_kurt) / sqrt(8 * p * (p + 2) / n_cc)
    p_kurt <- 2 * stats::pnorm(-abs(z_kurt))

    skew_assess <- if (!is.na(p_skew) && p_skew < 0.05) {
        "Non-normal (p < .05)"
    } else {
        "Multivariate normal"
    }
    kurt_assess <- if (!is.na(z_kurt) && abs(z_kurt) > 5.0) {
        "Severe (|c.r.| > 5; consider MLR/Bootstrap)"
    } else if (!is.na(p_kurt) && p_kurt < 0.05) {
        "Mild non-normality (p < .05)"
    } else {
        "Multivariate normal"
    }

    mardia_df <- data.frame(
        metric = c("Mardia Skewness (b₁,ₚ)", "Mardia Kurtosis (b₂,ₚ)"),
        value = c(b1p, b2p),
        df = c(df_skew, NA_integer_),
        cr = c(kappa1, z_kurt),
        pvalue = c(p_skew, p_kurt),
        assessment = c(skew_assess, kurt_assess),
        stringsAsFactors = FALSE
    )

    list(univariate = uni_df, mardia = mardia_df)
}

#' Compute top-N Mahalanobis d^2 multivariate outliers (AMOS style with p1 & p2)
#'
#' @param data data.frame
#' @param vars character vector of observed indicator names
#' @param top_n integer max observations to return
#' @return data.frame with rank, obs, d_sq, p1, p2, flag
amos_compute_mahalanobis <- function(data, vars, top_n = 15L) {
    empty_df <- data.frame(
        rank = integer(0), obs = integer(0), d_sq = numeric(0),
        p1 = numeric(0), p2 = numeric(0), flag = character(0),
        stringsAsFactors = FALSE
    )

    vars <- unique(vars[vars %in% names(data)])
    if (length(vars) < 2L) return(empty_df)

    num_df <- as.data.frame(lapply(data[, vars, drop = FALSE], function(col) {
        suppressWarnings(as.numeric(col))
    }))
    cc_mask <- stats::complete.cases(num_df)
    orig_rows <- which(cc_mask)
    X <- as.matrix(num_df[cc_mask, , drop = FALSE])
    n <- nrow(X)
    p <- ncol(X)
    if (n <= p + 2L) return(empty_df)

    S <- tryCatch(stats::cov(X), error = function(e) NULL)
    if (is.null(S)) return(empty_df)
    d2 <- tryCatch(stats::mahalanobis(X, colMeans(X), S), error = function(e) NULL)
    if (is.null(d2)) return(empty_df)

    ord <- order(d2, decreasing = TRUE)
    k_show <- min(as.integer(top_n), n)
    idx_show <- ord[seq_len(k_show)]

    d_vals <- as.numeric(d2[idx_show])
    p1 <- stats::pchisq(d_vals, df = p, lower.tail = FALSE)
    ranks <- seq_len(k_show)
    # AMOS order-statistic probability p2 = P(k-th largest p1 <= observed)
    p2 <- stats::pbeta(p1, shape1 = ranks, shape2 = pmax(1, n - ranks + 1))

    flags <- ifelse(p1 < 0.001, "Potential Outlier (p1 < .001)",
             ifelse(p1 < 0.01, "Watch (p1 < .01)", "Normal"))

    data.frame(
        rank = ranks,
        obs = as.integer(orig_rows[idx_show]),
        d_sq = d_vals,
        p1 = p1,
        p2 = p2,
        flag = flags,
        stringsAsFactors = FALSE
    )
}

#' Extract correlation and standardized residuals highlighting local misfit
#'
#' @param fit Fitted lavaan object
#' @param threshold numeric minimum |cor residual| to flag
#' @param max_rows integer cap on rows returned
#' @param group_labels character vector of group labels
#' @return data.frame with group, var1, var2, cor_resid, std_resid, flag
amos_extract_residuals <- function(fit, threshold = 0.10, max_rows = 30L, group_labels = character(0)) {
    empty_df <- data.frame(
        group = character(0), var1 = character(0), var2 = character(0),
        cor_resid = numeric(0), std_resid = numeric(0), flag = character(0),
        stringsAsFactors = FALSE
    )

    lr_res <- tryCatch(
        suppressWarnings(lavaan::lavResiduals(fit, type = "cor.bollen")),
        error = function(e) NULL
    )
    cor_res <- if (!is.null(lr_res)) lr_res else tryCatch(stats::residuals(fit, type = "cor"), error = function(e) NULL)
    if (is.null(cor_res)) return(empty_df)
    std_res <- if (!is.null(lr_res)) lr_res else tryCatch(stats::residuals(fit, type = "standardized"), error = function(e) NULL)

    extract_mat <- function(obj, key_names) {
        pick_key <- function(lst) {
            for (kn in key_names) {
                if ((kn %in% names(lst)) && is.matrix(lst[[kn]])) {
                    return(lst[[kn]])
                }
            }
            NULL
        }
        if (is.list(obj)) {
            direct <- pick_key(obj)
            if (!is.null(direct)) return(list(direct))
            out <- list()
            for (nm in names(obj)) {
                el <- obj[[nm]]
                if (is.list(el)) {
                    m <- pick_key(el)
                    if (!is.null(m)) out[[nm]] <- m
                }
            }
            return(out)
        }
        list()
    }

    cor_mats <- extract_mat(cor_res, c("cov", "cor"))
    std_mats <- if (!is.null(std_res)) extract_mat(std_res, c("cov.z", "cov")) else list()
    if (length(cor_mats) == 0L) return(empty_df)

    has_multi <- length(cor_mats) > 1L || length(group_labels) > 1L
    rows <- list()
    r_idx <- 0L

    for (g_i in seq_along(cor_mats)) {
        cm <- cor_mats[[g_i]]
        sm <- if (g_i <= length(std_mats)) std_mats[[g_i]] else NULL
        g_lbl <- if (has_multi) {
            if (!is.null(names(cor_mats)[g_i]) && nzchar(names(cor_mats)[g_i])) {
                names(cor_mats)[g_i]
            } else if (g_i <= length(group_labels)) {
                group_labels[g_i]
            } else {
                paste0("Group ", g_i)
            }
        } else {
            ""
        }

        vnames <- rownames(cm)
        p <- nrow(cm)
        if (p < 2L) next

        for (i in seq.int(2L, p)) {
            for (j in seq_len(i - 1L)) {
                cr_val <- as.numeric(cm[i, j])
                sr_val <- if (!is.null(sm) && nrow(sm) == p && ncol(sm) == p) {
                    as.numeric(sm[i, j])
                } else {
                    NA_real_
                }
                if (is.na(cr_val)) next
                cr_hit <- abs(cr_val) >= threshold
                sr_hit <- !is.na(sr_val) && abs(sr_val) >= 2.58
                if (!cr_hit && !sr_hit) next

                flag <- if (cr_hit && sr_hit) {
                    "Local Misfit (|r| & |z|)"
                } else if (cr_hit) {
                    "Large |Cor. Residual|"
                } else {
                    "|Std. Residual| ≥ 2.58"
                }

                r_idx <- r_idx + 1L
                rows[[r_idx]] <- data.frame(
                    group = g_lbl,
                    var1 = vnames[i],
                    var2 = vnames[j],
                    cor_resid = cr_val,
                    std_resid = sr_val,
                    flag = flag,
                    stringsAsFactors = FALSE
                )
            }
        }
    }

    if (length(rows) == 0L) return(empty_df)
    out <- do.call(rbind, rows)
    out <- out[order(abs(out$cor_resid), decreasing = TRUE), , drop = FALSE]
    if (nrow(out) > max_rows) out <- out[seq_len(max_rows), , drop = FALSE]
    rownames(out) <- NULL
    out
}

#' Classify mediation effect per Zhao, Lynch, & Chen (2010)
#'
#' @param direct_row Single-row data.frame or NULL
#' @param ind_row Single-row data.frame
#' @param total_row Single-row data.frame or NULL
#' @param ci_used Logical TRUE to evaluate significance using CI excluding 0
#' @return list(med_class = character, pct_mediated = numeric)
amos_classify_mediation <- function(direct_row, ind_row, total_row = NULL, ci_used = FALSE) {
    is_sig <- function(row) {
        if (is.null(row) || nrow(row) == 0L) return(FALSE)
        if (isTRUE(ci_used)) {
            lo <- as.numeric(row$ci.lower[1L])
            hi <- as.numeric(row$ci.upper[1L])
            if (!is.na(lo) && !is.na(hi)) {
                return(lo > 0 || hi < 0)
            }
        }
        pv <- as.numeric(row$pvalue[1L])
        !is.na(pv) && pv < 0.05
    }

    ind_sig <- is_sig(ind_row)
    if (is.null(direct_row) || nrow(direct_row) == 0L) {
        med_class <- if (ind_sig) {
            "Indirect Significant (Direct Omitted)"
        } else {
            "Indirect Not Significant (Direct Omitted)"
        }
        return(list(med_class = med_class, pct_mediated = NA_real_))
    }

    dir_sig <- is_sig(direct_row)
    ind_est <- if (!is.null(ind_row) && nrow(ind_row) > 0L) as.numeric(ind_row$est[1L]) else NA_real_
    dir_est <- as.numeric(direct_row$est[1L])
    tot_est <- if (!is.null(total_row) && nrow(total_row) > 0L) as.numeric(total_row$est[1L]) else NA_real_

    med_class <- if (ind_sig && !dir_sig) {
        "Full (Indirect-Only)"
    } else if (ind_sig && dir_sig) {
        if (!is.na(ind_est) && !is.na(dir_est) && (ind_est * dir_est >= 0)) {
            "Partial (Complementary)"
        } else {
            "Partial (Competitive / Suppression)"
        }
    } else if (!ind_sig && dir_sig) {
        "Direct-Only (No Mediation)"
    } else {
        "No Effect"
    }

    pct_med <- NA_real_
    # Report a proportion only when the indirect effect itself is supported
    if (isTRUE(ind_sig) && !is.na(ind_est) && !is.na(tot_est) && abs(tot_est) > 1e-8 && (ind_est * tot_est > 0)) {
        pct_med <- 100 * (ind_est / tot_est)
    }

    list(med_class = med_class, pct_mediated = pct_med)
}

#' Generate copy-ready APA 7th edition HTML summary paragraph
#'
#' @param fit_vals Named list: chisq, df, pvalue, cmin_df, cfi, tli, rmsea, rmsea_lo, rmsea_hi, srmr
#' @param n_obs Integer total N
#' @param n_groups Integer number of groups
#' @param estimator Character estimator name
#' @param missing_opt Character missing data strategy
#' @param se_desc Character SE/CI description
#' @param rel_df data.frame from amos_compute_reliability (or NULL)
#' @param disc_df data.frame from amos_compute_discriminant (or NULL)
#' @param reg_df data.frame of structural regressions (or NULL)
#' @param ind_df data.frame of indirect/mediation rows with med_class (or NULL)
#' @param slopes_df data.frame from amos_compute_simple_slopes() (or NULL)
#' @param control_vars_desc Character vector of original control variable names
#' @param control_cols Character vector of control predictor column names
#' @param control_targets Character vector of controlled endogenous variable names
#' @param ci_level Numeric confidence interval percentage (default 95)
#' @param modmed_df data.frame from amos_compute_modmed() (or NULL)
#' @param has_latents Logical whether model contains latent factors
#' @param has_regressions Logical whether model contains structural regressions
#' @param display_map Named list mapping synthetic variable names to display labels
#' @return Character HTML snippet
amos_generate_apa <- function(
    fit_vals,
    n_obs,
    n_groups = 1L,
    estimator = "ML",
    missing_opt = "listwise",
    se_desc = "default",
    rel_df = NULL,
    disc_df = NULL,
    reg_df = NULL,
    ind_df = NULL,
    slopes_df = NULL,
    control_vars_desc = character(0),
    control_cols = character(0),
    control_targets = character(0),
    ci_level = 95,
    modmed_df = NULL,
    has_latents = TRUE,
    has_regressions = TRUE,
    display_map = list()
) {
    fmt_p <- function(p) {
        if (is.null(p) || is.na(p)) return("<i>p</i> = NA")
        if (p < 0.001) return("<i>p</i> &lt; .001")
        paste0("<i>p</i> = ", sub("^0\\.", ".", sprintf("%.3f", p)))
    }
    fmt_d3 <- function(x) {
        if (is.null(x) || is.na(x)) return("NA")
        sub("^(-?)0\\.", "\\1.", sprintf("%.3f", x))
    }
    fmt_d2 <- function(x) {
        if (is.null(x) || is.na(x)) return("NA")
        sprintf("%.2f", x)
    }
    # Unstandardized effects: 3 decimals, more when the value would otherwise show as 0.000
    fmt_b <- function(x) {
        if (is.null(x) || is.na(x)) return("NA")
        ax <- abs(x)
        if (ax > 0 && ax < 0.0005) {
            if (ax < 0.00005) return(sprintf("%.2e", x))
            return(sprintf("%.5f", x))
        }
        sprintf("%.3f", x)
    }
    fmt_var <- function(nm) {
        s <- as.character(nm)[1L]
        if (!is.null(display_map) && length(display_map) > 0L && (s %in% names(display_map))) {
            return(as.character(display_map[[s]]))
        }
        gsub("^Mod_(.+)_x_(.+)$", "\\1 × \\2", s)
    }

    ci_lvl_txt <- if (is.null(ci_level) || is.na(ci_level)) "95" else as.character(ci_level)
    df_int <- if (!is.null(fit_vals$df) && !is.na(fit_vals$df)) as.integer(round(fit_vals$df)) else NA_integer_
    df_txt <- if (!is.na(df_int)) df_int else "NA"
    is_saturated <- !is.na(df_int) && df_int == 0L
    grp_txt <- if (n_groups > 1L) paste0(" across ", n_groups, " groups") else ""

    model_noun <- if (!isTRUE(has_latents)) {
        "A path analysis model"
    } else if (!isTRUE(has_regressions)) {
        "A confirmatory factor analysis (CFA) model"
    } else {
        "A structural equation model"
    }

    fit_eval <- "acceptable"
    fit_caveat <- ""
    if (!is.na(fit_vals$cfi) && !is.na(fit_vals$rmsea)) {
        tli_val <- if (is.null(fit_vals$tli)) NA_real_ else fit_vals$tli
        srmr_ok <- is.na(fit_vals$srmr) || fit_vals$srmr <= 0.08
        if (fit_vals$cfi >= 0.95 && (is.na(tli_val) || tli_val >= 0.95) && fit_vals$rmsea <= 0.06 && srmr_ok) {
            fit_eval <- "good"
        } else if (fit_vals$cfi >= 0.90 && (is.na(tli_val) || tli_val >= 0.90) && fit_vals$rmsea <= 0.08 && srmr_ok) {
            fit_eval <- "acceptable"
            fit_caveat <- " This meets the lenient cutoffs (CFI/TLI &ge; .90, RMSEA/SRMR &le; .08) but not all conventional good-fit benchmarks (CFI/TLI &ge; .95, RMSEA &le; .06)."
        } else {
            fit_eval <- "marginal / below recommended thresholds"
        }
    }
    if (!is.na(df_int) && df_int > 0L && df_int <= 2L) {
        fit_caveat <- paste0(fit_caveat, " With so few degrees of freedom, RMSEA and TLI are unstable and should be interpreted cautiously (Kenny et al., 2015).")
    }

    miss_txt <- switch(
        missing_opt,
        fiml = "full information maximum likelihood (FIML)",
        fiml.x = "FIML (including exogenous variables)",
        "listwise deletion"
    )

    fit_sentence <- if (is_saturated) {
        "The model was just-identified (saturated; <i>df</i> = 0), so global fit indices are not testable and interpretation focuses on path estimates and <i>R</i>&sup2;."
    } else {
        paste0(
            "The model demonstrated <b>", fit_eval, "</b> fit to the data: ",
            "&chi;&sup2;(", df_txt, ") = ", fmt_d2(fit_vals$chisq), ", ", fmt_p(fit_vals$pvalue),
            if (!is.na(fit_vals$cmin_df)) paste0(", &chi;&sup2;/<i>df</i> = ", fmt_d2(fit_vals$cmin_df)) else "",
            ", CFI = ", fmt_d3(fit_vals$cfi),
            ", TLI = ", fmt_d3(fit_vals$tli),
            ", RMSEA = ", fmt_d3(fit_vals$rmsea),
            if (!is.na(fit_vals$rmsea_lo) && !is.na(fit_vals$rmsea_hi)) {
                paste0(" (90% CI [", fmt_d3(fit_vals$rmsea_lo), ", ", fmt_d3(fit_vals$rmsea_hi), "])")
            } else "",
            ", SRMR = ", fmt_d3(fit_vals$srmr), ".", fit_caveat
        )
    }

    p1 <- paste0(
        model_noun, " (<i>N</i> = ", n_obs, grp_txt,
        ") was estimated using ", estimator, " estimation with ", miss_txt,
        " for missing data (SE/CI: ", se_desc, "). ",
        fit_sentence
    )

    parts <- c(p1)

    # Control variables summary sentence
    if (!is.null(control_vars_desc) && length(control_vars_desc) > 0L) {
        cv_disp <- vapply(control_vars_desc, fmt_var, character(1))
        tgt_txt <- if (!is.null(control_targets) && length(control_targets) > 0L) {
            paste0(" (applied to ", paste(vapply(control_targets, fmt_var, character(1)), collapse = ", "), ")")
        } else ""
        parts <- c(parts, paste0(
            "All structural paths were estimated while controlling for ",
            paste(cv_disp, collapse = ", "), tgt_txt, "."
        ))
    }

    # Measurement reliability / validity sentence
    if (!is.null(rel_df) && nrow(rel_df) > 0L) {
        crs <- rel_df$cr[!is.na(rel_df$cr)]
        aves <- rel_df$ave[!is.na(rel_df$ave)]
        if (length(crs) > 0L && length(aves) > 0L) {
            rel_txt <- paste0(
                "Construct reliability ranged from CR = ", fmt_d3(min(crs)),
                " to ", fmt_d3(max(crs)),
                ", and average variance extracted ranged from AVE = ",
                fmt_d3(min(aves)), " to ", fmt_d3(max(aves)), "."
            )
            if (!is.null(disc_df) && nrow(disc_df) > 0L) {
                htmts <- disc_df$htmt[!is.na(disc_df$htmt)]
                if (length(htmts) > 0L) {
                    rel_txt <- paste0(
                        rel_txt, " Maximum HTMT ratio was ", fmt_d3(max(htmts)),
                        if (max(htmts) < 0.85) " (supporting discriminant validity, &lt; .85)."
                        else if (max(htmts) < 0.90) " (acceptable, &lt; .90)."
                        else " (exceeding .90; review discriminant validity)."
                    )
                }
            }
            parts <- c(parts, rel_txt)
        }
    }

    # Significant focal structural paths summary (excluding control paths, up to 6 paths)
    if (!is.null(reg_df) && nrow(reg_df) > 0L) {
        focal_reg <- if (!is.null(control_cols) && length(control_cols) > 0L) {
            reg_df[!(reg_df$rhs %in% control_cols), , drop = FALSE]
        } else {
            reg_df
        }
        sig_reg <- focal_reg[!is.na(focal_reg$pvalue) & focal_reg$pvalue < 0.05, , drop = FALSE]
        if (nrow(sig_reg) > 0L) {
            n_show <- min(nrow(sig_reg), 6L)
            descs <- vapply(seq_len(n_show), function(i) {
                rhs_disp <- fmt_var(sig_reg$rhs[i])
                lhs_disp <- fmt_var(sig_reg$lhs[i])
                paste0(
                    rhs_disp, " &rarr; ", lhs_disp,
                    " (&beta; = ", fmt_d3(sig_reg$std.all[i]),
                    ", <i>B</i> = ", fmt_b(sig_reg$est[i]),
                    ", ", fmt_p(sig_reg$pvalue[i]), ")"
                )
            }, character(1))
            extra <- if (nrow(sig_reg) > n_show) paste0(" (and ", nrow(sig_reg) - n_show, " more)") else ""
            parts <- c(parts, paste0(
                "Statistically significant structural paths included: ",
                paste(descs, collapse = "; "), extra, "."
            ))
        }
    }

    # Mediation summary (specific indirect effects)
    if (!is.null(ind_df) && nrow(ind_df) > 0L) {
        spec <- ind_df[ind_df$effectType == "Specific Indirect", , drop = FALSE]
        if (nrow(spec) > 0L) {
            n_show <- min(nrow(spec), 4L)
            mdescs <- vapply(seq_len(n_show), function(i) {
                cls <- if (("med_class" %in% names(spec)) && !is.null(spec$med_class[i]) && !is.na(spec$med_class[i]) && nzchar(spec$med_class[i])) {
                    paste0(" [", spec$med_class[i], "]")
                } else ""
                beta_txt <- if (("std_all" %in% names(spec)) && !is.na(spec$std_all[i])) {
                    std_ci <- if (all(c("std_ci_lower", "std_ci_upper") %in% names(spec)) &&
                        !is.na(spec$std_ci_lower[i]) && !is.na(spec$std_ci_upper[i])) {
                        paste0(", ", ci_lvl_txt, "% CI [", fmt_d3(spec$std_ci_lower[i]), ", ", fmt_d3(spec$std_ci_upper[i]), "]")
                    } else ""
                    paste0("; &beta; = ", fmt_d3(spec$std_all[i]), std_ci)
                } else ""
                pct_txt <- if (("pct_mediated" %in% names(spec)) && !is.na(spec$pct_mediated[i]) && is.finite(spec$pct_mediated[i])) {
                    sprintf(", %.1f%% mediated", as.numeric(spec$pct_mediated[i]))
                } else ""
                paste0(
                    spec$pathDesc[i],
                    " (<i>B</i> = ", fmt_b(spec$est[i]),
                    ", ", ci_lvl_txt, "% CI [", fmt_b(spec$ci_lower[i]), ", ", fmt_b(spec$ci_upper[i]), "]",
                    beta_txt,
                    pct_txt, ")",
                    cls
                )
            }, character(1))
            extra_m <- if (nrow(spec) > n_show) paste0(" (and ", nrow(spec) - n_show, " more)") else ""
            parts <- c(parts, paste0(
                "Mediation analysis: ",
                paste(mdescs, collapse = "; "), extra_m, "."
            ))
        }
    }

    # Moderation summary (both significant and non-significant interactions)
    if (!is.null(slopes_df) && nrow(slopes_df) > 0L) {
        uniq_idx <- !duplicated(paste(slopes_df$group, slopes_df$mod_index, sep = "|||"))
        mods_u <- slopes_df[uniq_idx, , drop = FALSE]
        if (nrow(mods_u) > 0L) {
            n_show <- min(nrow(mods_u), 4L)
            s_descs <- vapply(seq_len(n_show), function(i) {
                is_sig_int <- !is.na(mods_u$int_p[i]) && mods_u$int_p[i] < 0.05
                verb <- if (is_sig_int) "significantly moderated" else "did not significantly moderate"
                paste0(
                    mods_u$moderator[i], " ", verb, " ", mods_u$path_label[i],
                    " (interaction <i>B</i> = ", fmt_b(mods_u$int_est[i]),
                    ", <i>z</i> = ", fmt_d2(mods_u$int_z[i]),
                    ", ", fmt_p(mods_u$int_p[i]), ")"
                )
            }, character(1))
            extra_s <- if (nrow(mods_u) > n_show) paste0(" (and ", nrow(mods_u) - n_show, " more)") else ""
            parts <- c(parts, paste0(
                "Moderation analysis: ",
                paste(s_descs, collapse = "; "), extra_s, "."
            ))
        }
    }

    # Hayes (2015) IMM & Dual-Stage (Model 58) moderated mediation summary
    if (!is.null(modmed_df) && nrow(modmed_df) > 0L) {
        has_dual <- any(grepl("^Dual-Stage", modmed_df$stage))
        n_show <- min(nrow(modmed_df), if (has_dual) 4L else 3L)
        imm_descs <- vapply(seq_len(n_show), function(i) {
            est_lbl <- if (grepl("^Dual-Stage", modmed_df$stage[i])) "est" else "IMM"
            paste0(
                modmed_df$med_path[i], " by ", modmed_df$moderator[i],
                " [", modmed_df$stage[i], "]: ", est_lbl, " = ", fmt_b(modmed_df$imm[i]),
                ", ", ci_lvl_txt, "% CI [", fmt_b(modmed_df$ci_lower[i]), ", ", fmt_b(modmed_df$ci_upper[i]), "], ",
                fmt_p(modmed_df$pvalue[i])
            )
        }, character(1))
        extra_imm <- if (nrow(modmed_df) > n_show) paste0(" (and ", nrow(modmed_df) - n_show, " more)") else ""
        parts <- c(parts, paste0(
            "Moderated mediation (Hayes, 2015): ",
            paste(imm_descs, collapse = "; "), extra_imm, "."
        ))
    }

    para_html <- vapply(seq_along(parts), function(idx) {
        mb <- if (idx < length(parts)) "6px" else "0"
        paste0("<p style='margin:0 0 ", mb, " 0;'>", parts[idx], "</p>")
    }, character(1))

    paste0(
        "<div style='border-left:4px solid #0F766E; background:#F0FDFA; padding:10px 14px; ",
        "border-radius:4px; font-family:Georgia, serif; font-size:13px; line-height:1.55; color:#134E4A;'>",
        "<div style='font-family:sans-serif; font-weight:bold; font-size:12px; margin-bottom:5px; color:#0F766E;'>",
        "APA 7th Style Draft Summary (Verify Before Publication)</div>",
        paste(para_html, collapse = ""),
        "</div>"
    )
}
