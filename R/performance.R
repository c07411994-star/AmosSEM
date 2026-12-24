# ==============================================================================
# easySEM: Parallel Bootstrap Resolution & Bounded In-Memory Fit Cache
# Uses only base R + parallel (zero external dependencies).
# ==============================================================================

#' Resolve safe cross-platform parallel settings for lavaan bootstrap
#'
#' Computes OS-appropriate parallel backend ("multicore" on macOS/Linux,
#' "snow" on Windows) and clamps requested CPU cores to lavaan's validated
#' range [1, max(1, detected - 1)] (also honoring _R_CHECK_LIMIT_CORES_).
#'
#' @param use_parallel Logical whether parallel execution is enabled
#' @param req_cores Integer requested cores (0 or <= 0 = Auto)
#' @return List with parallel, ncpus, detected, max_cpu, auto, note
amos_resolve_parallel <- function(use_parallel = TRUE, req_cores = 0L) {
    detected <- tryCatch(
        as.integer(parallel::detectCores(logical = TRUE)),
        error = function(e) NA_integer_
    )
    if (length(detected) != 1L || is.na(detected) || detected < 1L) {
        detected <- 1L
    }

    # Matches lavaan's internal validator in lav_options_default.R:
    # maxcpu <- max(1L, parallel::detectCores() - 1L, na.rm = TRUE)
    max_cpu <- max(1L, detected - 1L)
    if (identical(tolower(Sys.getenv("_R_CHECK_LIMIT_CORES_")), "true")) {
        max_cpu <- min(max_cpu, 2L)
    }

    method <- if (identical(.Platform$OS.type, "windows")) "snow" else "multicore"

    if (!isTRUE(use_parallel) || max_cpu <= 1L) {
        return(list(
            parallel = "no",
            ncpus    = 1L,
            detected = as.integer(detected),
            max_cpu  = as.integer(max_cpu),
            auto     = FALSE,
            note     = NULL
        ))
    }

    req <- suppressWarnings(as.integer(req_cores))
    note <- NULL
    if (length(req) != 1L || is.na(req) || req <= 0L) {
        auto_cap <- if (identical(method, "snow")) 8L else 12L
        ncpus <- max(1L, min(max_cpu, auto_cap))
        is_auto <- TRUE
    } else if (req == 1L) {
        return(list(
            parallel = "no",
            ncpus    = 1L,
            detected = as.integer(detected),
            max_cpu  = as.integer(max_cpu),
            auto     = FALSE,
            note     = NULL
        ))
    } else if (req > max_cpu) {
        ncpus <- max_cpu
        is_auto <- FALSE
        note <- sprintf(
            "Requested %d CPU cores exceeds safe limit (%d of %d detected); using %d cores.",
            req, max_cpu, detected, ncpus
        )
    } else {
        ncpus <- req
        is_auto <- FALSE
    }

    if (ncpus <= 1L) {
        method <- "no"
        ncpus <- 1L
    }

    list(
        parallel = method,
        ncpus    = as.integer(ncpus),
        detected = as.integer(detected),
        max_cpu  = as.integer(max_cpu),
        auto     = is_auto,
        note     = note
    )
}

# Package-level bounded in-memory model fit cache (exact identical() matching)
.amos_fit_cache <- new.env(parent = emptyenv())
.amos_fit_cache$entries <- list()

#' Clear the in-memory easySEM model fit cache
#' @return invisible(NULL)
amos_fit_cache_clear <- function() {
    .amos_fit_cache$entries <- list()
    invisible(NULL)
}

#' Retrieve a cached model fit payload using exact C-level key matching
#' @param key_obj Structured list containing all model/data/estimation inputs
#' @return Cached payload list or NULL on miss
amos_fit_cache_get <- function(key_obj) {
    entries <- .amos_fit_cache$entries
    if (length(entries) == 0L) {
        return(NULL)
    }
    for (entry in entries) {
        if (identical(entry$key, key_obj)) {
            return(entry$payload)
        }
    }
    NULL
}

#' Store a fitted model payload in the bounded in-memory LRU-like cache
#' @param key_obj Structured list containing all model/data/estimation inputs
#' @param payload Fitted object and metadata list
#' @param max_entries Maximum retained entries (default 2L)
#' @return invisible(TRUE)
amos_fit_cache_set <- function(key_obj, payload, max_entries = 2L) {
    entries <- .amos_fit_cache$entries
    keep <- list()
    if (length(entries) > 0L) {
        for (entry in entries) {
            if (!identical(entry$key, key_obj)) {
                keep[[length(keep) + 1L]] <- entry
            }
        }
    }
    entries <- c(list(list(key = key_obj, payload = payload)), keep)
    max_n <- max(1L, as.integer(max_entries))
    if (length(entries) > max_n) {
        entries <- entries[seq_len(max_n)]
    }
    .amos_fit_cache$entries <- entries
    invisible(TRUE)
}

#' Safely invoke lavaan::sem via string name inside lavaan namespace
#'
#' Avoids match.call() serialization failures when a function closure
#' (lavaan::sem) is passed directly to do.call() on lavaan 0.6-12 to 0.6-17.
#'
#' @param args Named list of arguments for lavaan::sem
#' @return Fitted lavaan object
amos_call_lavaan_sem <- function(args) {
    do.call("sem", args, envir = asNamespace("lavaan"))
}

#' Extract valid bootstrap coefficient draws matrix from a fitted lavaan object
#'
#' @param fit Fitted lavaan object
#' @return Numeric matrix (R x nfree) with failed/non-finite rows removed, or NULL
amos_extract_boot_draws <- function(fit) {
    bmat <- tryCatch(lavaan::lavInspect(fit, "boot"), error = function(e) NULL)
    if (is.null(bmat) || !is.matrix(bmat) || nrow(bmat) < 2L) {
        return(NULL)
    }
    err_idx <- attr(bmat, "error.idx")
    if (!is.null(err_idx) && length(err_idx) > 0L) {
        err_idx <- suppressWarnings(as.integer(err_idx))
        err_idx <- err_idx[!is.na(err_idx) & err_idx >= 1L & err_idx <= nrow(bmat)]
        if (length(err_idx) > 0L) {
            bmat <- bmat[-err_idx, , drop = FALSE]
        }
    }
    if (nrow(bmat) < 2L) {
        return(NULL)
    }
    keep_rows <- apply(bmat, 1L, function(r) any(is.finite(r)))
    bmat <- bmat[keep_rows, , drop = FALSE]
    if (nrow(bmat) < 2L) {
        return(NULL)
    }
    bmat
}

#' Normal-quantile interpolation matching lavaan bootstrap CI convention
#'
#' @param t_vec Numeric vector of bootstrap draws
#' @param probs Numeric vector of target probabilities in [0, 1]
#' @return Numeric vector of interpolated quantiles matching length(probs)
amos_boot_norm_inter <- function(t_vec, probs) {
    t_fin <- sort(as.numeric(t_vec[is.finite(t_vec)]))
    r_n <- length(t_fin)
    if (r_n == 0L) return(rep(NA_real_, length(probs)))
    if (r_n == 1L) return(rep(t_fin[1L], length(probs)))

    out <- numeric(length(probs))
    for (i in seq_along(probs)) {
        p <- probs[i]
        if (!is.finite(p)) {
            out[i] <- NA_real_
        } else if (p <= 0) {
            out[i] <- t_fin[1L]
        } else if (p >= 1) {
            out[i] <- t_fin[r_n]
        } else {
            rk <- (r_n + 1) * p
            if (rk <= 1) {
                out[i] <- t_fin[1L]
            } else if (rk >= r_n) {
                out[i] <- t_fin[r_n]
            } else {
                k <- as.integer(floor(rk))
                if (k < 1L) k <- 1L
                if (k >= r_n) k <- r_n - 1L
                temp1 <- stats::qnorm(p)
                temp2 <- stats::qnorm(k / (r_n + 1))
                temp3 <- stats::qnorm((k + 1) / (r_n + 1))
                tk <- t_fin[k]
                tk1 <- t_fin[k + 1L]
                if (!is.finite(temp1) || !is.finite(temp2) || !is.finite(temp3) || abs(temp3 - temp2) < 1e-12) {
                    out[i] <- tk + (rk - k) * (tk1 - tk)
                } else {
                    out[i] <- tk + (temp1 - temp2) / (temp3 - temp2) * (tk1 - tk)
                }
            }
        }
    }
    out
}

#' Compute bootstrap SE, z, p, and CI (perc, BC, or norm) from bootstrap draws
#'
#' @param draws Numeric vector of bootstrap realizations for one quantity
#' @param est Numeric point estimate
#' @param level Numeric confidence level in (0, 1) (default 0.95)
#' @param boot_ci_type Character: "perc", "bca.simple" (BC), or "norm"
#' @return List(se, z, pvalue, ci_lower, ci_upper, n_boot)
amos_boot_ci <- function(draws, est, level = 0.95, boot_ci_type = "perc") {
    d <- as.numeric(draws[is.finite(draws)])
    n_b <- length(d)
    if (n_b < 2L || !is.finite(est)) {
        return(list(
            se = NA_real_, z = NA_real_, pvalue = NA_real_,
            ci_lower = NA_real_, ci_upper = NA_real_, n_boot = n_b
        ))
    }

    se_val <- stats::sd(d) * sqrt((n_b - 1) / n_b)
    z_val <- if (is.finite(se_val) && se_val > 0) est / se_val else NA_real_
    p_val <- if (is.finite(z_val)) 2 * stats::pnorm(-abs(z_val)) else NA_real_
    alpha <- (1 - level) / 2
    probs <- c(alpha, 1 - alpha)

    if (!is.finite(stats::var(d)) || stats::var(d) == 0) {
        ci <- c(est, est)
    } else if (identical(boot_ci_type, "bca.simple")) {
        p_less <- sum(d < est) / n_b
        if (p_less <= 0) {
            adj_p <- c(0, 0)
        } else if (p_less >= 1) {
            adj_p <- c(1, 1)
        } else {
            z0 <- stats::qnorm(p_less)
            adj_p <- stats::pnorm(2 * z0 + stats::qnorm(probs))
        }
        ci <- amos_boot_norm_inter(d, adj_p)
    } else if (identical(boot_ci_type, "norm")) {
        bias <- mean(d) - est
        z_crit <- stats::qnorm(1 - alpha)
        ci <- c((est - bias) - z_crit * se_val, (est - bias) + z_crit * se_val)
    } else {
        ci <- amos_boot_norm_inter(d, probs)
    }

    list(
        se = se_val,
        z = z_val,
        pvalue = p_val,
        ci_lower = ci[1L],
        ci_upper = ci[2L],
        n_boot = n_b
    )
}

#' Format human-readable label for lavaan boot.ci.type
#'
#' @param boot_ci_type Character: "perc", "bca.simple", or "norm"
#' @return Character scalar label
amos_format_boot_ci_label <- function(boot_ci_type) {
    switch(
        as.character(boot_ci_type)[1L],
        bca.simple = "BC (bias-corrected)",
        perc       = "percentile",
        norm       = "normal",
        as.character(boot_ci_type)[1L]
    )
}

#' Extract standardizedSolution with lavaan-version-aware bootstrap CI handling
#'
#' On lavaan >= 0.7, explicitly passes boot_ci_type / boot.ci.type so Std. CIs
#' match the unstandardized CI method. On lavaan < 0.7, documents clearly that
#' Std. CIs use symmetric Delta-method normal approximation.
#'
#' @param fit Fitted lavaan object
#' @param level Numeric confidence level in (0, 1)
#' @param se_opt Character SE option (e.g. "bootstrap", "default")
#' @param boot_ci_type Character: "perc", "bca.simple", or "norm"
#' @return List(std_sol, method_label, lavaan_version, is_boot_std)
amos_extract_std_solution <- function(fit, level = 0.95, se_opt = "default", boot_ci_type = "perc") {
    lav_ver <- tryCatch(as.character(utils::packageVersion("lavaan")), error = function(e) "unknown")
    ss_formals <- tryCatch(names(formals(lavaan::standardizedSolution)), error = function(e) character(0))

    ss_args <- list(object = fit, ci = TRUE, level = level)
    is_boot_std <- FALSE

    if (identical(se_opt, "bootstrap")) {
        if ("boot_ci_type" %in% ss_formals) {
            ss_args$boot_ci_type <- boot_ci_type
            method_lbl <- paste0("Bootstrap ", amos_format_boot_ci_label(boot_ci_type), " (lavaan ", lav_ver, ")")
            is_boot_std <- TRUE
        } else if ("boot.ci.type" %in% ss_formals) {
            ss_args$boot.ci.type <- boot_ci_type
            method_lbl <- paste0("Bootstrap ", amos_format_boot_ci_label(boot_ci_type), " (lavaan ", lav_ver, ")")
            is_boot_std <- TRUE
        } else {
            method_lbl <- paste0(
                "Delta-method normal approx. (lavaan ", lav_ver,
                "; bootstrap Std. CIs require lavaan >= 0.7)"
            )
            is_boot_std <- FALSE
        }
    } else {
        method_lbl <- paste0("Delta-method (lavaan ", lav_ver, ")")
    }

    std_sol <- tryCatch(
        suppressWarnings(do.call("standardizedSolution", ss_args, envir = asNamespace("lavaan"))),
        error = function(e) NULL
    )

    list(
        std_sol = std_sol,
        method_label = method_lbl,
        lavaan_version = lav_ver,
        is_boot_std = is_boot_std
    )
}

