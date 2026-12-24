# ==============================================================================
# AmosSEM: Parallel Bootstrap Resolution & Bounded In-Memory Fit Cache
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

#' Clear the in-memory AmosSEM model fit cache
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
