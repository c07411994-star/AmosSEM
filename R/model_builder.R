# ==============================================================================
# AmosSEM: Model Syntax Builder & Automatic Mediation Path Tracer
# Converts native jamovi GUI inputs into clean lavaan syntax.
# ==============================================================================

#' Safely format a variable name for lavaan syntax
#' @param name Character scalar
#' @return Character scalar safe for lavaan
amos_safe_var <- function(name) {
    nm <- trimws(as.character(name))
    if (!nzchar(nm)) return("")
    # lavaan's tokenizer accepts bare Unicode letters/digits/underscore/dot
    # ([_.[:alpha:]][_.[:alnum:]]*) and rejects backticks around them.
    if (grepl("^[_.[:alpha:]][_.[:alnum:]]*$", nm)) {
        return(nm)
    }
    paste0("`", gsub("`", "", nm, fixed = TRUE), "`")
}

#' Check whether a variable name is a valid bare lavaan/R identifier
#' @param nm Character scalar
#' @return Logical scalar
amos_is_lavaan_id <- function(nm) {
    s <- trimws(as.character(nm))
    if (length(s) != 1L || is.na(s) || !nzchar(s)) return(FALSE)
    reserved <- c(
        "NA", "TRUE", "FALSE", "NULL", "Inf", "NaN",
        "if", "else", "repeat", "while", "function", "for", "in", "next", "break",
        "NA_integer_", "NA_real_", "NA_complex_", "NA_character_"
    )
    if (s %in% reserved) return(FALSE)
    # Bare Unicode letters/digits/underscore/dot are accepted by lavaan natively
    grepl("^[_.[:alpha:]][_.[:alnum:]]*$", s)
}

#' Build a collision-free bidirectional alias map for non-identifier variable names
#' @param names_vec Character vector of all variable and factor names
#' @return List(orig_to_alias, alias_to_orig, has_aliases)
amos_build_alias_map <- function(names_vec) {
    raw <- unique(trimws(as.character(names_vec)))
    raw <- raw[!is.na(raw) & nzchar(raw)]
    if (length(raw) == 0L) {
        return(list(orig_to_alias = list(), alias_to_orig = list(), has_aliases = FALSE))
    }

    is_ok <- vapply(raw, amos_is_lavaan_id, logical(1))
    used <- unique(raw[is_ok])
    orig_to_alias <- list()
    alias_to_orig <- list()
    idx <- 0L

    for (nm in raw[!is_ok]) {
        idx <- idx + 1L
        slug <- gsub("[^A-Za-z0-9_]+", "_", nm)
        slug <- gsub("^_+|_+$", "", slug)
        base <- if (nzchar(slug)) paste0("v_", slug) else paste0("v_var_", idx)
        cand <- base
        suffix <- 2L
        while (cand %in% used) {
            cand <- paste0(base, "_", suffix)
            suffix <- suffix + 1L
        }
        used <- c(used, cand)
        orig_to_alias[[nm]] <- cand
        alias_to_orig[[cand]] <- nm
    }

    list(
        orig_to_alias = orig_to_alias,
        alias_to_orig = alias_to_orig,
        has_aliases = length(alias_to_orig) > 0L
    )
}

#' Apply an orig_to_alias mapping to a character vector
#' @param vec Character vector
#' @param orig_to_alias Named list mapping original names to internal aliases
#' @return Character vector with mapped entries replaced
amos_apply_alias_vec <- function(vec, orig_to_alias) {
    if (is.null(vec) || length(vec) == 0L || length(orig_to_alias) == 0L) {
        return(vec)
    }
    vapply(as.character(vec), function(x) {
        tx <- trimws(x)
        if (!is.na(tx) && nzchar(tx) && (tx %in% names(orig_to_alias))) {
            as.character(orig_to_alias[[tx]])
        } else {
            x
        }
    }, character(1), USE.NAMES = FALSE)
}

#' Alias all non-identifier variable/factor names across model inputs for lavaan
#'
#' Handles names containing spaces, hyphens, parentheses, or leading digits
#' (e.g., "BO total", "TI-6") without touching bare Unicode/CJK identifiers.
#'
#' @return List of aliased inputs plus alias_map
amos_alias_model_inputs <- function(
    df_raw,
    factors = list(),
    paths = list(),
    covariances = list(),
    mediations = list(),
    moderations = list(),
    control_vars = character(0),
    group_var = "",
    custom_syntax = "",
    obs_vars = character(0)
) {
    extract_strs <- function(val) {
        if (is.null(val)) return(character(0))
        u <- unlist(val, use.names = FALSE)
        if (length(u) == 0L) return(character(0))
        s <- trimws(as.character(u))
        s[!is.na(s) & nzchar(s)]
    }

    all_names <- c(names(df_raw), extract_strs(obs_vars), extract_strs(control_vars), extract_strs(group_var))
    if (!is.null(factors) && length(factors) > 0L) {
        for (f in factors) {
            if (is.null(f)) next
            all_names <- c(all_names, extract_strs(f$label), extract_strs(f$vars))
        }
    }
    if (!is.null(paths) && length(paths) > 0L) {
        for (p in paths) {
            if (is.null(p)) next
            all_names <- c(all_names, extract_strs(p$from), extract_strs(p$to))
        }
    }
    if (!is.null(covariances) && length(covariances) > 0L) {
        for (cv in covariances) {
            if (is.null(cv)) next
            all_names <- c(all_names, extract_strs(cv$var1), extract_strs(cv$var2))
        }
    }
    if (!is.null(mediations) && length(mediations) > 0L) {
        for (md in mediations) {
            if (is.null(md)) next
            all_names <- c(all_names, extract_strs(md$predictor), extract_strs(md$mediator), extract_strs(md$outcome))
        }
    }
    if (!is.null(moderations) && length(moderations) > 0L) {
        for (mo in moderations) {
            if (is.null(mo)) next
            all_names <- c(all_names, extract_strs(mo$predictor), extract_strs(mo$outcome), extract_strs(mo$moderator))
        }
    }

    alias_map <- amos_build_alias_map(all_names)
    o2a <- alias_map$orig_to_alias

    if (!isTRUE(alias_map$has_aliases)) {
        return(list(
            df            = df_raw,
            factors       = if (is.null(factors)) list() else factors,
            paths         = if (is.null(paths)) list() else paths,
            covariances   = if (is.null(covariances)) list() else covariances,
            mediations    = if (is.null(mediations)) list() else mediations,
            moderations   = if (is.null(moderations)) list() else moderations,
            control_vars  = control_vars,
            group_var     = group_var,
            obs_vars      = obs_vars,
            custom_syntax = if (is.null(custom_syntax)) "" else as.character(custom_syntax),
            alias_map     = alias_map
        ))
    }

    map_scalar <- function(val) {
        if (is.null(val)) return(val)
        s <- trimws(as.character(val)[1L])
        if (!is.na(s) && nzchar(s) && (s %in% names(o2a))) as.character(o2a[[s]]) else val
    }
    map_term_val <- function(val) {
        if (is.null(val)) return(val)
        if (is.list(val)) {
            lapply(val, function(el) {
                if (is.character(el) || is.factor(el)) amos_apply_alias_vec(el, o2a) else el
            })
        } else {
            amos_apply_alias_vec(val, o2a)
        }
    }

    df_out <- df_raw
    if (!is.null(df_out) && ncol(df_out) > 0L) {
        names(df_out) <- amos_apply_alias_vec(names(df_out), o2a)
    }

    factors_out <- if (is.null(factors) || length(factors) == 0L) list() else lapply(factors, function(f) {
        if (is.null(f)) return(f)
        f$label <- map_scalar(f$label)
        if (!is.null(f$vars)) f$vars <- amos_apply_alias_vec(f$vars, o2a)
        f
    })

    paths_out <- if (is.null(paths) || length(paths) == 0L) list() else lapply(paths, function(p) {
        if (is.null(p)) return(p)
        p$from <- map_scalar(p$from)
        p$to <- map_scalar(p$to)
        p
    })

    covs_out <- if (is.null(covariances) || length(covariances) == 0L) list() else lapply(covariances, function(cv) {
        if (is.null(cv)) return(cv)
        cv$var1 <- map_scalar(cv$var1)
        cv$var2 <- map_scalar(cv$var2)
        cv
    })

    meds_out <- if (is.null(mediations) || length(mediations) == 0L) list() else lapply(mediations, function(md) {
        if (is.null(md)) return(md)
        md$predictor <- map_term_val(md$predictor)
        md$mediator <- map_term_val(md$mediator)
        md$outcome <- map_term_val(md$outcome)
        md
    })

    mods_out <- if (is.null(moderations) || length(moderations) == 0L) list() else lapply(moderations, function(mo) {
        if (is.null(mo)) return(mo)
        mo$predictor <- map_term_val(mo$predictor)
        mo$outcome <- map_term_val(mo$outcome)
        mo$moderator <- map_term_val(mo$moderator)
        mo
    })

    ctrl_out <- if (is.null(control_vars)) character(0) else amos_apply_alias_vec(control_vars, o2a)
    gv_out <- if (!is.null(group_var) && nzchar(as.character(group_var))) map_scalar(group_var) else ""
    obs_out <- if (is.null(obs_vars)) character(0) else amos_apply_alias_vec(obs_vars, o2a)

    syn_out <- if (is.null(custom_syntax)) "" else as.character(custom_syntax)
    if (nzchar(syn_out)) {
        orig_keys <- names(o2a)
        orig_keys <- orig_keys[order(nchar(orig_keys), decreasing = TRUE)]
        for (ok in orig_keys) {
            quoted <- paste0("`", ok, "`")
            if (grepl(quoted, syn_out, fixed = TRUE)) {
                syn_out <- gsub(quoted, as.character(o2a[[ok]]), syn_out, fixed = TRUE)
            }
        }
    }

    list(
        df            = df_out,
        factors       = factors_out,
        paths         = paths_out,
        covariances   = covs_out,
        mediations    = meds_out,
        moderations   = mods_out,
        control_vars  = ctrl_out,
        group_var     = gv_out,
        obs_vars      = obs_out,
        custom_syntax = syn_out,
        alias_map     = alias_map
    )
}

#' Sanitize a label for lavaan parameter naming
#' @param lbl Character scalar
#' @return Character scalar
amos_safe_label <- function(lbl) {
    s <- trimws(as.character(lbl))
    if (!nzchar(s)) return("")
    s <- gsub("[^A-Za-z0-9_]", "_", s)
    if (grepl("^[0-9]", s)) s <- paste0("p_", s)
    s
}

#' Find all simple directed paths of length >= 2 in a DAG (for mediation)
#' @param edges data.frame with columns from, to, eff_label
#' @param max_depth integer maximum path length to prevent explosion
#' @param exclude_sources character vector of source nodes to ignore (e.g., control variables)
#' @return list of path records
amos_find_mediation_paths <- function(edges, max_depth = 5L, exclude_sources = character(0)) {
    if (is.null(edges) || nrow(edges) == 0L) return(list())

    nodes <- unique(c(edges$from, edges$to))
    adj <- list()
    for (i in seq_len(nrow(edges))) {
        u <- edges$from[i]
        v <- edges$to[i]
        lbl <- if ("eff_label" %in% names(edges)) edges$eff_label[i] else ""
        adj[[u]] <- append(adj[[u]], list(list(to = v, label = lbl)))
    }

    found <- list()

    dfs <- function(curr, visited, edge_labels) {
        if (length(edge_labels) >= max_depth) return()
        nbrs <- adj[[curr]]
        if (is.null(nbrs) || length(nbrs) == 0L) return()
        for (nb in nbrs) {
            nxt <- nb$to
            if (nxt %in% visited) next # avoid cycles
            new_visited <- c(visited, nxt)
            new_labels <- c(edge_labels, nb$label)
            if (length(new_labels) >= 2L) {
                found[[length(found) + 1L]] <<- list(
                    source = new_visited[1L],
                    target = nxt,
                    nodes = new_visited,
                    labels = new_labels
                )
            }
            dfs(nxt, new_visited, new_labels)
        }
    }

    for (start_node in nodes) {
        if (start_node %in% exclude_sources || grepl("^Mod_(.+_x_.+|int_[0-9]+)$", start_node)) next
        dfs(start_node, start_node, character(0))
    }

    found
}

#' Build complete lavaan syntax and structural metadata from jamovi options
#'
#' @param factors List of factor definitions: list(list(label="F1", vars=c(...)), ...)
#' @param paths List of structural paths: list(list(from="F1", to="F2", label="a"), ...)
#' @param covariances List of covariances: list(list(var1="x1", var2="x2"), ...)
#' @param definedParams List of custom defined parameters: list(list(name="ab", expr="a*b"), ...)
#' @param customSyntax Character scalar of extra lavaan lines
#' @param autoIndirect Logical, whether to auto-generate indirect & total effects
#' @param autoParallelCov Logical, auto-add M_i ~~ M_j for parallel mediators sharing (X, Y) with no directed path between them
#' @param n_groups Integer, number of groups (1 for single-group)
#' @param control_vars Character vector of control variable column names (excluded from auto mediation/labels)
#' @param exclude_sources Character vector of additional source nodes to exclude from auto mediation (e.g., pure moderators W)
#' @param display_map Named list mapping internal alias/synthetic names to display labels
#' @param autoExogCov Logical, free covariances between exogenous latent factors and exogenous observed predictors.
#'   lavaan does not add these automatically, so omitting them silently fixes the correlations to 0.
#' @param treat_ordered Logical, ordinal/WLSMV mode (covariances are not added; pairs are returned for a warning)
#' @param exog_cov_exclude Character vector of observed predictors to leave alone (e.g., controls when the user opted out)
#' @return List with syntax, latents, edges, covs, indirect_meta, auto_parallel_covs, has_model
amos_build_model <- function(
    factors = list(),
    paths = list(),
    covariances = list(),
    definedParams = list(),
    customSyntax = "",
    autoIndirect = FALSE,
    autoParallelCov = FALSE,
    n_groups = 1L,
    control_vars = character(0),
    exclude_sources = character(0),
    display_map = list(),
    autoExogCov = TRUE,
    treat_ordered = FALSE,
    exog_cov_exclude = character(0)
) {
    lines <- character(0)
    latents <- list()
    all_exclude_sources <- unique(c(as.character(control_vars), as.character(exclude_sources)))
    disp_nm <- function(x) {
        s <- as.character(x)[1L]
        if (!is.null(display_map) && length(display_map) > 0L && !is.na(s) && (s %in% names(display_map))) {
            return(as.character(display_map[[s]]))
        }
        s
    }

    # Local ASCII slug helper (avoids load-order dependency on controls.R)
    slug_ascii <- function(x) {
        s <- gsub("[^A-Za-z0-9]+", "_", trimws(as.character(x)))
        s <- gsub("^_+|_+$", "", s)
        s
    }

    # 1. Measurement Model (Latent Variables: =~)
    meas_lines <- character(0)
    if (length(factors) > 0L) {
        for (i in seq_along(factors)) {
            f <- factors[[i]]
            lbl <- trimws(as.character(if (is.null(f$label)) "" else f$label))
            vars <- as.character(if (is.null(f$vars)) character(0) else f$vars)
            vars <- vars[nzchar(trimws(vars))]
            if (!nzchar(lbl) || length(vars) == 0L) next
            safe_lbl <- amos_safe_var(lbl)
            safe_vars <- vapply(vars, amos_safe_var, character(1))
            latents[[lbl]] <- vars
            meas_lines <- c(meas_lines, paste0(safe_lbl, " =~ ", paste(safe_vars, collapse = " + ")))
        }
    }
    if (length(meas_lines) > 0L) {
        lines <- c(lines, "# Measurement Model (Latent Variables)", meas_lines, "")
    }

    # 2. Structural Model (Regressions: ~)
    # Pass 1: collect raw structural edges preserving user-defined labels
    edge_from <- character(0)
    edge_to <- character(0)
    edge_user_label <- character(0)
    edge_eff_label <- character(0)

    if (length(paths) > 0L) {
        for (i in seq_along(paths)) {
            p <- paths[[i]]
            fr <- trimws(as.character(if (is.null(p$from)) "" else p$from))
            to <- trimws(as.character(if (is.null(p$to)) "" else p$to))
            ul <- amos_safe_label(if (is.null(p$label)) "" else p$label)
            if (!nzchar(fr) || !nzchar(to) || identical(fr, to)) next

            edge_from <- c(edge_from, fr)
            edge_to <- c(edge_to, to)
            edge_user_label <- c(edge_user_label, ul)
            edge_eff_label <- c(edge_eff_label, ul)
        }
    }

    edges_df <- data.frame(
        from = edge_from,
        to = edge_to,
        user_label = edge_user_label,
        eff_label = edge_eff_label,
        stringsAsFactors = FALSE
    )

    # Pass 2: When autoIndirect = TRUE in single-group mode, first trace mediation chains
    # on raw edges and ONLY assign b_k labels to edges participating in a mediation chain
    # or direct edge of a mediated (source, target) pair (keeps simple regressions clean!).
    raw_med_paths <- list()
    if (isTRUE(autoIndirect) && nrow(edges_df) > 0L && n_groups <= 1L) {
        raw_med_paths <- amos_find_mediation_paths(edges_df, exclude_sources = all_exclude_sources)
        if (length(raw_med_paths) > 0L) {
            part_keys <- character(0)
            for (m in raw_med_paths) {
                nds <- m$nodes
                if (length(nds) >= 2L) {
                    for (k in seq_len(length(nds) - 1L)) {
                        part_keys <- c(part_keys, paste0(nds[k], "->", nds[k + 1L]))
                    }
                }
                part_keys <- c(part_keys, paste0(m$source, "->", m$target))
            }
            part_keys <- unique(part_keys)

            used_edge_lbls <- unique(edges_df$eff_label[nzchar(edges_df$eff_label)])
            b_counter <- 0L
            for (i in seq_len(nrow(edges_df))) {
                ek <- paste0(edges_df$from[i], "->", edges_df$to[i])
                if ((ek %in% part_keys) &&
                    !nzchar(edges_df$eff_label[i]) &&
                    !(edges_df$from[i] %in% all_exclude_sources)) {
                    b_counter <- b_counter + 1L
                    cand <- paste0("b_", b_counter)
                    while (cand %in% used_edge_lbls) {
                        b_counter <- b_counter + 1L
                        cand <- paste0("b_", b_counter)
                    }
                    edges_df$eff_label[i] <- cand
                    used_edge_lbls <- c(used_edge_lbls, cand)
                }
            }
        }
    }

    if (nrow(edges_df) > 0L) {
        reg_lines <- character(0)
        outcomes <- unique(edges_df$to)
        for (y in outcomes) {
            sub <- edges_df[edges_df$to == y, , drop = FALSE]
            rhs_terms <- character(nrow(sub))
            for (k in seq_len(nrow(sub))) {
                x_safe <- amos_safe_var(sub$from[k])
                lbl <- sub$eff_label[k]
                # Avoid unintentionally constraining across groups when n_groups > 1
                if (nzchar(lbl) && n_groups <= 1L) {
                    rhs_terms[k] <- paste0(lbl, "*", x_safe)
                } else {
                    rhs_terms[k] <- x_safe
                }
            }
            reg_lines <- c(reg_lines, paste0(amos_safe_var(y), " ~ ", paste(rhs_terms, collapse = " + ")))
        }
        lines <- c(lines, "# Structural Model (Regressions)", reg_lines, "")
    }

    # Auto-add disturbance covariances M_i ~~ M_j for parallel mediators sharing (X, Y)
    # when NO directed path (direct or transitive) links M_i and M_j (Preacher & Hayes, 2008).
    auto_parallel_covs <- character(0)
    if (isTRUE(autoIndirect) && isTRUE(autoParallelCov) && length(raw_med_paths) > 0L && nrow(edges_df) > 0L) {
        dir_adj <- list()
        for (i in seq_len(nrow(edges_df))) {
            u <- edges_df$from[i]
            v <- edges_df$to[i]
            dir_adj[[u]] <- unique(c(dir_adj[[u]], v))
        }
        can_reach <- function(start_node, target_node) {
            if (identical(start_node, target_node)) return(TRUE)
            queue <- dir_adj[[start_node]]
            if (is.null(queue) || length(queue) == 0L) return(FALSE)
            visited <- start_node
            while (length(queue) > 0L) {
                curr <- queue[1L]
                queue <- queue[-1L]
                if (identical(curr, target_node)) return(TRUE)
                if (curr %in% visited) next
                visited <- c(visited, curr)
                nbrs <- dir_adj[[curr]]
                if (!is.null(nbrs) && length(nbrs) > 0L) {
                    queue <- c(queue, setdiff(nbrs, visited))
                }
            }
            FALSE
        }

        existing_cov_keys <- character(0)
        if (length(covariances) > 0L) {
            for (cv in covariances) {
                v1 <- trimws(as.character(if (is.null(cv$var1)) "" else cv$var1))
                v2 <- trimws(as.character(if (is.null(cv$var2)) "" else cv$var2))
                if (nzchar(v1) && nzchar(v2) && !identical(v1, v2)) {
                    existing_cov_keys <- c(existing_cov_keys, paste(sort(c(v1, v2)), collapse = "|||"))
                }
            }
        }

        pair_keys_p <- unique(vapply(raw_med_paths, function(m) paste0(m$source, "|||", m$target), character(1)))
        for (pk in pair_keys_p) {
            sub_p <- Filter(function(m) paste0(m$source, "|||", m$target) == pk && length(m$nodes) == 3L, raw_med_paths)
            if (length(sub_p) < 2L) next
            mids <- unique(vapply(sub_p, function(m) m$nodes[2L], character(1)))
            mids <- mids[!(mids %in% all_exclude_sources) & !grepl("^Mod_(.+_x_.+|int_[0-9]+)$", mids)]
            if (length(mids) < 2L) next
            for (a in seq_len(length(mids) - 1L)) {
                for (b in seq.int(a + 1L, length(mids))) {
                    m1 <- mids[a]
                    m2 <- mids[b]
                    if (can_reach(m1, m2) || can_reach(m2, m1)) next
                    ck <- paste(sort(c(m1, m2)), collapse = "|||")
                    if (!(ck %in% existing_cov_keys)) {
                        covariances[[length(covariances) + 1L]] <- list(var1 = m1, var2 = m2)
                        existing_cov_keys <- c(existing_cov_keys, ck)
                        auto_parallel_covs <- c(auto_parallel_covs, paste0(disp_nm(m1), " ↔ ", disp_nm(m2)))
                    }
                }
            }
        }
    }

    # Free exogenous latent <-> exogenous observed covariances for every structural model,
    # not only those with moderation or controls. obs1 ~~ obs2 is never written, so lavaan
    # keeps fixed.x = TRUE for the observed predictors.
    auto_exog_covs <- character(0)
    omitted_exog_covs <- character(0)
    if (isTRUE(autoExogCov) && length(latents) > 0L && nrow(edges_df) > 0L) {
        lat_nms <- names(latents)
        lat_rhs <- unique(unlist(latents, use.names = FALSE))
        exog_lats <- setdiff(lat_nms, c(edges_df$to, lat_rhs))
        exog_obs <- setdiff(unique(edges_df$from), c(edges_df$to, lat_nms, lat_rhs, as.character(exog_cov_exclude)))
        pair_key <- function(v1, v2) paste(sort(c(v1, v2)), collapse = "|||")

        user_keys <- character(0)
        for (cv in covariances) {
            v1 <- trimws(as.character(if (is.null(cv$var1)) "" else cv$var1))
            v2 <- trimws(as.character(if (is.null(cv$var2)) "" else cv$var2))
            if (nzchar(v1) && nzchar(v2)) user_keys <- c(user_keys, pair_key(v1, v2))
        }
        # Respect pairs the user already specified (e.g., "F ~~ 0*Z") in custom lavaan syntax
        cs_lines <- unlist(strsplit(paste(as.character(customSyntax), collapse = "\n"), "[\n;]"))
        cs_lines <- sub("[#!].*$", "", cs_lines)
        for (ln in cs_lines[grepl("~~", cs_lines, fixed = TRUE)]) {
            sides <- strsplit(ln, "~~", fixed = TRUE)[[1L]]
            if (length(sides) != 2L) next
            clean <- function(z) trimws(gsub("`", "", sub("^.*\\*", "", z), fixed = TRUE))
            lhs <- clean(strsplit(sides[1L], "+", fixed = TRUE)[[1L]])
            rhs <- clean(strsplit(sides[2L], "+", fixed = TRUE)[[1L]])
            for (l1 in lhs) for (r1 in rhs) user_keys <- c(user_keys, pair_key(l1, r1))
        }

        for (lv in exog_lats) {
            for (ov in exog_obs) {
                if (pair_key(lv, ov) %in% user_keys) next
                desc <- paste0(disp_nm(lv), " ↔ ", disp_nm(ov))
                if (isTRUE(treat_ordered)) {
                    omitted_exog_covs <- c(omitted_exog_covs, desc)
                } else {
                    covariances[[length(covariances) + 1L]] <- list(var1 = lv, var2 = ov)
                    auto_exog_covs <- c(auto_exog_covs, desc)
                }
            }
        }
    }

    # 3. Explicit Covariances / Error Correlations (~~)
    cov_v1 <- character(0)
    cov_v2 <- character(0)
    cov_lines <- character(0)
    if (length(covariances) > 0L) {
        for (i in seq_along(covariances)) {
            cv <- covariances[[i]]
            v1 <- trimws(as.character(if (is.null(cv$var1)) "" else cv$var1))
            v2 <- trimws(as.character(if (is.null(cv$var2)) "" else cv$var2))
            if (!nzchar(v1) || !nzchar(v2)) next
            cov_v1 <- c(cov_v1, v1)
            cov_v2 <- c(cov_v2, v2)
            cov_lines <- c(cov_lines, paste0(amos_safe_var(v1), " ~~ ", amos_safe_var(v2)))
        }
    }
    covs_df <- data.frame(var1 = cov_v1, var2 = cov_v2, stringsAsFactors = FALSE)
    if (length(cov_lines) > 0L) {
        lines <- c(lines, "# Covariances & Error Correlations", cov_lines, "")
    }

    # 4. Automatic Direct, Indirect & Total Effects (Single-Group Mediation)
    indirect_meta <- data.frame(
        label = character(0),
        effectType = character(0),
        pathDesc = character(0),
        formula = character(0),
        source = character(0),
        target = character(0),
        stringsAsFactors = FALSE
    )

    used_def_labels <- unique(edges_df$eff_label[nzchar(edges_df$eff_label)])
    alloc_def_label <- function(prefix, src, tgt, pair_idx) {
        s_src <- slug_ascii(src)
        s_tgt <- slug_ascii(tgt)
        base <- if (nzchar(s_src) && nzchar(s_tgt)) {
            paste0(prefix, "_", s_src, "_", s_tgt)
        } else {
            paste0(prefix, "_", pair_idx)
        }
        if (grepl("^[0-9]", base)) base <- paste0("p_", base)
        cand <- base
        suffix <- 2L
        while (cand %in% used_def_labels) {
            cand <- paste0(base, "_", suffix)
            suffix <- suffix + 1L
        }
        used_def_labels <<- c(used_def_labels, cand)
        cand
    }

    def_lines <- character(0)
    if (isTRUE(autoIndirect) && nrow(edges_df) > 0L && n_groups <= 1L && length(raw_med_paths) > 0L) {
        med_paths <- amos_find_mediation_paths(edges_df, exclude_sources = all_exclude_sources)
        if (length(med_paths) > 0L) {
            pair_keys <- unique(vapply(med_paths, function(m) paste0(m$source, "|||", m$target), character(1)))
            ind_counter <- 0L
            for (pair_idx in seq_along(pair_keys)) {
                pk <- pair_keys[pair_idx]
                parts <- strsplit(pk, "|||", fixed = TRUE)[[1L]]
                src <- parts[1L]
                tgt <- parts[2L]
                src_disp <- disp_nm(src)
                tgt_disp <- disp_nm(tgt)
                sub_meds <- Filter(function(m) m$source == src && m$target == tgt, med_paths)

                # Direct path if exists
                direct_rows <- edges_df[edges_df$from == src & edges_df$to == tgt, , drop = FALSE]
                direct_lbl <- if (nrow(direct_rows) > 0L) direct_rows$eff_label[1L] else ""

                if (nzchar(direct_lbl)) {
                    dir_name <- alloc_def_label("dir", src, tgt, pair_idx)
                    def_lines <- c(def_lines, paste0(dir_name, " := ", direct_lbl))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = dir_name,
                        effectType = "Direct",
                        pathDesc = paste0(src_disp, " → ", tgt_disp),
                        formula = direct_lbl,
                        source = src,
                        target = tgt,
                        stringsAsFactors = FALSE
                    ))
                }

                ind_names <- character(0)
                for (m in sub_meds) {
                    if (any(!nzchar(m$labels))) next
                    ind_counter <- ind_counter + 1L
                    ind_name <- paste0("ind_", ind_counter)
                    while (ind_name %in% used_def_labels) {
                        ind_counter <- ind_counter + 1L
                        ind_name <- paste0("ind_", ind_counter)
                    }
                    used_def_labels <- c(used_def_labels, ind_name)
                    expr <- paste(m$labels, collapse = " * ")
                    def_lines <- c(def_lines, paste0(ind_name, " := ", expr))
                    ind_names <- c(ind_names, ind_name)
                    node_disps <- vapply(m$nodes, disp_nm, character(1))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = ind_name,
                        effectType = "Specific Indirect",
                        pathDesc = paste(node_disps, collapse = " → "),
                        formula = expr,
                        source = src,
                        target = tgt,
                        stringsAsFactors = FALSE
                    ))
                }

                # Total indirect (if more than one indirect path)
                if (length(ind_names) > 1L) {
                    tot_ind_name <- alloc_def_label("tot_ind", src, tgt, pair_idx)
                    tot_ind_expr <- paste(ind_names, collapse = " + ")
                    def_lines <- c(def_lines, paste0(tot_ind_name, " := ", tot_ind_expr))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = tot_ind_name,
                        effectType = "Total Indirect",
                        pathDesc = paste0(src_disp, " → ", tgt_disp, " (all indirect)"),
                        formula = tot_ind_expr,
                        source = src,
                        target = tgt,
                        stringsAsFactors = FALSE
                    ))
                }

                # Total effect (direct + all indirect)
                tot_terms <- c(if (nzchar(direct_lbl)) direct_lbl else character(0), ind_names)
                if (length(tot_terms) >= 1L) {
                    tot_name <- alloc_def_label("total", src, tgt, pair_idx)
                    tot_expr <- paste(tot_terms, collapse = " + ")
                    def_lines <- c(def_lines, paste0(tot_name, " := ", tot_expr))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = tot_name,
                        effectType = "Total",
                        pathDesc = paste0(src_disp, " → ", tgt_disp, " (total)"),
                        formula = tot_expr,
                        source = src,
                        target = tgt,
                        stringsAsFactors = FALSE
                    ))
                }
            }
        }
    }

    # 5. Custom Defined Parameters (:=)
    if (length(definedParams) > 0L) {
        for (i in seq_along(definedParams)) {
            dp <- definedParams[[i]]
            nm <- amos_safe_label(if (is.null(dp$name)) "" else dp$name)
            ex <- trimws(as.character(if (is.null(dp$expr)) "" else dp$expr))
            if (!nzchar(nm) || !nzchar(ex)) next
            def_lines <- c(def_lines, paste0(nm, " := ", ex))
            indirect_meta <- rbind(indirect_meta, data.frame(
                label = nm,
                effectType = "Custom Defined",
                pathDesc = ex,
                formula = ex,
                source = "",
                target = "",
                stringsAsFactors = FALSE
            ))
        }
    }

    if (length(def_lines) > 0L) {
        lines <- c(lines, "# Defined Parameters (Mediation / Indirect & Total Effects)", def_lines, "")
    }

    # 6. Extra Custom lavaan Syntax
    extra <- trimws(as.character(if (is.null(customSyntax)) "" else customSyntax))
    if (nzchar(extra)) {
        lines <- c(lines, "# Custom lavaan Syntax", extra, "")
    }

    syntax <- trimws(paste(lines, collapse = "\n"))
    has_model <- nzchar(syntax)

    latent_names <- names(latents)
    all_rhs <- if (length(latents) > 0L) unique(unlist(latents, use.names = FALSE)) else character(0)
    observed_indicators <- setdiff(all_rhs, latent_names)
    second_order_latents <- character(0)
    first_order_latents <- character(0)
    for (lnm in latent_names) {
        if (any(latents[[lnm]] %in% latent_names)) {
            second_order_latents <- c(second_order_latents, lnm)
        } else {
            first_order_latents <- c(first_order_latents, lnm)
        }
    }
    all_observed <- unique(c(
        observed_indicators,
        setdiff(c(edges_df$from, edges_df$to, covs_df$var1, covs_df$var2), latent_names)
    ))

    list(
        syntax = syntax,
        latents = latents,
        first_order_latents = first_order_latents,
        second_order_latents = second_order_latents,
        observed_indicators = observed_indicators,
        all_observed = all_observed,
        edges = edges_df,
        covs = covs_df,
        indirect_meta = indirect_meta,
        auto_parallel_covs = unique(auto_parallel_covs),
        auto_exog_covs = unique(auto_exog_covs),
        omitted_exog_covs = unique(omitted_exog_covs),
        has_model = has_model
    )
}
