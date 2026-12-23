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
    if (grepl("^[A-Za-z.][A-Za-z0-9._]*$", nm)) {
        return(nm)
    }
    paste0("`", gsub("`", "", nm, fixed = TRUE), "`")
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
        lbl <- edges$eff_label[i]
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
        if (start_node %in% exclude_sources || grepl("^Mod_.+_x_.+$", start_node)) next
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
#' @param n_groups Integer, number of groups (1 for single-group)
#' @param control_vars Character vector of control variable column names (excluded from auto mediation/labels)
#' @return List with syntax, latents, edges, covs, indirect_meta, has_model
amos_build_model <- function(
    factors = list(),
    paths = list(),
    covariances = list(),
    definedParams = list(),
    customSyntax = "",
    autoIndirect = FALSE,
    n_groups = 1L,
    control_vars = character(0)
) {
    lines <- character(0)
    latents <- list()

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

            # Assign automatic label only when needed for single-group autoIndirect
            # (skip control variable edges so lavaan syntax remains clean)
            eff_lbl <- ul
            if (!nzchar(eff_lbl) && isTRUE(autoIndirect) && n_groups <= 1L && !(fr %in% control_vars)) {
                eff_lbl <- paste0("b_", length(edge_from) + 1L)
            }

            edge_from <- c(edge_from, fr)
            edge_to <- c(edge_to, to)
            edge_user_label <- c(edge_user_label, ul)
            edge_eff_label <- c(edge_eff_label, eff_lbl)
        }
    }

    edges_df <- data.frame(
        from = edge_from,
        to = edge_to,
        user_label = edge_user_label,
        eff_label = edge_eff_label,
        stringsAsFactors = FALSE
    )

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
        stringsAsFactors = FALSE
    )

    def_lines <- character(0)
    if (isTRUE(autoIndirect) && nrow(edges_df) > 0L && n_groups <= 1L) {
        med_paths <- amos_find_mediation_paths(edges_df, exclude_sources = control_vars)
        if (length(med_paths) > 0L) {
            pair_keys <- unique(vapply(med_paths, function(m) paste0(m$source, "|||", m$target), character(1)))
            ind_counter <- 0L
            for (pk in pair_keys) {
                parts <- strsplit(pk, "|||", fixed = TRUE)[[1L]]
                src <- parts[1L]
                tgt <- parts[2L]
                sub_meds <- Filter(function(m) m$source == src && m$target == tgt, med_paths)

                # Direct path if exists
                direct_rows <- edges_df[edges_df$from == src & edges_df$to == tgt, , drop = FALSE]
                direct_lbl <- if (nrow(direct_rows) > 0L) direct_rows$eff_label[1L] else ""

                if (nzchar(direct_lbl)) {
                    dir_name <- paste0("dir_", amos_safe_label(src), "_", amos_safe_label(tgt))
                    def_lines <- c(def_lines, paste0(dir_name, " := ", direct_lbl))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = dir_name,
                        effectType = "Direct",
                        pathDesc = paste0(src, " -> ", tgt),
                        formula = direct_lbl,
                        stringsAsFactors = FALSE
                    ))
                }

                ind_names <- character(0)
                for (m in sub_meds) {
                    ind_counter <- ind_counter + 1L
                    ind_name <- paste0("ind_", ind_counter)
                    expr <- paste(m$labels, collapse = " * ")
                    def_lines <- c(def_lines, paste0(ind_name, " := ", expr))
                    ind_names <- c(ind_names, ind_name)
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = ind_name,
                        effectType = "Specific Indirect",
                        pathDesc = paste(m$nodes, collapse = " -> "),
                        formula = expr,
                        stringsAsFactors = FALSE
                    ))
                }

                # Total indirect (if more than one indirect path)
                if (length(ind_names) > 1L) {
                    tot_ind_name <- paste0("tot_ind_", amos_safe_label(src), "_", amos_safe_label(tgt))
                    tot_ind_expr <- paste(ind_names, collapse = " + ")
                    def_lines <- c(def_lines, paste0(tot_ind_name, " := ", tot_ind_expr))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = tot_ind_name,
                        effectType = "Total Indirect",
                        pathDesc = paste0(src, " ~> ", tgt, " (all indirect)"),
                        formula = tot_ind_expr,
                        stringsAsFactors = FALSE
                    ))
                }

                # Total effect (direct + all indirect)
                tot_terms <- c(if (nzchar(direct_lbl)) direct_lbl else character(0), ind_names)
                if (length(tot_terms) >= 1L) {
                    tot_name <- paste0("total_", amos_safe_label(src), "_", amos_safe_label(tgt))
                    tot_expr <- paste(tot_terms, collapse = " + ")
                    def_lines <- c(def_lines, paste0(tot_name, " := ", tot_expr))
                    indirect_meta <- rbind(indirect_meta, data.frame(
                        label = tot_name,
                        effectType = "Total",
                        pathDesc = paste0(src, " => ", tgt, " (total)"),
                        formula = tot_expr,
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
        has_model = has_model
    )
}
