# ==============================================================================
# easySEM: Pure R Grid AMOS-Style Path Diagram Renderer
# Draws iconic AMOS diagrams (ovals for latents, rectangles for observed,
# small e/d circles for residuals, straight regression/loading arrows,
# curved double-headed covariance arcs, R^2 badges, and estimate labels)
# with zero external plotting dependencies beyond base R `grid`.
# ==============================================================================

#' Format p-value into significance stars
amos_sig_stars <- function(p) {
    if (is.null(p) || is.na(p)) return("")
    if (p < 0.001) return("***")
    if (p < 0.01)  return("**")
    if (p < 0.05)  return("*")
    ""
}

#' Format a path estimate label according to user display mode
amos_fmt_est <- function(est, std_val, pval, mode = "std", show_sig = TRUE) {
    if (identical(mode, "none")) return("")
    stars <- if (isTRUE(show_sig)) amos_sig_stars(pval) else ""
    fmt_num <- function(v) {
        if (is.null(v) || is.na(v)) return("")
        sprintf("%.2f", v)
    }
    if (identical(mode, "std")) {
        s <- fmt_num(std_val)
        if (!nzchar(s)) s <- fmt_num(est)
        return(paste0(s, stars))
    }
    if (identical(mode, "unstd")) {
        return(paste0(fmt_num(est), stars))
    }
    if (identical(mode, "both")) {
        s1 <- fmt_num(std_val)
        s2 <- fmt_num(est)
        if (nzchar(s1) && nzchar(s2)) {
            return(paste0(s1, " (", s2, ")", stars))
        }
        return(paste0(if (nzchar(s1)) s1 else s2, stars))
    }
    ""
}

#' Get color palette for AMOS diagram themes
amos_get_palette <- function(theme_name = "amos") {
    if (identical(theme_name, "modern")) {
        return(list(
            bg = "#FFFFFF",
            latent_fill = "#E8F1FB",
            latent_border = "#1D4E89",
            obs_fill = "#F8FAFC",
            obs_border = "#334155",
            err_fill = "#FFFBEB",
            err_border = "#92400E",
            arrow_col = "#1E293B",
            cov_col = "#2563EB",
            text_col = "#0F172A",
            label_bg = "#FFFFFF",
            r2_col = "#1D4E89",
            footer_col = "#475569"
        ))
    }
    if (identical(theme_name, "bw")) {
        return(list(
            bg = "#FFFFFF",
            latent_fill = "#F3F4F6",
            latent_border = "#111827",
            obs_fill = "#FFFFFF",
            obs_border = "#111827",
            err_fill = "#FFFFFF",
            err_border = "#4B5563",
            arrow_col = "#111827",
            cov_col = "#374151",
            text_col = "#000000",
            label_bg = "#FFFFFF",
            r2_col = "#111827",
            footer_col = "#374151"
        ))
    }
    # Default: Classic AMOS
    list(
        bg = "#FFFFFF",
        latent_fill = "#FFFFFF",
        latent_border = "#000000",
        obs_fill = "#FFFFFF",
        obs_border = "#000000",
        err_fill = "#FFFFFF",
        err_border = "#222222",
        arrow_col = "#000000",
        cov_col = "#000000",
        text_col = "#000000",
        label_bg = "#FFFFFF",
        r2_col = "#0B5394",
        footer_col = "#333333"
    )
}

#' Compute topological layer for each structural node (0 = exogenous, 1+ = endogenous)
amos_compute_layers <- function(struct_nodes, reg_df) {
    layers <- stats::setNames(rep(0L, length(struct_nodes)), struct_nodes)
    if (is.null(reg_df) || nrow(reg_df) == 0L) return(layers)

    # Relax longest path up to |V| iterations (handles DAGs cleanly and stops on cycles)
    max_iter <- max(1L, length(struct_nodes))
    for (iter in seq_len(max_iter)) {
        changed <- FALSE
        for (i in seq_len(nrow(reg_df))) {
            u <- reg_df$rhs[i]
            v <- reg_df$lhs[i]
            if (u %in% names(layers) && v %in% names(layers)) {
                if (layers[[v]] < layers[[u]] + 1L) {
                    layers[[v]] <- min(layers[[u]] + 1L, max_iter)
                    changed <- TRUE
                }
            }
        }
        if (!changed) break
    }
    layers
}

#' Clip a line segment from (x1, y1) to (x2, y2) to node boundaries
amos_clip_point <- function(cx, cy, tx, ty, rx, ry, shape = "rect") {
    dx <- tx - cx
    dy <- ty - cy
    dist <- sqrt(dx * dx + dy * dy)
    if (dist < 1e-6) return(c(cx, cy))
    ux <- dx / dist
    uy <- dy / dist

    if (identical(shape, "ellipse") || identical(shape, "circle")) {
        # Parametric intersection with ellipse (x/rx)^2 + (y/ry)^2 = 1
        t_val <- 1 / sqrt((ux / rx)^2 + (uy / ry)^2)
        return(c(cx + ux * t_val, cy + uy * t_val))
    } else {
        # Rectangle intersection
        tx_hit <- if (abs(ux) > 1e-6) rx / abs(ux) else Inf
        ty_hit <- if (abs(uy) > 1e-6) ry / abs(uy) else Inf
        t_val <- min(tx_hit, ty_hit)
        return(c(cx + ux * t_val, cy + uy * t_val))
    }
}

#' Draw an ellipse using grid::grid.polygon
amos_draw_ellipse <- function(cx, cy, rx, ry, fill, border, lwd = 1.6, n = 60L) {
    theta <- seq(0, 2 * pi, length.out = n)
    xs <- cx + rx * cos(theta)
    ys <- cy + ry * sin(theta)
    grid::grid.polygon(
        x = grid::unit(xs, "npc"),
        y = grid::unit(ys, "npc"),
        gp = grid::gpar(fill = fill, col = border, lwd = lwd)
    )
}

#' Draw a rectangle using grid::grid.rect
amos_draw_rect <- function(cx, cy, rx, ry, fill, border, lwd = 1.5) {
    grid::grid.rect(
        x = grid::unit(cx, "npc"),
        y = grid::unit(cy, "npc"),
        width = grid::unit(2 * rx, "npc"),
        height = grid::unit(2 * ry, "npc"),
        gp = grid::gpar(fill = fill, col = border, lwd = lwd)
    )
}

#' Draw a white-backed text pill along an edge
amos_draw_edge_label <- function(x, y, txt, bg = "#FFFFFF", col = "#000000", cex = 0.72) {
    if (!nzchar(txt)) return()
    w <- max(0.032, nchar(txt) * 0.0085 + 0.010)
    h <- 0.026
    grid::grid.rect(
        x = grid::unit(x, "npc"),
        y = grid::unit(y, "npc"),
        width = grid::unit(w, "npc"),
        height = grid::unit(h, "npc"),
        gp = grid::gpar(fill = bg, col = NA)
    )
    grid::grid.text(
        label = txt,
        x = grid::unit(x, "npc"),
        y = grid::unit(y, "npc"),
        gp = grid::gpar(col = col, fontsize = round(10 * cex), fontface = "bold")
    )
}

#' Draw a quadratic Bezier double-headed covariance arc
amos_draw_cov_arc <- function(x1, y1, x2, y2, bend = 0.08, col = "#000000", lty = "solid", label = "", label_bg = "#FFFFFF") {
    mx <- (x1 + x2) / 2
    my <- (y1 + y2) / 2
    dx <- x2 - x1
    dy <- y2 - y1
    len <- sqrt(dx * dx + dy * dy)
    if (len < 1e-6) return()

    # Normal vector
    nx <- -dy / len
    ny <- dx / len
    cx <- mx + nx * bend
    cy <- my + ny * bend

    t_seq <- seq(0, 1, length.out = 30L)
    bx <- (1 - t_seq)^2 * x1 + 2 * (1 - t_seq) * t_seq * cx + t_seq^2 * x2
    by <- (1 - t_seq)^2 * y1 + 2 * (1 - t_seq) * t_seq * cy + t_seq^2 * y2

    grid::grid.lines(
        x = grid::unit(bx, "npc"),
        y = grid::unit(by, "npc"),
        arrow = grid::arrow(ends = "both", type = "closed", length = grid::unit(0.08, "inches"), angle = 22),
        gp = grid::gpar(col = col, fill = col, lwd = 1.2, lty = lty)
    )

    if (nzchar(label)) {
        mid_x <- 0.25 * x1 + 0.5 * cx + 0.25 * x2
        mid_y <- 0.25 * y1 + 0.5 * cy + 0.25 * y2
        amos_draw_edge_label(mid_x, mid_y, label, bg = label_bg, col = col, cex = 0.68)
    }
}

#' Main entry point to draw an AMOS-style Path Diagram from a prepared diagram state
#'
#' @param state List containing:
#'   - pe: parameterEstimates data.frame (filtered to selected group)
#'   - r2: named numeric vector of R^2 values (for selected group)
#'   - fit_badge: character summary string for footer
#'   - group_label: optional character group title
#'   - opts: list(estimates, layout, theme, showErrors, showR2, showSig, dashNonSig)
amos_render_diagram <- function(state) {
    grid::grid.newpage()

    opts <- state$opts
    if (is.null(opts$dashNonSig)) opts$dashNonSig <- TRUE
    pal <- amos_get_palette(opts$theme)

    # Background
    grid::grid.rect(gp = grid::gpar(fill = pal$bg, col = NA))

    pe <- state$pe
    if (is.null(pe) || nrow(pe) == 0L) {
        grid::grid.text(
            "Define at least one latent factor or structural path to display the AMOS Path Diagram.",
            gp = grid::gpar(col = pal$footer_col, fontsize = 11)
        )
        return(invisible(NULL))
    }

    ctrl_cols <- if (!is.null(state$control_cols)) as.character(state$control_cols) else character(0)
    ctrl_orig <- if (!is.null(state$control_orig)) as.character(state$control_orig) else character(0)
    var_labels <- list()
    if (!is.null(state$control_labels) && length(state$control_labels) > 0L) {
        var_labels <- state$control_labels
    }
    if (!is.null(state$var_labels) && length(state$var_labels) > 0L) {
        for (k in names(state$var_labels)) {
            var_labels[[k]] <- state$var_labels[[k]]
        }
    }
    show_controls <- isTRUE(opts$showControls)
    controls_hidden <- length(ctrl_cols) > 0L && !show_controls
    if (controls_hidden) {
        pe <- pe[!(pe$lhs %in% ctrl_cols | pe$rhs %in% ctrl_cols), , drop = FALSE]
    }

    load_df <- pe[pe$op == "=~", , drop = FALSE]
    reg_df  <- pe[pe$op == "~", , drop = FALSE]
    cov_df  <- pe[pe$op == "~~" & pe$lhs != pe$rhs, , drop = FALSE]

    latents <- unique(load_df$lhs)
    # Observed indicators exclude latent factors (fixes 2nd-order CFA)
    indicators <- setdiff(unique(load_df$rhs), latents)
    so_load_df <- load_df[load_df$rhs %in% latents, , drop = FALSE]

    reg_nodes <- unique(c(reg_df$lhs, reg_df$rhs))
    standalone_obs <- setdiff(reg_nodes, c(latents, indicators))

    struct_nodes <- unique(c(latents, standalone_obs))
    if (length(struct_nodes) == 0L) {
        struct_nodes <- unique(c(pe$lhs, pe$rhs))
    }

    # Combine regressions + flipped second-order loadings (G =~ F1 => G -> F1) for layering
    layer_edges <- reg_df[, c("lhs", "rhs"), drop = FALSE]
    if (nrow(so_load_df) > 0L) {
        so_edges <- data.frame(lhs = so_load_df$rhs, rhs = so_load_df$lhs, stringsAsFactors = FALSE)
        layer_edges <- rbind(layer_edges, so_edges)
    }

    # Determine topological layers for structural nodes
    layers <- amos_compute_layers(struct_nodes, layer_edges)
    max_layer <- if (length(layers) > 0L) max(layers) else 0L

    # Determine observed indicators belonging to each latent factor
    ind_by_latent <- list()
    for (lv in latents) {
        ind_by_latent[[lv]] <- setdiff(unique(load_df$rhs[load_df$lhs == lv]), latents)
    }

    # Determine endogenous variables (receive at least one loading or regression)
    endo_struct <- unique(c(reg_df$lhs, so_load_df$rhs))
    endo_all <- unique(c(indicators, endo_struct))

    # Build coordinate table in canonical Left-to-Right coordinates, then rotate if Top-to-Bottom
    is_tb <- identical(opts$layout, "tb")
    has_left_ind <- any(vapply(struct_nodes, function(nd) {
        nd %in% latents && layers[[nd]] == 0L && length(ind_by_latent[[nd]]) > 0L
    }, logical(1)))
    has_right_ind <- any(vapply(struct_nodes, function(nd) {
        nd %in% latents && layers[[nd]] > 0L && length(ind_by_latent[[nd]]) > 0L
    }, logical(1)))

    # Horizontal slots
    x_min <- if (isTRUE(opts$showErrors) && has_left_ind) 0.14 else 0.09
    x_max <- if (isTRUE(opts$showErrors) && has_right_ind) 0.86 else 0.91

    x_ind_left  <- x_min + 0.04
    x_ind_right <- x_max - 0.04

    x_struct_start <- if (has_left_ind) x_ind_left + 0.17 else x_min + 0.08
    x_struct_end   <- if (has_right_ind) x_ind_right - 0.17 else x_max - 0.08

    if (max_layer == 0L) {
        # Pure CFA: center indicators around x=0.28 and latents at x=0.60,
        # reserving x=0.68..0.90 for clean curved factor covariance arcs
        x_ind_left     <- 0.28
        x_struct_start <- if (has_left_ind) 0.60 else 0.50
        x_struct_end   <- x_struct_start
    }

    layer_x <- function(l) {
        if (max_layer == 0L) return(x_struct_start)
        x_struct_start + (l / max_layer) * (x_struct_end - x_struct_start)
    }

    # Y bounds (reserve top for title, bottom for fit badge)
    y_top <- 0.88
    y_bot <- 0.12

    nodes_list <- list()
    add_node <- function(name, x, y, shape, rx, ry, kind) {
        nodes_list[[name]] <<- list(name = name, x = x, y = y, shape = shape, rx = rx, ry = ry, kind = kind)
    }

    # Size scaling based on node counts (scale structural ry by max_layer_count so
    # pure observed models with many layer-0 predictors/controls don't crowd vertically)
    n_total_ind <- max(1L, length(indicators))
    max_layer_count <- if (length(layers) > 0L) max(as.integer(table(layers))) else 1L
    ind_ry <- min(0.036, max(0.017, 0.32 / max(4L, n_total_ind)))
    ind_rx <- 0.058
    obs_struct_ry <- min(0.040, max(0.018, 0.30 / max(4L, max_layer_count)))
    lat_rx <- 0.072
    lat_ry <- min(0.056, max(0.028, 0.30 / max(3L, max_layer_count)))

    # Detect skip-layer regression edges (e.g., X -> Y crossing intermediate mediator layer M)
    skip_layers_crossed <- integer(0)
    skip_endpoint_layers <- integer(0)
    if (nrow(reg_df) > 0L && max_layer >= 2L) {
        for (i in seq_len(nrow(reg_df))) {
            u <- reg_df$rhs[i]
            v <- reg_df$lhs[i]
            if ((u %in% names(layers)) && (v %in% names(layers))) {
                lu <- layers[[u]]
                lv <- layers[[v]]
                if (abs(lv - lu) >= 2L) {
                    lo_l <- min(lu, lv)
                    hi_l <- max(lu, lv)
                    skip_layers_crossed <- c(skip_layers_crossed, seq.int(lo_l + 1L, hi_l - 1L))
                    skip_endpoint_layers <- c(skip_endpoint_layers, lo_l, hi_l)
                }
            }
        }
        skip_layers_crossed <- unique(skip_layers_crossed)
        skip_endpoint_layers <- unique(skip_endpoint_layers)
    }

    # Check if any intermediate single-node layer will be lifted into a mediation triangle
    lifted_mid_layers <- integer(0)
    for (l in skip_layers_crossed) {
        if (l > 0L && l < max_layer && sum(layers == l) == 1L) {
            lifted_mid_layers <- c(lifted_mid_layers, l)
        }
    }

    # Place structural nodes per layer
    for (l in seq.int(0L, max_layer)) {
        l_nodes <- names(layers)[layers == l]
        k <- length(l_nodes)
        if (k == 0L) next
        if (k == 1L) {
            nd_single <- l_nodes[1L]
            if (l %in% lifted_mid_layers) {
                # Classic Hayes/AMOS mediation triangle: lift single intermediate node M upward
                has_mid_inds <- (nd_single %in% latents) && (length(ind_by_latent[[nd_single]]) > 0L)
                ys <- if (has_mid_inds) 0.68 else 0.72
            } else if (length(lifted_mid_layers) > 0L && (l %in% skip_endpoint_layers)) {
                # Lower single-node endpoints (X, Y) so X -> Y forms clean triangle base
                ys <- 0.36
            } else {
                ys <- (y_top + y_bot) / 2
            }
        } else {
            pad_y <- if (k >= 5L) 0.04 else 0.08
            ys <- seq(y_top - pad_y, y_bot + pad_y, length.out = k)
        }
        for (idx in seq_len(k)) {
            nd <- l_nodes[idx]
            is_lat <- nd %in% latents
            add_node(
                name = nd,
                x = layer_x(l),
                y = ys[idx],
                shape = if (is_lat) "ellipse" else "rect",
                rx = if (is_lat) lat_rx else ind_rx,
                ry = if (is_lat) lat_ry else obs_struct_ry,
                kind = if (is_lat) "latent" else "observed"
            )
        }
    }

    # Place observed indicators around their parent latent variables
    place_indicator_group <- function(lv_list, side = "left") {
        if (length(lv_list) == 0L) return()
        lv_ys <- vapply(lv_list, function(lv) nodes_list[[lv]]$y, numeric(1))
        ord <- order(lv_ys, decreasing = TRUE)
        lv_list <- lv_list[ord]

        all_inds <- character(0)
        for (lv in lv_list) {
            inds <- setdiff(ind_by_latent[[lv]], names(nodes_list))
            all_inds <- c(all_inds, inds)
        }
        m <- length(all_inds)
        if (m == 0L) return()

        ys <- if (m == 1L) (y_top + y_bot) / 2 else seq(y_top - 0.03, y_bot + 0.03, length.out = m)
        x_pos <- if (identical(side, "left")) x_ind_left else x_ind_right
        for (i in seq_len(m)) {
            add_node(
                name = all_inds[i],
                x = x_pos,
                y = ys[i],
                shape = "rect",
                rx = ind_rx,
                ry = ind_ry,
                kind = "indicator"
            )
        }
    }

    left_lvs <- Filter(function(lv) layers[[lv]] == 0L, latents)
    right_lvs <- Filter(function(lv) layers[[lv]] == max_layer && max_layer > 0L, latents)
    mid_lvs <- setdiff(latents, c(left_lvs, right_lvs))

    place_indicator_group(left_lvs, side = "left")
    place_indicator_group(right_lvs, side = "right")

    # Mediator latent indicators: place neatly above or below the mediator latent
    for (mlv in mid_lvs) {
        inds <- setdiff(ind_by_latent[[mlv]], names(nodes_list))
        m <- length(inds)
        if (m == 0L) next
        parent <- nodes_list[[mlv]]
        place_above <- parent$y >= 0.50
        y_ind <- if (place_above) min(0.91, parent$y + 0.16) else max(0.09, parent$y - 0.16)
        span <- min(0.28, 0.098 * (m - 1L))
        xs <- if (m == 1L) parent$x else seq(parent$x - span / 2, parent$x + span / 2, length.out = m)
        for (i in seq_len(m)) {
            add_node(
                name = inds[i],
                x = xs[i],
                y = y_ind,
                shape = "rect",
                rx = ind_rx * 0.85,
                ry = ind_ry * 0.90,
                kind = "indicator"
            )
        }
    }

    # Helper to map canonical LR (x, y) to actual canvas (x, y) supporting Top-to-Bottom
    map_pt <- function(x, y) {
        if (!is_tb) return(c(x, y))
        c(y, 1.0 - x)
    }

    # Build mapped node positions
    mapped <- list()
    for (nm in names(nodes_list)) {
        nd <- nodes_list[[nm]]
        pt <- map_pt(nd$x, nd$y)
        mapped[[nm]] <- list(
            name = nd$name,
            x = pt[1L],
            y = pt[2L],
            shape = nd$shape,
            rx = if (is_tb) max(nd$ry * 1.25, 0.045) else nd$rx,
            ry = if (is_tb) max(nd$rx * 0.55, 0.028) else nd$ry,
            kind = nd$kind
        )
    }

    # Helper: decide solid vs dashed line style (fixed parameters have NA p-value => solid)
    edge_lty <- function(pval) {
        if (isTRUE(opts$dashNonSig) && !is.null(pval) && !is.na(pval) && pval >= 0.05) {
            return("dashed")
        }
        "solid"
    }

    # Helper: check if straight segment p1 -> p2 passes close to any intermediate node
    seg_passes_near_node <- function(p1, p2, exclude_nms) {
        dx <- p2[1L] - p1[1L]
        dy <- p2[2L] - p1[2L]
        len_sq <- dx * dx + dy * dy
        if (len_sq < 1e-8) return(FALSE)
        for (wnm in names(mapped)) {
            if (wnm %in% exclude_nms) next
            nw <- mapped[[wnm]]
            t_proj <- ((nw$x - p1[1L]) * dx + (nw$y - p1[2L]) * dy) / len_sq
            if (t_proj < 0.05 || t_proj > 0.95) next
            px <- p1[1L] + t_proj * dx
            py <- p1[2L] + t_proj * dy
            if (abs(nw$x - px) < (nw$rx + 0.022) && abs(nw$y - py) < (nw$ry + 0.022)) {
                return(TRUE)
            }
        }
        FALSE
    }

    # Helper: draw a gently curved single-headed Bezier regression arrow (avoids crossing intermediate nodes)
    draw_curved_reg_arrow <- function(p1, p2, bend = -0.14, col = "#000000", lty = "solid", label = "", label_bg = "#FFFFFF", text_col = "#000000") {
        mx <- (p1[1L] + p2[1L]) / 2
        my <- (p1[2L] + p2[2L]) / 2
        dx <- p2[1L] - p1[1L]
        dy <- p2[2L] - p1[2L]
        len <- sqrt(dx * dx + dy * dy)
        if (len < 1e-6) return()
        nx <- -dy / len
        ny <- dx / len
        cx <- mx + nx * bend
        cy <- my + ny * bend
        # Keep control point inside plot canvas
        if (cy < 0.08 || cy > 0.92 || cx < 0.06 || cx > 0.94) {
            cx <- mx - nx * bend
            cy <- my - ny * bend
        }
        t_seq <- seq(0, 1, length.out = 30L)
        bx <- (1 - t_seq)^2 * p1[1L] + 2 * (1 - t_seq) * t_seq * cx + t_seq^2 * p2[1L]
        by <- (1 - t_seq)^2 * p1[2L] + 2 * (1 - t_seq) * t_seq * cy + t_seq^2 * p2[2L]
        grid::grid.lines(
            x = grid::unit(bx, "npc"),
            y = grid::unit(by, "npc"),
            arrow = grid::arrow(ends = "last", type = "closed", length = grid::unit(0.10, "inches"), angle = 22),
            gp = grid::gpar(col = col, fill = col, lwd = 1.7, lty = lty)
        )
        if (nzchar(label)) {
            mid_x <- 0.25 * p1[1L] + 0.5 * cx + 0.25 * p2[1L]
            mid_y <- 0.25 * p1[2L] + 0.5 * cy + 0.25 * p2[2L]
            amos_draw_edge_label(mid_x, mid_y, label, bg = label_bg, col = text_col, cex = 0.74)
        }
    }

    # --- Header Title ---
    title_txt <- "AMOS-Style Path Diagram"
    if (!is.null(state$group_label) && nzchar(state$group_label)) {
        title_txt <- paste0(title_txt, " — Group: ", state$group_label)
    }
    est_tag <- switch(
        opts$estimates,
        std = "Standardized Estimates",
        unstd = "Unstandardized Estimates",
        both = "Standardized (Unstandardized) Estimates",
        none = "Model Specification"
    )
    grid::grid.text(
        label = paste0(title_txt, " (", est_tag, ")"),
        x = grid::unit(0.5, "npc"),
        y = grid::unit(0.965, "npc"),
        gp = grid::gpar(col = pal$text_col, fontsize = 11, fontface = "bold")
    )

    # --- 1. Draw Factor Loading Arrows (Latent -> Indicator or 2nd-Order -> 1st-Order) ---
    if (nrow(load_df) > 0L) {
        for (i in seq_len(nrow(load_df))) {
            u <- load_df$lhs[i]
            v <- load_df$rhs[i]
            if (!(u %in% names(mapped)) || !(v %in% names(mapped))) next
            n1 <- mapped[[u]]
            n2 <- mapped[[v]]
            p1 <- amos_clip_point(n1$x, n1$y, n2$x, n2$y, n1$rx, n1$ry, n1$shape)
            p2 <- amos_clip_point(n2$x, n2$y, n1$x, n1$y, n2$rx, n2$ry, n2$shape)
            is_so <- v %in% latents

            grid::grid.lines(
                x = grid::unit(c(p1[1L], p2[1L]), "npc"),
                y = grid::unit(c(p1[2L], p2[2L]), "npc"),
                arrow = grid::arrow(type = "closed", length = grid::unit(if (is_so) 0.095 else 0.085, "inches"), angle = 20),
                gp = grid::gpar(col = pal$arrow_col, fill = pal$arrow_col, lwd = if (is_so) 1.55 else 1.2, lty = edge_lty(load_df$pvalue[i]))
            )

            lbl <- amos_fmt_est(load_df$est[i], load_df$std.all[i], load_df$pvalue[i], opts$estimates, opts$showSig)
            if (nzchar(lbl)) {
                lx <- p1[1L] + (if (is_so) 0.50 else 0.56) * (p2[1L] - p1[1L])
                ly <- p1[2L] + (if (is_so) 0.50 else 0.56) * (p2[2L] - p1[2L])
                amos_draw_edge_label(lx, ly, lbl, bg = pal$label_bg, col = pal$text_col, cex = if (is_so) 0.72 else 0.68)
            }
        }
    }

    # --- 2. Draw Structural Regression Arrows (Predictor -> Outcome) ---
    if (nrow(reg_df) > 0L) {
        t_cycle <- c(0.42, 0.56, 0.48)
        target_counter <- list()
        for (i in seq_len(nrow(reg_df))) {
            u <- reg_df$rhs[i]
            v <- reg_df$lhs[i]
            if (!(u %in% names(mapped)) || !(v %in% names(mapped))) next
            n1 <- mapped[[u]]
            n2 <- mapped[[v]]
            p1 <- amos_clip_point(n1$x, n1$y, n2$x, n2$y, n1$rx, n1$ry, n1$shape)
            p2 <- amos_clip_point(n2$x, n2$y, n1$x, n1$y, n2$rx, n2$ry, n2$shape)
            lbl <- amos_fmt_est(reg_df$est[i], reg_df$std.all[i], reg_df$pvalue[i], opts$estimates, opts$showSig)

            is_skip <- (u %in% names(layers)) && (v %in% names(layers)) && (abs(layers[[v]] - layers[[u]]) >= 2L)
            if (is_skip && seg_passes_near_node(p1, p2, c(u, v))) {
                bend_dir <- if (!is_tb) -0.15 else 0.15
                draw_curved_reg_arrow(
                    p1, p2,
                    bend = bend_dir,
                    col = pal$arrow_col,
                    lty = edge_lty(reg_df$pvalue[i]),
                    label = lbl,
                    label_bg = pal$label_bg,
                    text_col = pal$text_col
                )
            } else {
                grid::grid.lines(
                    x = grid::unit(c(p1[1L], p2[1L]), "npc"),
                    y = grid::unit(c(p1[2L], p2[2L]), "npc"),
                    arrow = grid::arrow(type = "closed", length = grid::unit(0.10, "inches"), angle = 22),
                    gp = grid::gpar(col = pal$arrow_col, fill = pal$arrow_col, lwd = 1.7, lty = edge_lty(reg_df$pvalue[i]))
                )

                if (nzchar(lbl)) {
                    cnt <- if (is.null(target_counter[[v]])) 1L else target_counter[[v]] + 1L
                    target_counter[[v]] <- cnt
                    t_pos <- t_cycle[((cnt - 1L) %% length(t_cycle)) + 1L]
                    lx <- p1[1L] + t_pos * (p2[1L] - p1[1L])
                    ly <- p1[2L] + t_pos * (p2[2L] - p1[2L])
                    amos_draw_edge_label(lx, ly, lbl, bg = pal$label_bg, col = pal$text_col, cex = 0.74)
                }
            }
        }
    }

    # --- 3. Draw Double-Headed Covariance Arcs (Distance-scaled outward bend) ---
    if (nrow(cov_df) > 0L) {
        for (i in seq_len(nrow(cov_df))) {
            u <- cov_df$lhs[i]
            v <- cov_df$rhs[i]
            if (!(u %in% names(mapped)) || !(v %in% names(mapped))) next
            n1 <- mapped[[u]]
            n2 <- mapped[[v]]

            same_col <- abs(n1$x - n2$x) < 0.05
            # Normalize ordering so normal vector always points consistently outward
            if (same_col && n1$y < n2$y) {
                tmp <- n1; n1 <- n2; n2 <- tmp
            } else if (!same_col && n1$x > n2$x) {
                tmp <- n1; n1 <- n2; n2 <- tmp
            }

            dist <- sqrt((n2$x - n1$x)^2 + (n2$y - n1$y)^2)
            sign <- if (same_col) {
                if (n1$x < 0.5) -1 else 1
            } else {
                if ((n1$y + n2$y) / 2 > 0.70) -1 else 1
            }
            bend <- sign * (0.065 + 0.16 * dist)

            p1 <- amos_clip_point(n1$x, n1$y, n2$x, n2$y, n1$rx, n1$ry, n1$shape)
            p2 <- amos_clip_point(n2$x, n2$y, n1$x, n1$y, n2$rx, n2$ry, n2$shape)
            lbl <- amos_fmt_est(cov_df$est[i], cov_df$std.all[i], cov_df$pvalue[i], opts$estimates, opts$showSig)

            amos_draw_cov_arc(
                p1[1L], p1[2L], p2[1L], p2[2L],
                bend = bend, col = pal$cov_col, lty = edge_lty(cov_df$pvalue[i]),
                label = lbl, label_bg = pal$label_bg
            )
        }
    }

    # --- 4. Draw Error / Disturbance Circles (AMOS signature, collision-free) ---
    if (isTRUE(opts$showErrors)) {
        e_idx <- 0L
        d_idx <- 0L
        err_r <- 0.017
        for (nm in endo_all) {
            if (!(nm %in% names(mapped))) next
            nd <- mapped[[nm]]
            is_lat <- identical(nd$kind, "latent")
            is_struct <- !identical(nd$kind, "indicator")
            if (is_lat) {
                d_idx <- d_idx + 1L
                elbl <- paste0("d", d_idx)
            } else {
                e_idx <- e_idx + 1L
                elbl <- paste0("e", e_idx)
            }

            if (!is_tb) {
                if (is_struct) {
                    # Place error/disturbance circle ABOVE all structural nodes (latent & observed)
                    # so observed mediators never collide with outgoing M -> Y arrows
                    ex <- nd$x
                    ey <- min(0.92, nd$y + nd$ry + 0.048)
                } else if (nd$x < 0.45) {
                    ex <- max(0.035, nd$x - nd$rx - 0.048)
                    ey <- nd$y
                } else {
                    ex <- min(0.965, nd$x + nd$rx + 0.048)
                    ey <- nd$y
                }
            } else {
                if (is_struct) {
                    # In TB mode, place disturbance/error to the left of structural nodes
                    ex <- max(0.045, nd$x - nd$rx - 0.045)
                    ey <- nd$y
                } else if (nd$y > 0.55) {
                    ex <- nd$x
                    ey <- min(0.92, nd$y + nd$ry + 0.042)
                } else {
                    ex <- nd$x
                    ey <- max(0.09, nd$y - nd$ry - 0.042)
                }
            }

            ep1 <- amos_clip_point(ex, ey, nd$x, nd$y, err_r, err_r, "circle")
            ep2 <- amos_clip_point(nd$x, nd$y, ex, ey, nd$rx, nd$ry, nd$shape)
            grid::grid.lines(
                x = grid::unit(c(ep1[1L], ep2[1L]), "npc"),
                y = grid::unit(c(ep1[2L], ep2[2L]), "npc"),
                arrow = grid::arrow(type = "closed", length = grid::unit(0.06, "inches"), angle = 22),
                gp = grid::gpar(col = pal$err_border, fill = pal$err_border, lwd = 1.0)
            )

            amos_draw_ellipse(ex, ey, err_r, err_r * 1.25, fill = pal$err_fill, border = pal$err_border, lwd = 1.1)
            grid::grid.text(
                label = elbl,
                x = grid::unit(ex, "npc"),
                y = grid::unit(ey, "npc"),
                gp = grid::gpar(col = pal$err_border, fontsize = 7.2)
            )
        }
    }

    # --- 5. Draw Nodes on Top (Ovals & Rectangles) + Non-overlapping R^2 Badges ---
    r2_vec <- state$r2
    for (nm in names(mapped)) {
        nd <- mapped[[nm]]
        if (identical(nd$shape, "ellipse")) {
            amos_draw_ellipse(nd$x, nd$y, nd$rx, nd$ry, fill = pal$latent_fill, border = pal$latent_border, lwd = 1.7)
        } else {
            amos_draw_rect(nd$x, nd$y, nd$rx, nd$ry, fill = pal$obs_fill, border = pal$obs_border, lwd = 1.4)
        }

        pretty_nm <- if (length(var_labels) > 0L && (nm %in% names(var_labels))) {
            as.character(var_labels[[nm]])
        } else if (grepl("^Mod_(.+)_x_(.+)$", nm)) {
            sub("^Mod_(.+)_x_(.+)$", "\\1 × \\2", nm)
        } else {
            nm
        }
        disp_name <- if (nchar(pretty_nm) > 16L) paste0(substr(pretty_nm, 1L, 14L), "..") else pretty_nm
        grid::grid.text(
            label = disp_name,
            x = grid::unit(nd$x, "npc"),
            y = grid::unit(nd$y, "npc"),
            gp = grid::gpar(
                col = pal$text_col,
                fontsize = if (identical(nd$shape, "ellipse")) 9.5 else 8.2,
                fontface = if (identical(nd$shape, "ellipse")) "bold" else "plain"
            )
        )

        # Place R^2 opposite the error/disturbance circle to prevent overlaps
        if (isTRUE(opts$showR2) && !is.null(r2_vec) && (nm %in% names(r2_vec))) {
            r2_val <- r2_vec[[nm]]
            if (!is.na(r2_val)) {
                is_struct <- !identical(nd$kind, "indicator")
                if (!is_tb) {
                    if (is_struct) {
                        rx_pos <- nd$x + nd$rx * 0.65
                        ry_pos <- nd$y - nd$ry - 0.010
                        just_pos <- c("left", "top")
                    } else if (nd$x < 0.45) {
                        rx_pos <- nd$x + nd$rx * 0.85
                        ry_pos <- nd$y + nd$ry + 0.008
                        just_pos <- c("left", "bottom")
                    } else {
                        rx_pos <- nd$x - nd$rx * 0.85
                        ry_pos <- nd$y + nd$ry + 0.008
                        just_pos <- c("right", "bottom")
                    }
                } else {
                    if (is_struct) {
                        rx_pos <- nd$x + nd$rx + 0.010
                        ry_pos <- nd$y
                        just_pos <- c("left", "center")
                    } else {
                        rx_pos <- nd$x + nd$rx * 0.70
                        ry_pos <- nd$y + nd$ry + 0.008
                        just_pos <- c("left", "bottom")
                    }
                }
                grid::grid.text(
                    label = sprintf("R²=%.2f", r2_val),
                    x = grid::unit(rx_pos, "npc"),
                    y = grid::unit(ry_pos, "npc"),
                    just = just_pos,
                    gp = grid::gpar(col = pal$r2_col, fontsize = 7.4, fontface = "bold")
                )
            }
        }
    }

    # --- 6. Footer Fit Badge & Legend ---
    if (!is.null(state$fit_badge) && nzchar(state$fit_badge)) {
        grid::grid.text(
            label = state$fit_badge,
            x = grid::unit(0.5, "npc"),
            y = grid::unit(0.036, "npc"),
            gp = grid::gpar(col = pal$footer_col, fontsize = 8.2)
        )
    }
    legend_parts <- character(0)
    if (controls_hidden && length(ctrl_orig) > 0L) {
        legend_parts <- c(legend_parts, paste0("Controls (hidden): ", paste(ctrl_orig, collapse = ", ")))
    }
    if (isTRUE(opts$showSig) && !identical(opts$estimates, "none")) {
        legend_parts <- c(legend_parts, "* p < .05, ** p < .01, *** p < .001")
    }
    if (isTRUE(opts$dashNonSig) && !identical(opts$estimates, "none")) {
        legend_parts <- c(legend_parts, "Dashed = non-significant (p ≥ .05)")
    }
    if (length(legend_parts) > 0L) {
        grid::grid.text(
            label = paste(legend_parts, collapse = "  |  "),
            x = grid::unit(0.98, "npc"),
            y = grid::unit(0.012, "npc"),
            just = c("right", "bottom"),
            gp = grid::gpar(col = pal$footer_col, fontsize = 6.9)
        )
    }

    invisible(TRUE)
}
