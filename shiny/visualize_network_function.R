# Publication-ready force-directed network visualization helpers
# Uses only igraph + Base R graphics/grDevices/stats (zero extra dependencies)

VIZ_MAX_VERTICES = 1000L
VIZ_MAX_EDGES = 15000L
VIZ_RIGHT_MAR = 7.2

check_network_viz_size = function(
    G,
    max_vertices = VIZ_MAX_VERTICES,
    max_edges = VIZ_MAX_EDGES) {
  nv = as.integer(igraph::vcount(G))
  ne = as.integer(igraph::ecount(G))
  list(
    ok = (nv <= max_vertices && ne <= max_edges),
    n_vertices = nv,
    n_edges = ne,
    max_vertices = as.integer(max_vertices),
    max_edges = as.integer(max_edges)
  )
}

compute_hub_stats = function(G) {
  nv = as.integer(igraph::vcount(G))
  if (nv == 0L) {
    return(list(
      degree = numeric(0),
      k_mean = 0,
      k_sd = 0,
      threshold = 0,
      is_hub = logical(0),
      n_hubs = 0L,
      hub_names = character(0)
    ))
  }

  deg = as.numeric(igraph::degree(G, mode = 'all'))
  k_mean = mean(deg)
  k_sd = if (nv > 1L) stats::sd(deg) else 0
  if (is.na(k_sd)) k_sd = 0
  threshold = k_mean + 2 * k_sd
  is_hub = if (k_sd > 0) (deg >= threshold) else rep(FALSE, nv)

  v_names = as.character(igraph::V(G)$name)
  hub_idx = which(is_hub)
  if (length(hub_idx) > 1L) {
    hub_idx = hub_idx[order(deg[hub_idx], decreasing = TRUE)]
  }

  list(
    degree = deg,
    k_mean = k_mean,
    k_sd = k_sd,
    threshold = threshold,
    is_hub = is_hub,
    n_hubs = length(hub_idx),
    hub_names = v_names[hub_idx]
  )
}

compute_network_layout = function(G, layout_type = 'fr', seed = 42L) {
  nv = as.integer(igraph::vcount(G))
  if (nv == 0L) {
    return(matrix(numeric(0), nrow = 0L, ncol = 2L))
  }
  if (nv == 1L) {
    return(matrix(c(0, 0), nrow = 1L, ncol = 2L))
  }
  if (nv == 2L) {
    return(matrix(c(-0.5, 0.5, 0, 0), nrow = 2L, ncol = 2L))
  }

  has_seed = exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE)
  if (has_seed) {
    old_seed = get('.Random.seed', envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit({
    if (has_seed) {
      assign('.Random.seed', old_seed, envir = .GlobalEnv)
    } else if (exists('.Random.seed', envir = .GlobalEnv, inherits = FALSE)) {
      rm('.Random.seed', envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)

  mode = as.character(layout_type)
  if (mode == 'drl') {
    coords = tryCatch(
      igraph::layout_with_drl(G),
      error = function(e) igraph::layout_with_fr(G, niter = 500L, grid = 'auto')
    )
  } else {
    coords = igraph::layout_with_fr(G, niter = 500L, grid = 'auto')
  }

  coords = as.matrix(coords[, 1:2, drop = FALSE])
  coords[!is.finite(coords)] = 0

  # Center and normalize cleanly to [-1, 1]
  coords[, 1L] = coords[, 1L] - mean(coords[, 1L])
  coords[, 2L] = coords[, 2L] - mean(coords[, 2L])
  max_abs = max(abs(coords))
  if (is.finite(max_abs) && max_abs > 0) {
    coords = coords / max_abs
  }
  coords
}

.viz_plot_half_w = function(aspect = '16x9') {
  # Match inner plot box aspect ratio for mar = c(0.2, 0.2, 0.2, VIZ_RIGHT_MAR) lines (1 line = 0.2 in = 0.508 cm)
  line_cm = 0.508
  inner_w = 16 - (0.2 + VIZ_RIGHT_MAR) * line_cm
  if (identical(aspect, '16x16')) {
    inner_h = 16 - (0.2 + 0.2) * line_cm
  } else {
    inner_h = 9 - (0.2 + 0.2) * line_cm
  }
  inner_w / inner_h
}

.orient_coords = function(coords, aspect = '16x9', spread = 1) {
  if (nrow(coords) == 0L) {
    return(coords)
  }

  spread = as.numeric(spread)
  if (length(spread) == 0L || is.na(spread) || !is.finite(spread) || spread <= 0) {
    spread = 1
  }

  c_mat = as.matrix(coords[, 1:2, drop = FALSE])
  c_mat[, 1L] = c_mat[, 1L] - mean(range(c_mat[, 1L]))
  c_mat[, 2L] = c_mat[, 2L] - mean(range(c_mat[, 2L]))

  if (nrow(c_mat) >= 3L) {
    cov_m = stats::cov(c_mat)
    if (all(is.finite(cov_m)) && (cov_m[1L, 1L] + cov_m[2L, 2L]) > 0) {
      eig = eigen(cov_m, symmetric = TRUE)
      # Align principal spread axis horizontally for wide 16x9, vertically for tall 16x16 inner box
      rot = if (identical(aspect, '16x16')) {
        eig$vectors[, c(2L, 1L), drop = FALSE]
      } else {
        eig$vectors
      }
      if (abs(rot[1L, 1L]) >= abs(rot[2L, 1L])) {
        if (rot[1L, 1L] < 0) rot[, 1L] = -rot[, 1L]
      } else {
        if (rot[2L, 1L] < 0) rot[, 1L] = -rot[, 1L]
      }
      if (det(rot) < 0) rot[, 2L] = -rot[, 2L]
      c_mat = c_mat %*% rot
    }
  }

  # Radial decompression spreads densely clustered inner vertices without clipping outer ones
  if (spread > 1) {
    c_mat[, 1L] = c_mat[, 1L] - mean(c_mat[, 1L])
    c_mat[, 2L] = c_mat[, 2L] - mean(c_mat[, 2L])
    r = sqrt(c_mat[, 1L]^2 + c_mat[, 2L]^2)
    r_max = max(r)
    if (is.finite(r_max) && r_max > 0) {
      r_norm = r / r_max
      r_new = r_norm^(1 / spread)
      factor_r = ifelse(r_norm > 0, r_new / r_norm, 1)
      c_mat = c_mat * factor_r
    }
  }

  # Center by bounding-box midpoint so the layout fills the inner frame symmetrically
  c_mat[, 1L] = c_mat[, 1L] - mean(range(c_mat[, 1L]))
  c_mat[, 2L] = c_mat[, 2L] - mean(range(c_mat[, 2L]))

  half_w = .viz_plot_half_w(aspect)
  half_h = 1

  rx = max(abs(c_mat[, 1L]))
  ry = max(abs(c_mat[, 2L]))
  if (rx > 0 || ry > 0) {
    sx = if (rx > 0) half_w / rx else Inf
    sy = if (ry > 0) half_h / ry else Inf
    scale_factor = min(sx, sy)
    if (is.finite(scale_factor) && scale_factor > 0) {
      c_mat = c_mat * scale_factor
    }
  }

  if (spread < 1) {
    c_mat = c_mat * spread
  }

  c_mat
}

.compute_label_cex = function(nv, hub_stats, label_mode) {
  out = rep(NA_real_, nv)
  if (nv == 0L) return(out)
  lmode = as.character(label_mode)
  if (lmode == 'hubs') {
    hub_idx = which(hub_stats$is_hub)
    if (length(hub_idx) > 0L) {
      out[hub_idx] = if (length(hub_idx) <= 20L) 0.78 else 0.64
    }
  } else if (lmode == 'all') {
    base_cex = if (nv <= 60L) 0.66 else if (nv <= 180L) 0.48 else 0.36
    is_h = as.logical(hub_stats$is_hub)
    is_h[is.na(is_h)] = FALSE
    out[!is_h] = base_cex
    out[is_h] = min(0.82, base_cex + 0.16)
  }
  out
}

adjust_coords_for_labels = function(
    G,
    coords,
    hub_stats = NULL,
    label_mode = 'hubs',
    aspect = '16x9',
    spread = 1,
    max_iter = 180L) {
  if (is.null(hub_stats)) {
    hub_stats = compute_hub_stats(G)
  }

  xy = .orient_coords(coords, aspect = aspect, spread = spread)
  nv = nrow(xy)
  lbl_cex = .compute_label_cex(nv, hub_stats, label_mode)
  active_idx = which(!is.na(lbl_cex))
  m = length(active_idx)

  if (m < 2L) {
    return(list(
      coords = xy,
      initial_overlaps = 0L,
      remaining_overlaps = 0L,
      iterations = 0L
    ))
  }

  v_names = as.character(igraph::V(G)$name)
  nchars = pmax(1L, nchar(v_names[active_idx]))
  cexs = lbl_cex[active_idx]

  half_w = .viz_plot_half_w(aspect)
  half_h = 1

  # Physically calibrated half-width / half-height in user coordinates (includes halo padding)
  if (identical(aspect, '16x9')) {
    hw = ((nchars * 0.064 + 0.06) * cexs) * 0.5
    hh = (0.15 * cexs) * 0.5
  } else {
    hw = ((nchars * 0.036 + 0.04) * cexs) * 0.5
    hh = (0.085 * cexs) * 0.5
  }
  max_hw = max(hw)

  x_lim = half_w * 1.01
  y_lim = half_h * 1.01
  x_min_b = ifelse(hw < x_lim, -x_lim + hw, 0)
  x_max_b = ifelse(hw < x_lim, x_lim - hw, 0)
  y_min_b = ifelse(hh < y_lim, -y_lim + hh, 0)
  y_max_b = ifelse(hh < y_lim, y_lim - hh, 0)

  ax = xy[active_idx, 1L]
  ay = xy[active_idx, 2L]

  initial_overlaps = 0L
  remaining_overlaps = 0L
  iter_done = 0L
  damping = 0.60
  max_step_x = half_w * 0.12
  max_step_y = half_h * 0.12

  for (iter in seq_len(as.integer(max_iter))) {
    ord_x = order(ax)
    ax_s = ax[ord_x]
    ay_s = ay[ord_x]
    hw_s = hw[ord_x]
    hh_s = hh[ord_x]

    disp_x = numeric(m)
    disp_y = numeric(m)
    n_ov = 0L

    # Upper bound on partner index that could overlap horizontally
    hi_idx = findInterval(ax_s + hw_s + max_hw, ax_s)

    for (p in seq_len(m - 1L)) {
      hi = hi_idx[p]
      if (hi <= p) next
      xp = ax_s[p]
      yp = ay_s[p]
      hwp = hw_s[p]
      hhp = hh_s[p]

      for (q in (p + 1L):hi) {
        dx = ax_s[q] - xp
        ox = (hwp + hw_s[q]) - abs(dx)
        if (ox <= 0) next
        dy = ay_s[q] - yp
        oy = (hhp + hh_s[q]) - abs(dy)
        if (oy <= 0) next

        n_ov = n_ov + 1L
        orig_p = ord_x[p]
        orig_q = ord_x[q]

        if (ox < oy) {
          push = 0.5 * damping * (ox + 1e-4)
          sgn = if (dx > 0) 1 else if (dx < 0) -1 else if ((p + q) %% 2L == 0L) 1 else -1
          disp_x[orig_p] = disp_x[orig_p] - sgn * push
          disp_x[orig_q] = disp_x[orig_q] + sgn * push
        } else {
          push = 0.5 * damping * (oy + 1e-4)
          sgn = if (dy > 0) 1 else if (dy < 0) -1 else if ((p + q) %% 2L == 0L) 1 else -1
          disp_y[orig_p] = disp_y[orig_p] - sgn * push
          disp_y[orig_q] = disp_y[orig_q] + sgn * push
        }
      }
    }

    if (iter == 1L) {
      initial_overlaps = n_ov
    }
    remaining_overlaps = n_ov
    if (n_ov == 0L) {
      break
    }

    iter_done = iter
    disp_x = pmax(-max_step_x, pmin(max_step_x, disp_x))
    disp_y = pmax(-max_step_y, pmin(max_step_y, disp_y))

    ax = pmax(x_min_b, pmin(x_max_b, ax + disp_x))
    ay = pmax(y_min_b, pmin(y_max_b, ay + disp_y))
  }

  xy[active_idx, 1L] = ax
  xy[active_idx, 2L] = ay

  list(
    coords = xy,
    initial_overlaps = as.integer(initial_overlaps),
    remaining_overlaps = as.integer(remaining_overlaps),
    iterations = as.integer(iter_done)
  )
}

.draw_halo_text = function(x, y, labels, cex = 0.7, font = 1L, col = '#111827', offset_px = 0.75) {
  if (length(labels) == 0L) return(invisible(NULL))
  dx = graphics::strwidth('M', cex = cex) * 0.08 * offset_px
  dy = graphics::strheight('M', cex = cex) * 0.08 * offset_px
  halo_col = grDevices::adjustcolor('white', alpha.f = 0.85)
  for (ox in c(-dx, dx)) {
    for (oy in c(-dy, dy)) {
      graphics::text(x + ox, y + oy, labels = labels, cex = cex, font = font, col = halo_col)
    }
  }
  graphics::text(x, y, labels = labels, cex = cex, font = font, col = col)
}

plot_cohesion_network = function(
    G,
    coords,
    hub_stats = NULL,
    label_mode = 'none',
    aspect = '16x9',
    spread = 1,
    edge_type = NULL,
    pre_oriented = FALSE) {
  if (is.null(hub_stats)) {
    hub_stats = compute_hub_stats(G)
  }

  spread = as.numeric(spread)
  if (length(spread) == 0L || is.na(spread) || !is.finite(spread) || spread <= 0) {
    spread = 1
  }

  nv = as.integer(igraph::vcount(G))
  ne = as.integer(igraph::ecount(G))
  half_w = .viz_plot_half_w(aspect)
  half_h = 1

  op = graphics::par(
    mar = c(0.2, 0.2, 0.2, VIZ_RIGHT_MAR),
    bg = 'white',
    family = 'sans',
    xaxs = 'i',
    yaxs = 'i'
  )
  on.exit(graphics::par(op), add = TRUE)

  graphics::plot.new()
  graphics::plot.window(
    xlim = c(-half_w, half_w) * 1.04,
    ylim = c(-half_h, half_h) * 1.04,
    asp = 1
  )

  if (nv == 0L) {
    graphics::text(0, 0, 'Empty network (no vertices).', col = '#6B7280', cex = 1.0)
    return(invisible(NULL))
  }

  xy = if (isTRUE(pre_oriented)) {
    as.matrix(coords[, 1:2, drop = FALSE])
  } else {
    .orient_coords(coords, aspect = aspect, spread = spread)
  }
  x = xy[, 1L]
  y = xy[, 2L]

  # 1. Draw edges (behind vertices)
  has_cohesion_attr = (ne > 0L) && ('cohesion_edge' %in% igraph::edge_attr_names(G))
  has_cohesion_edges = FALSE
  has_text_edges = FALSE

  if (ne > 0L) {
    e_idx = igraph::ends(G, igraph::E(G), names = FALSE)
    e_alpha = if (ne <= 300L) 0.40 else if (ne <= 1500L) 0.24 else if (ne <= 5000L) 0.14 else 0.08
    e_lwd = if (ne <= 500L) 0.85 else 0.55

    if (has_cohesion_attr) {
      is_coh = as.logical(igraph::edge_attr(G, 'cohesion_edge'))
      is_coh[is.na(is_coh)] = FALSE
      reg_idx = which(!is_coh)
      coh_idx = which(is_coh)
      has_text_edges = length(reg_idx) > 0L
      has_cohesion_edges = length(coh_idx) > 0L

      if (has_text_edges) {
        graphics::segments(
          x[e_idx[reg_idx, 1L]], y[e_idx[reg_idx, 1L]],
          x[e_idx[reg_idx, 2L]], y[e_idx[reg_idx, 2L]],
          col = grDevices::adjustcolor('#64748B', alpha.f = e_alpha),
          lwd = e_lwd,
          lty = 1L
        )
      }
      if (has_cohesion_edges) {
        graphics::segments(
          x[e_idx[coh_idx, 1L]], y[e_idx[coh_idx, 1L]],
          x[e_idx[coh_idx, 2L]], y[e_idx[coh_idx, 2L]],
          col = grDevices::adjustcolor('#0284C7', alpha.f = min(0.55, e_alpha + 0.08)),
          lwd = e_lwd,
          lty = 2L
        )
      }
    } else {
      has_text_edges = TRUE
      graphics::segments(
        x[e_idx[, 1L]], y[e_idx[, 1L]],
        x[e_idx[, 2L]], y[e_idx[, 2L]],
        col = grDevices::adjustcolor('#64748B', alpha.f = e_alpha),
        lwd = e_lwd,
        lty = 1L
      )
    }
  }

  # 2. Draw vertices scaled & colored by degree (ascending order -> hubs on top)
  deg = hub_stats$degree
  k_min = min(deg)
  k_max = max(deg)
  k_range = k_max - k_min
  deg_norm = if (k_range > 0) (deg - k_min) / k_range else rep(0.5, nv)

  pal = grDevices::colorRampPalette(
    c('#9ECAE1', '#4292C6', '#2171B5', '#FD8D3C', '#E31A1C', '#800026')
  )(256L)
  col_idx = pmax(1L, pmin(256L, floor(deg_norm * 255) + 1L))
  v_fill = pal[col_idx]

  cex_min = if (nv <= 80L) 1.05 else if (nv <= 250L) 0.72 else 0.50
  cex_max = if (nv <= 80L) 3.10 else if (nv <= 250L) 2.35 else 1.85
  cex_scale = if (spread > 1) spread^(-0.25) else if (spread < 1) spread^0.35 else 1
  v_cex = (cex_min + deg_norm * (cex_max - cex_min)) * cex_scale

  v_border = ifelse(hub_stats$is_hub, '#111827', '#334155')
  v_lwd = ifelse(hub_stats$is_hub, 1.15, 0.65)

  ord = order(deg)
  graphics::points(
    x[ord],
    y[ord],
    pch = 21L,
    bg = v_fill[ord],
    col = v_border[ord],
    cex = v_cex[ord],
    lwd = v_lwd[ord]
  )

  # 3. Draw labels (default: none)
  v_names = as.character(igraph::V(G)$name)
  lmode = as.character(label_mode)
  lbl_cex = .compute_label_cex(nv, hub_stats, lmode)
  if (lmode == 'hubs') {
    hub_idx = which(!is.na(lbl_cex))
    if (length(hub_idx) > 0L) {
      hub_ord = hub_idx[order(deg[hub_idx])]
      .draw_halo_text(
        x[hub_ord], y[hub_ord],
        labels = v_names[hub_ord],
        cex = lbl_cex[hub_ord[1L]],
        font = 2L,
        col = '#111827'
      )
    }
  } else if (lmode == 'all') {
    reg_idx = ord[!hub_stats$is_hub[ord] & !is.na(lbl_cex[ord])]
    hub_idx = ord[hub_stats$is_hub[ord] & !is.na(lbl_cex[ord])]
    if (length(reg_idx) > 0L) {
      .draw_halo_text(
        x[reg_idx], y[reg_idx],
        labels = v_names[reg_idx],
        cex = lbl_cex[reg_idx[1L]],
        font = 1L,
        col = '#1F2937'
      )
    }
    if (length(hub_idx) > 0L) {
      .draw_halo_text(
        x[hub_idx], y[hub_idx],
        labels = v_names[hub_idx],
        cex = lbl_cex[hub_idx[1L]],
        font = 2L,
        col = '#111827'
      )
    }
  }

  # 4. Right-margin degree colorbar & edge-type legend
  graphics::par(xpd = NA)
  x_plot_right = graphics::grconvertX(1, from = 'npc', to = 'user')
  x_fig_right = graphics::grconvertX(1, from = 'nfc', to = 'user')
  y_plot_bot = graphics::grconvertY(0, from = 'npc', to = 'user')
  y_plot_top = graphics::grconvertY(1, from = 'npc', to = 'user')

  margin_w = x_fig_right - x_plot_right
  plot_h = y_plot_top - y_plot_bot

  bar_x0 = x_plot_right + 0.08 * margin_w
  bar_x1 = x_plot_right + 0.19 * margin_w
  bar_y0 = y_plot_bot + (if (has_cohesion_attr && has_cohesion_edges) 0.24 else 0.12) * plot_h
  bar_y1 = y_plot_bot + 0.86 * plot_h
  bar_h = bar_y1 - bar_y0

  y_seq = seq(bar_y0, bar_y1, length.out = 257L)
  graphics::rect(
    bar_x0, y_seq[-257L], bar_x1, y_seq[-1L],
    col = pal,
    border = NA
  )
  graphics::rect(bar_x0, bar_y0, bar_x1, bar_y1, border = '#334155', lwd = 0.6)

  graphics::text(
    x = (bar_x0 + bar_x1) / 2,
    y = bar_y1 + 0.05 * plot_h,
    labels = 'Degree (k)',
    cex = 0.72,
    font = 2L,
    col = '#1F2937'
  )

  tick_x1 = bar_x1 + 0.04 * margin_w
  label_x = bar_x1 + 0.07 * margin_w

  if (k_range > 0) {
    k_mid = (k_min + k_max) / 2
    tick_vals = c(k_min, k_mid, k_max)
    tick_ys = bar_y0 + ((tick_vals - k_min) / k_range) * bar_h
    tick_lbls = c(
      sprintf('%.0f', k_min),
      if (abs(k_mid - round(k_mid)) < 1e-9) sprintf('%.0f', k_mid) else sprintf('%.1f', k_mid),
      sprintf('%.0f', k_max)
    )
  } else {
    tick_vals = k_min
    tick_ys = (bar_y0 + bar_y1) / 2
    tick_lbls = sprintf('%.0f', k_min)
  }

  graphics::segments(bar_x1, tick_ys, tick_x1, tick_ys, col = '#334155', lwd = 0.6)
  graphics::text(label_x, tick_ys, labels = tick_lbls, adj = c(0, 0.5), cex = 0.64, col = '#334155')

  # Place annotation labels on the colorbar without overlapping existing ticks
  .place_label_y = function(target_y, occupied, gap, y_min, y_max) {
    if (all(abs(target_y - occupied) >= gap)) {
      return(target_y)
    }
    candidates = target_y + as.numeric(outer(c(1, -1), seq_len(12L) * gap))
    candidates = candidates[candidates >= y_min & candidates <= y_max]
    if (length(candidates) == 0L) {
      return(target_y)
    }
    valid = candidates[vapply(candidates, function(cy) all(abs(cy - occupied) >= gap), logical(1))]
    if (length(valid) > 0L) {
      return(valid[which.min(abs(valid - target_y))])
    }
    candidates[which.max(vapply(candidates, function(cy) min(abs(cy - occupied)), numeric(1)))]
  }

  occupied_ys = tick_ys
  min_gap = 0.072 * bar_h

  # Mark mean degree on the colorbar when within range
  if (k_range > 0 && hub_stats$k_mean >= k_min && hub_stats$k_mean <= k_max) {
    mean_y = bar_y0 + ((hub_stats$k_mean - k_min) / k_range) * bar_h
    mean_lbl_y = .place_label_y(mean_y, occupied_ys, min_gap, bar_y0, bar_y1)
    graphics::segments(bar_x0 - 0.04 * margin_w, mean_y, bar_x1, mean_y, col = '#1E40AF', lwd = 1.0, lty = 2L)
    graphics::segments(bar_x1, mean_y, tick_x1, mean_lbl_y, col = '#1E40AF', lwd = 0.8)
    graphics::text(
      label_x, mean_lbl_y,
      labels = sprintf('Mean = %.1f', hub_stats$k_mean),
      adj = c(0, 0.5),
      cex = 0.58,
      font = 2L,
      col = '#1E40AF'
    )
    occupied_ys = c(occupied_ys, mean_lbl_y)
  }

  # Mark hub threshold on the colorbar when within range
  if (hub_stats$k_sd > 0 && k_range > 0 &&
      hub_stats$threshold >= k_min && hub_stats$threshold <= k_max) {
    th_y = bar_y0 + ((hub_stats$threshold - k_min) / k_range) * bar_h
    th_lbl_y = .place_label_y(th_y, occupied_ys, min_gap, bar_y0, bar_y1)
    graphics::segments(bar_x0 - 0.04 * margin_w, th_y, bar_x1, th_y, col = '#111827', lwd = 1.1)
    graphics::segments(bar_x1, th_y, tick_x1, th_lbl_y, col = '#111827', lwd = 0.8)
    graphics::text(
      label_x, th_lbl_y,
      labels = sprintf('Hubs ≥ %.1f', hub_stats$threshold),
      adj = c(0, 0.5),
      cex = 0.58,
      font = 2L,
      col = '#111827'
    )
    occupied_ys = c(occupied_ys, th_lbl_y)
  }

  # Optional compact edge-type legend when cohesion edges are present
  if (has_cohesion_attr && has_cohesion_edges) {
    leg_y1 = y_plot_bot + 0.12 * plot_h
    leg_y2 = y_plot_bot + 0.06 * plot_h
    line_x1 = bar_x0 + 0.14 * margin_w
    txt_x = line_x1 + 0.04 * margin_w

    edge_label = if (is.null(edge_type)) {
      'Text edge'
    } else {
      switch(
        tolower(as.character(edge_type)),
        '1' = 'Adjacency edge',
        'line' = 'Adjacency edge',
        '2' = 'Co-occurrence edge',
        'clique' = 'Co-occurrence edge',
        '3' = 'Dependency edge',
        'dependency-based' = 'Dependency edge',
        'Text edge'
      )
    }

    if (has_text_edges) {
      graphics::segments(bar_x0, leg_y1, line_x1, leg_y1, col = '#64748B', lwd = 1.2, lty = 1L)
      graphics::text(txt_x, leg_y1, labels = edge_label, adj = c(0, 0.5), cex = 0.60, col = '#334155')
    }
    graphics::segments(bar_x0, leg_y2, line_x1, leg_y2, col = '#0284C7', lwd = 1.2, lty = 2L)
    graphics::text(txt_x, leg_y2, labels = 'Cohesion edge', adj = c(0, 0.5), cex = 0.60, col = '#0369A1')
  }

  invisible(NULL)
}

export_network_viz = function(
    G,
    coords,
    file,
    format = 'png',
    dimensions = '16x9',
    label_mode = 'none',
    hub_stats = NULL,
    spread = 1,
    edge_type = NULL,
    pre_oriented = FALSE) {
  if (identical(dimensions, '16x16')) {
    width_cm = 16
    height_cm = 16
  } else {
    width_cm = 16
    height_cm = 9
  }

  fmt = tolower(as.character(format))
  if (fmt == 'svg') {
    if (!isTRUE(capabilities('cairo'))) {
      stop('SVG export requires Cairo graphics support in this R build.')
    }
    grDevices::svg(
      filename = file,
      width = width_cm / 2.54,
      height = height_cm / 2.54,
      bg = 'white'
    )
  } else {
    grDevices::png(
      filename = file,
      width = width_cm,
      height = height_cm,
      units = 'cm',
      res = 300,
      bg = 'white'
    )
  }
  on.exit(grDevices::dev.off(), add = TRUE)

  plot_cohesion_network(
    G,
    coords,
    hub_stats = hub_stats,
    label_mode = label_mode,
    aspect = dimensions,
    spread = spread,
    edge_type = edge_type,
    pre_oriented = pre_oriented
  )
}
