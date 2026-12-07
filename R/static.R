# static.R
# Static plotting backend built on base R graphics.
#
# Every plotting function draws immediately on the active device and returns a
# `tethys_plot` object whose `draw` function can reproduce the figure on a new
# device. save_plot() uses that function to write PNG, PDF, SVG, or JPEG files.

# ------------------------------------------------------------------
# Plot objects and themes
# ------------------------------------------------------------------

.new_tethys_plot = function(draw, data, title = "", width = 900, height = 600) {
  structure(list(draw = draw, data = data, title = title,
                 width = width, height = height),
            class = "tethys_plot")
}

#' Print a tethys plot object by redrawing it.
#' @export
print.tethys_plot = function(x, ...) {
  x$draw()
  invisible(x)
}

#' Standard plotting attributes.
#'
#' @param fontsize Base font size.
#' @param titlefontsize Title font size.
#' @param font Font family name (recorded; base R device support varies).
#' @param size Figure size in pixels.
#' @return Named list of attributes.
#' @export
create_theme = function(fontsize = 10, titlefontsize = 12, font = "DejaVu Sans",
                        size = c(900, 600)) {
  list(
    legendfontsize = fontsize,
    guidefontsize = fontsize,
    tickfontsize = max(8, fontsize - 1),
    titlefontsize = titlefontsize,
    fontfamily = font,
    size = as.integer(size)
  )
}

.theme = function(theme_kwargs) {
  base = create_theme()
  if (length(theme_kwargs) == 0) return(base)
  for (nm in names(theme_kwargs)) base[[nm]] = theme_kwargs[[nm]]
  base
}

# ------------------------------------------------------------------
# Drawing helpers
# ------------------------------------------------------------------

.draw_polygons = function(polygons, fills = NULL, border = "black",
                          lwd = 0.4, xlim = NULL, ylim = NULL,
                          title = "", xlab = "", ylab = "", asp = 1,
                          cex.main = 1.0) {
  all_xy = lapply(polygons, function(p) poly_xy(p))
  xs_all = unlist(lapply(all_xy, `[[`, "x"))
  ys_all = unlist(lapply(all_xy, `[[`, "y"))
  if (is.null(xlim)) xlim = range(xs_all, finite = TRUE)
  if (is.null(ylim)) ylim = range(ys_all, finite = TRUE)
  graphics::plot(NA, xlim = xlim, ylim = ylim, xlab = xlab, ylab = ylab,
                 main = title, asp = asp, cex.main = cex.main)
  for (i in seq_along(polygons)) {
    xy = all_xy[[i]]
    if (length(xy$x) < 3) next
    fill = if (is.null(fills)) NA else fills[min(i, length(fills))]
    graphics::polygon(xy$x, xy$y, col = fill, border = border, lwd = lwd)
  }
  invisible(list(xlim = xlim, ylim = ylim))
}

.draw_colorbar = function(zlim, cols, label = NULL) {
  # A constant field has a zero-width legend range; expand it for display only.
  if (diff(zlim) <= 0) {
    pad = max(1e-6, abs(zlim[1]) * 0.01)
    zlim = zlim + c(-pad, pad)
  }
  old = graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old))
  graphics::par(fig = c(0.87, 0.91, 0.15, 0.85), mar = c(0, 0, 0, 0),
                new = TRUE)
  z = seq(zlim[1], zlim[2], length.out = length(cols))
  graphics::image(1, z, matrix(z, nrow = 1), col = cols, axes = FALSE,
                  xlab = "", ylab = "")
  graphics::box()
  graphics::axis(4, cex.axis = 0.65)
  if (!is.null(label)) {
    graphics::mtext(label, side = 3, line = 0.3, cex = 0.7)
  }
  invisible(NULL)
}

.resolve_limits = function(values, clims = NULL, vmin = NULL, vmax = NULL,
                           center_zero = FALSE) {
  vals = as.numeric(values)
  valid = vals[is.finite(vals)]
  if (!is.null(clims)) {
    vmin = clims[1]; vmax = clims[2]
  }
  if (is.null(vmin)) vmin = if (length(valid) > 1) stats::quantile(valid, 0.02) else min(valid)
  if (is.null(vmax)) vmax = if (length(valid) > 1) stats::quantile(valid, 0.98) else max(valid)
  if (center_zero) {
    lim = max(abs(vmin), abs(vmax))
    vmin = -lim; vmax = lim
  }
  if (!is.finite(vmin) || !is.finite(vmax)) {
    stop("could not determine finite colour limits from the data")
  }
  c(vmin, vmax)
}

.field_colours = function(values, cols, clims) {
  vapply(values, function(v) map_color_from_range(cols, v, clims[1], clims[2]),
         character(1))
}

# ------------------------------------------------------------------
# Choropleth
# ------------------------------------------------------------------

#' Choropleth of a polygon geometry.
#'
#' @param polygons List of polygon vertex sequences.
#' @param values Scalar vector aligned with `polygons`.
#' @param mode `"plots"` for a static figure or `"leaflet"` for HTML.
#' @param cmap Palette name or colour vector.
#' @param vmin,vmax Value limits.
#' @param clims Explicit `(vmin, vmax)`.
#' @param center_zero Centre the palette on zero and use RdBu.
#' @param show_colorbar Draw a colour legend.
#' @param title Plot title.
#' @param border_color Polygon border colour.
#' @param border_alpha Border alpha (ignored by base R graphics).
#' @param lw Border line width.
#' @param closed Close polygon rings before drawing.
#' @param theme_kwargs Theme overrides.
#' @param colorbar_label Colour legend label.
#' @param ... Passed to the backend.
#' @return A `tethys_plot` or `leaflet_map`.
#' @export
choropleth = function(polygons, values, mode = "plots", cmap = "viridis",
                      vmin = NULL, vmax = NULL, clims = NULL,
                      center_zero = FALSE, show_colorbar = TRUE, title = "",
                      border_color = "black", border_alpha = 0.6, lw = 0.4,
                      closed = TRUE, theme_kwargs = list(),
                      colorbar_label = NULL, ...) {
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_choropleth(polygons, values, cmap = cmap, vmin = vmin,
                              vmax = vmax, clims = clims,
                              center_zero = center_zero, title = title,
                              colorbar_label = if (is.null(colorbar_label)) "Value" else colorbar_label,
                              ...))
  }
  n = length(polygons)
  if (length(values) != n) {
    stop(sprintf("length(values) (%d) must equal length(polygons) (%d)",
                 length(values), n))
  }
  vals = as.numeric(values)
  if (closed) {
    polygons = lapply(polygons, function(p) {
      xy = poly_xy(p)
      if (length(xy$x) > 0 && (xy$x[1] != xy$x[length(xy$x)] ||
                              xy$y[1] != xy$y[length(xy$y)])) {
        xy$x = c(xy$x, xy$x[1]); xy$y = c(xy$y, xy$y[1])
      }
      cbind(xy$x, xy$y)
    })
  }
  scheme_name = if (center_zero) "RdBu" else cmap
  cols = get_cscheme(scheme_name)
  if (all(!is.finite(vals))) {
    lims = c(0, 1)
    fills = rep("#E6E6E6", n)
  } else {
    lims = .resolve_limits(vals, clims, vmin, vmax, center_zero)
    fills = .field_colours(vals, cols, lims)
  }
  theme = .theme(theme_kwargs)
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 5))
    .draw_polygons(polygons, fills, border = border_color, lwd = lw,
                   title = title, xlab = "Coordinate X", ylab = "Coordinate Y")
    if (show_colorbar) .draw_colorbar(lims, cols, colorbar_label)
  }
  draw()
  .new_tethys_plot(draw, list(polygons = polygons, values = vals, clims = lims),
                   title = title, width = theme$size[1], height = theme$size[2])
}

# ------------------------------------------------------------------
# Continuous surface
# ------------------------------------------------------------------

#' Continuous spatial surface reconstructed from scattered observations.
#' @export
plot_spatial_surface = function(coords, values, grid_res = 150,
                                ext_factor = 0.05, cmap = "viridis",
                                show_points = TRUE, show_contours = FALSE,
                                title = "Continuous Spatial Random Field",
                                colorbar_title = NULL, polygons = NULL,
                                point_color = "white", point_size = 2.5,
                                point_alpha = 0.6, clims = NULL,
                                theme_kwargs = list(), ...) {
  m = .as_coord_matrix(coords)
  recon = reconstruct_spatial_surface(m, values, grid_res = grid_res,
                                      ext_factor = ext_factor)
  Z = recon$surface
  lims = if (!is.null(clims)) clims else range(Z[is.finite(Z)])
  cols = get_cscheme(if (is.character(cmap) && length(cmap) == 1) cmap else "viridis")
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 5))
    graphics::image(recon$grid_x, recon$grid_y, Z, col = cols, zlim = lims,
                    xlab = "Coordinate X", ylab = "Coordinate Y",
                    main = title, useRaster = TRUE)
    if (show_contours) {
      graphics::contour(recon$grid_x, recon$grid_y, Z, add = TRUE,
                        col = "black", lwd = 0.6, drawlabels = FALSE)
    }
    if (!is.null(polygons)) {
      for (p in polygons) {
        xy = poly_xy(p)
        if (length(xy$x) > 0) graphics::lines(xy$x, xy$y, col = "black", lwd = 0.8)
      }
    }
    if (show_points && nrow(m) > 0) {
      graphics::points(m[, 1], m[, 2], pch = 21, cex = point_size / 2.5,
                       bg = grDevices::adjustcolor(point_color, point_alpha),
                       col = "black", lwd = 0.4)
    }
    .draw_colorbar(lims, cols, colorbar_title)
  }
  draw()
  .new_tethys_plot(draw, list(coords = m, values = values, surface = recon),
                   title = title)
}

# ------------------------------------------------------------------
# Spatial graph and partition
# ------------------------------------------------------------------

#' Spatial partitioning graph.
#' @export
spatial_graph_plot = function(centroids = NULL, g = NULL, polygons = NULL,
                              hull_coords = NULL, pts = NULL, node_size = 3,
                              node_color = "black", edge_color = "red",
                              edge_alpha = 0.6, title = "Spatial Partitioning",
                              theme_kwargs = list(), mode = "plots", ...) {
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_spatial_graph(centroids, g, polygons = polygons,
                                 hull_coords = hull_coords, pts = pts,
                                 title = title, ...))
  }
  cm = .as_coord_matrix(centroids)
  edge_info = extract_graph_edges_and_degrees(g, nrow(cm))
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 2))
    if (!is.null(polygons)) {
      .draw_polygons(polygons, fills = grDevices::adjustcolor("white", 0.1),
                     border = "black", lwd = 0.5, title = title,
                     xlab = "Coordinate X", ylab = "Coordinate Y")
    } else {
      graphics::plot(cm[, 1], cm[, 2], type = "n", main = title,
                     xlab = "Coordinate X", ylab = "Coordinate Y", asp = 1)
    }
    e = edge_info$edges
    if (nrow(e) > 0) {
      for (i in seq_len(nrow(e))) {
        u = e[i, 1]; v = e[i, 2]
        if (u <= nrow(cm) && v <= nrow(cm)) {
          graphics::segments(cm[u, 1], cm[u, 2], cm[v, 1], cm[v, 2],
                             col = grDevices::adjustcolor(edge_color, edge_alpha),
                             lwd = 1.5)
        }
      }
    }
    if (!is.null(pts)) {
      pm = .as_coord_matrix(pts)
      graphics::points(pm[, 1], pm[, 2], pch = 16, cex = 0.3,
                       col = grDevices::adjustcolor("gray", 0.3))
    }
    graphics::points(cm[, 1], cm[, 2], pch = 21, cex = node_size / 2,
                     bg = node_color, col = "white")
    if (!is.null(hull_coords)) {
      xy = poly_xy(hull_coords)
      if (length(xy$x) > 2) {
        graphics::lines(c(xy$x, xy$x[1]), c(xy$y, xy$y[1]), lty = 2, lwd = 2)
      }
    }
  }
  draw()
  .new_tethys_plot(draw, list(centroids = cm, edges = edge_info$edges),
                   title = title)
}

#' Canonical partition view.
#' @export
plot_partition = function(au, title = "Spatial Partitioning", mode = "plots",
                          ...) {
  polys = extract_polygons(au)
  cents = extract_centroids(au)
  g = if (is.list(au)) au$graph else NULL
  hull = if (is.list(au)) au$hull_coords else NULL
  spatial_graph_plot(centroids = cents, g = g, polygons = polys,
                     hull_coords = hull, title = title, mode = mode, ...)
}

# ------------------------------------------------------------------
# Kernel density
# ------------------------------------------------------------------

#' Two-dimensional Gaussian kernel density heatmap.
#' @export
plot_kde_simple = function(s_coord_tuple, grid_res = 150,
                           title = "Spatial Intensity (KDE)") {
  m = .as_coord_matrix(s_coord_tuple)
  xs = m[, 1]; ys = m[, 2]
  n = length(xs)
  dx = max(diff(range(xs)), 1e-6); dy = max(diff(range(ys)), 1e-6)
  hx = max(1.06 * stats::sd(xs) * n^(-0.2), 0.05 * dx)
  hy = max(1.06 * stats::sd(ys) * n^(-0.2), 0.05 * dy)
  gx = seq(min(xs) - 0.1 * dx, max(xs) + 0.1 * dx, length.out = grid_res)
  gy = seq(min(ys) - 0.1 * dy, max(ys) + 0.1 * dy, length.out = grid_res)
  dens = matrix(0, length(gx), length(gy))
  for (j in seq_along(gy)) {
    for (i in seq_along(gx)) {
      dens[i, j] = sum(exp(-(gx[i] - xs)^2 / (2 * hx^2) -
                             (gy[j] - ys)^2 / (2 * hy^2))) /
        (2 * pi * hx * hy * n)
    }
  }
  cols = get_cscheme("viridis")
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 5))
    graphics::image(gx, gy, dens, col = cols, main = title,
                    xlab = "X", ylab = "Y", useRaster = TRUE)
    graphics::points(xs, ys, pch = 21, bg = grDevices::adjustcolor("white", 0.5),
                     col = "gray30", cex = 0.5)
    .draw_colorbar(range(dens), cols, "Density")
  }
  draw()
  .new_tethys_plot(draw, list(x = gx, y = gy, density = dens), title = title)
}

# ------------------------------------------------------------------
# Paths and occupancy
# ------------------------------------------------------------------

#' Overlay trajectory paths on an existing plot.
#' @export
render_paths = function(p, paths, au = NULL, centroids = NULL, polygons = NULL,
                        labels = NULL, color = "black", lw = 1.0,
                        markersize = 2.0) {
  if (!inherits(p, "tethys_plot")) stop("p must be a tethys_plot")
  poly_list = if (!is.null(au)) extract_polygons(au) else polygons
  cent_list = if (!is.null(au)) extract_centroids(au) else centroids
  cm = .as_coord_matrix(cent_list)
  path_list = if (is.matrix(paths)) {
    lapply(seq_len(nrow(paths)), function(i) paths[i, ])
  } else {
    paths
  }
  p$data$paths = path_list
  p$data$path_color = color
  p$data$path_lw = lw
  old_draw = p$draw
  p$draw = function() {
    old_draw()
    for (k in seq_along(path_list)) {
      idx = path_list[[k]]
      idx = idx[idx >= 1 & idx <= nrow(cm)]
      if (length(idx) > 1) {
        graphics::lines(cm[idx, 1], cm[idx, 2], col = color, lwd = lw)
        graphics::points(cm[idx, 1], cm[idx, 2], pch = 16, cex = markersize / 3,
                         col = color)
      }
    }
  }
  p$draw()
  p
}

#' Draw occupancy of one spatial unit.
#' @export
map_point_occupancy = function(polygons, centroids, id, step = 1,
                               highlight_color = "red", title = "") {
  if (!(id >= 1 && id <= length(polygons))) {
    stop(sprintf("id %d is outside the polygon range", id))
  }
  fills = rep(grDevices::adjustcolor("white", 0.6), length(polygons))
  fills[id] = grDevices::adjustcolor(highlight_color, 0.5)
  ttl = if (nzchar(title)) title else sprintf("Occupancy (Unit %d, Step %d)", id, step)
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 2))
    .draw_polygons(polygons, fills, border = "gray30", lwd = 0.4, title = ttl,
                   xlab = "Coordinate X", ylab = "Coordinate Y")
    if (!is.null(centroids)) {
      cm = .as_coord_matrix(centroids)
      graphics::points(cm[, 1], cm[, 2], pch = 16, cex = 0.5)
    }
  }
  draw()
  .new_tethys_plot(draw, list(id = id, step = step), title = ttl)
}

#' Draw occupancy of one marked individual from a tract matrix.
#' @export
map_individual_occupancy = function(tracts, id, step, au_context) {
  polys = extract_polygons(au_context)
  cents = extract_centroids(au_context)
  unit_idx = tracts[id, step]
  map_point_occupancy(polys, cents, unit_idx, step,
                      title = sprintf("Occupancy of Mark %d at Step %d", id, step))
}

# ------------------------------------------------------------------
# Specialized fields
# ------------------------------------------------------------------

#' Hexagonal (or general polygonal) scalar field.
#' @export
plot_hexagonal_field = function(values, au, mode = "plots", cmap = "viridis",
                                title = "Hexagonal Spatial Field",
                                colorbar_label = NULL, clims = NULL,
                                center_zero = FALSE, ...) {
  polys = extract_polygons(au)
  if (length(polys) != length(values)) {
    stop(sprintf("Dimension mismatch: length(values) (%d) != length(polygons) (%d)",
                 length(values), length(polys)))
  }
  choropleth(polys, values, mode = mode, cmap = cmap, title = title,
             clims = clims, center_zero = center_zero,
             colorbar_label = colorbar_label, show_colorbar = TRUE, ...)
}

#' Habitat suitability choropleth.
#' @export
plot_hsi_choropleth = function(hsi, au, mode = "plots",
                               title = "Habitat Suitability Index (HSI)",
                               cmap = "viridis", show_centroids = FALSE,
                               show_hull = TRUE, show_colorbar = TRUE,
                               border_color = "gray", lw = 0.4, ...) {
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_hsi_map(hsi, au, title = title, cmap = cmap,
                           show_centroids = show_centroids,
                           show_hull = show_hull, ...))
  }
  polys = extract_polygons(au)
  cols = get_cscheme(cmap)
  lims = .resolve_limits(hsi)
  fills = .field_colours(hsi, cols, lims)
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 5))
    .draw_polygons(polys, fills, border = border_color, lwd = lw, title = title,
                   xlab = "Coordinate X", ylab = "Coordinate Y")
    if (show_centroids) {
      cm = .as_coord_matrix(extract_centroids(au))
      graphics::points(cm[, 1], cm[, 2], pch = 21, bg = "black", col = "white",
                       cex = 0.6)
    }
    if (show_hull && !is.null(au$hull_coords)) {
      xy = poly_xy(au$hull_coords)
      graphics::lines(c(xy$x, xy$x[1]), c(xy$y, xy$y[1]), lty = 2, lwd = 1.5)
    }
    if (show_colorbar) .draw_colorbar(lims, cols, "HSI")
  }
  draw()
  .new_tethys_plot(draw, list(values = hsi, clims = lims), title = title)
}

#' Spatial diffusion field.
#' @export
plot_diffusion_map = function(diffusion, au, mode = "plots",
                              title = "Spatial Diffusion / Dispersal Field",
                              cmap = "plasma", show_colorbar = TRUE,
                              border_color = "gray", lw = 0.4, ...) {
  polys = extract_polygons(au)
  s = length(polys)
  diff_vec = if (length(diffusion) == 1) rep(as.numeric(diffusion), s) else as.numeric(diffusion)
  if (length(diff_vec) != s) stop("diffusion must be scalar or have one value per unit")
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_diffusion_map(diffusion, au, title = title, cmap = cmap, ...))
  }
  choropleth(polys, diff_vec, cmap = cmap, title = title,
             show_colorbar = show_colorbar, border_color = border_color,
             lw = lw, colorbar_label = "Diffusion (D)", ...)
}

#' Stationary residence distribution of a Markov kernel.
#' @export
plot_residence_time_map = function(Gamma, au, mode = "plots",
                                   title = "Stationary Residence Distribution (pi)",
                                   cmap = "inferno", show_colorbar = TRUE, ...) {
  Gamma = as.matrix(Gamma)
  if (nrow(Gamma) != ncol(Gamma)) stop("Gamma must be square")
  s = nrow(Gamma)
  pi_vec = rep(1 / s, s)
  for (iter in seq_len(250)) {
    pi_next = as.numeric(pi_vec %*% Gamma)
    total = sum(pi_next)
    if (total > 1e-12) pi_next = pi_next / total
    pi_vec = pi_next
  }
  polys = extract_polygons(au)
  if (length(polys) != s) stop("Gamma dimension must match the number of units")
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_residence_time_map(Gamma, au, title = title, cmap = cmap, ...))
  }
  choropleth(polys, pi_vec, cmap = cmap, title = title,
             show_colorbar = show_colorbar, colorbar_label = "Stationary pi", ...)
}

#' Advective drift field.
#' @export
plot_advection_arrows = function(au, mode = "plots", hsi = NULL, velocity = 1,
                                 Gamma = NULL, relationship = "exponential",
                                 arrow_scale = 1, arrow_color = "white",
                                 background = "hsi", cmap = "viridis",
                                 title = "Advection Drift & Velocity Field",
                                 min_speed_quantile = 0.05, ...) {
  if (min_speed_quantile < 0 || min_speed_quantile > 1) {
    stop("min_speed_quantile must reside within [0, 1]")
  }
  cents = .as_coord_matrix(extract_centroids(au))
  s = nrow(cents)
  vx = numeric(s); vy = numeric(s)
  W = if (is.list(au)) au$W else NULL
  if (!is.null(hsi) && !is.null(W)) {
    W = as.matrix(W)
    for (i in seq_len(s)) {
      for (j in seq_len(s)) {
        if (i == j || W[i, j] == 0) next
        dh = hsi[j] - hsi[i]
        if (dh > 0) {
          dx = cents[j, 1] - cents[i, 1]
          dy = cents[j, 2] - cents[i, 2]
          dist = sqrt(dx^2 + dy^2) + 1e-9
          weight = if (relationship == "exponential") W[i, j] * exp(dh)
                   else if (relationship == "logistic") W[i, j] / (1 + exp(-4 * dh))
                   else W[i, j] * dh
          vx[i] = vx[i] + weight * dx / dist
          vy[i] = vy[i] + weight * dy / dist
        }
      }
    }
    vx = vx * velocity; vy = vy * velocity
  } else if (!is.null(Gamma)) {
    Gamma = as.matrix(Gamma)
    for (i in seq_len(s)) {
      for (j in seq_len(s)) {
        if (i == j) next
        vx[i] = vx[i] + Gamma[i, j] * (cents[j, 1] - cents[i, 1])
        vy[i] = vy[i] + Gamma[i, j] * (cents[j, 2] - cents[i, 2])
      }
    }
  }
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_advection_arrows(au, hsi = hsi, velocity = velocity,
                                    Gamma = Gamma, relationship = relationship,
                                    arrow_scale = arrow_scale,
                                    arrow_color = arrow_color,
                                    background = background, cmap = cmap,
                                    title = title,
                                    min_speed_quantile = min_speed_quantile, ...))
  }
  speeds = sqrt(vx^2 + vy^2)
  max_sp = max(speeds, na.rm = TRUE)
  if (max_sp > 1e-12) {
    dists = vapply(seq_len(min(s, 20)), function(i) {
      min(sqrt((cents[-i, 1] - cents[i, 1])^2 + (cents[-i, 2] - cents[i, 2])^2))
    }, numeric(1))
    avg_spacing = mean(dists)
    scale_fac = (avg_spacing * 0.75 * arrow_scale) / max_sp
    cutoff = stats::quantile(speeds, min(min_speed_quantile, 0.5))
  } else {
    scale_fac = 0; cutoff = Inf
  }
  base_draw = if (background == "hsi" && !is.null(hsi)) {
    p = plot_hsi_choropleth(hsi, au, title = title, cmap = cmap,
                           border_color = "gray40", lw = 0.3,
                           show_centroids = FALSE)
    p$draw
  } else if (background == "polygons") {
    function() {
      .draw_polygons(extract_polygons(au), fills = "white", border = "gray60",
                     lwd = 0.4, title = title, xlab = "Coordinate X",
                     ylab = "Coordinate Y")
    }
  } else {
    function() {
      graphics::plot(cents[, 1], cents[, 2], type = "n", asp = 1,
                     main = title, xlab = "Coordinate X", ylab = "Coordinate Y")
    }
  }
  draw = function() {
    base_draw()
    if (scale_fac > 0) {
      keep = speeds >= cutoff
      graphics::arrows(cents[keep, 1], cents[keep, 2],
                       cents[keep, 1] + vx[keep] * scale_fac,
                       cents[keep, 2] + vy[keep] * scale_fac,
                       col = arrow_color, length = 0.08, lwd = 1.5)
      graphics::points(cents[keep, 1], cents[keep, 2], pch = 16, cex = 0.4,
                       col = arrow_color)
    }
  }
  draw()
  .new_tethys_plot(draw, list(vx = vx, vy = vy), title = title)
}

# ------------------------------------------------------------------
# Hydrodynamic diagnostics
# ------------------------------------------------------------------

.hydro_matrix = function(hydro_data, name, depth_level, n_units) {
  if (is.null(hydro_data[[name]])) stop(sprintf("hydro_data is missing '%s'", name))
  mat = as.matrix(hydro_data[[name]])
  if (nrow(mat) != n_units) stop(sprintf("'%s' must have one row per unit", name))
  if (ncol(mat) < depth_level) stop(sprintf("depth_level %d exceeds '%s' columns", depth_level, name))
  mat[, depth_level]
}

#' Hydrographic stratification diagnostics.
#' @export
plot_hydrodynamic_stratification = function(hydro_data, au, depth_level = 1,
                                            mode = "plots",
                                            title = "Ocean Stratification Diagnostics",
                                            ...) {
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_hydrodynamic_dashboard(hydro_data, au, title = title, ...))
  }
  polys = extract_polygons(au)
  s = length(polys)
  z = if (!is.null(hydro_data$depth_levels)) as.numeric(hydro_data$depth_levels) else 0
  if (depth_level < 1 || depth_level > length(z)) stop("depth_level is out of bounds")
  n2 = .hydro_matrix(hydro_data, "N2", depth_level, s)
  sal = .hydro_matrix(hydro_data, "salinity", depth_level, s)
  draw = function() {
    old = graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old))
    graphics::par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))
    .draw_polygons(polys, .field_colours(n2, get_cscheme("viridis"), range(n2)),
                   border = "gray40", lwd = 0.3,
                   title = sprintf("(A) N2 (z=%g m)", z[depth_level]),
                   xlab = "X", ylab = "Y")
    .draw_polygons(polys, .field_colours(sal, get_cscheme("haline"), range(sal)),
                   border = "gray40", lwd = 0.3,
                   title = sprintf("(B) Salinity (z=%g m)", z[depth_level]),
                   xlab = "X", ylab = "Y")
    graphics::plot(NA, xlim = range(c(n2, sal), finite = TRUE),
                   ylim = rev(range(z)), ylab = "Depth (m)", xlab = "Value",
                   main = "(C) Mean profile")
    n2_mat = as.matrix(hydro_data$N2)
    sal_mat = as.matrix(hydro_data$salinity)
    if (ncol(n2_mat) == length(z) && length(z) > 1) {
      graphics::lines(colMeans(n2_mat, na.rm = TRUE) * 1e4, z,
                      col = "darkblue", lwd = 2)
      graphics::lines(colMeans(sal_mat, na.rm = TRUE), z,
                      col = "darkgreen", lwd = 2, lty = 2)
      graphics::legend("bottomright", legend = c("N2 x 1e4", "Salinity"),
                       col = c("darkblue", "darkgreen"), lty = c(1, 2), bty = "n",
                       cex = 0.7)
    } else {
      graphics::points(mean(n2, na.rm = TRUE) * 1e4, z[depth_level],
                       col = "darkblue", pch = 16)
      graphics::points(mean(sal, na.rm = TRUE), z[depth_level],
                       col = "darkgreen", pch = 17)
    }
  }
  draw()
  .new_tethys_plot(draw, list(N2 = hydro_data$N2, salinity = hydro_data$salinity),
                   title = title)
}

#' Turbulent eddy diffusivity and viscosity diagnostics.
#' @export
plot_hydrodynamic_diffusion = function(hydro_data, au, depth_level = 1,
                                       mode = "plots",
                                       title = "Turbulent Eddy Diffusivity & Viscosity",
                                       ...) {
  if (mode %in% c("leaflet", "html")) {
    return(leaflet_hydrodynamic_dashboard(hydro_data, au, title = title, ...))
  }
  polys = extract_polygons(au)
  s = length(polys)
  z = if (!is.null(hydro_data$depth_levels)) as.numeric(hydro_data$depth_levels) else 0
  if (depth_level < 1 || depth_level > length(z)) stop("depth_level is out of bounds")
  kv = .hydro_matrix(hydro_data, "kappa_v", depth_level, s)
  nv = .hydro_matrix(hydro_data, "nu_v", depth_level, s)
  draw = function() {
    old = graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old))
    graphics::par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))
    .draw_polygons(polys, .field_colours(kv, get_cscheme("plasma"), range(kv)),
                   border = "gray40", lwd = 0.3,
                   title = sprintf("(A) kappa_v (z=%g m)", z[depth_level]),
                   xlab = "X", ylab = "Y")
    .draw_polygons(polys, .field_colours(nv, get_cscheme("cividis"), range(nv)),
                   border = "gray40", lwd = 0.3,
                   title = sprintf("(B) nu_v (z=%g m)", z[depth_level]),
                   xlab = "X", ylab = "Y")
    kv_mat = as.matrix(hydro_data$kappa_v)
    nv_mat = as.matrix(hydro_data$nu_v)
    if (ncol(kv_mat) == length(z) && length(z) > 1) {
      mean_kv = pmax(colMeans(kv_mat, na.rm = TRUE), 1e-8)
      mean_nv = pmax(colMeans(nv_mat, na.rm = TRUE), 1e-8)
      graphics::plot(log10(mean_kv), z, type = "l", col = "purple", lwd = 2,
                     ylim = rev(range(z)), xlab = "log10(coefficient)",
                     ylab = "Depth (m)", main = "(C) Profile")
      graphics::lines(log10(mean_nv), z, col = "darkcyan", lwd = 2, lty = 2)
    } else {
      graphics::plot(log10(max(mean(kv, na.rm = TRUE), 1e-8)), z[depth_level],
                     col = "purple", pch = 16, ylim = rev(range(z)),
                     xlab = "log10(coefficient)", ylab = "Depth (m)",
                     main = "(C) Profile")
      graphics::points(log10(max(mean(nv, na.rm = TRUE), 1e-8)), z[depth_level],
                       col = "darkcyan", pch = 17)
    }
  }
  draw()
  .new_tethys_plot(draw, list(kappa_v = hydro_data$kappa_v, nu_v = hydro_data$nu_v),
                   title = title)
}

#' Vertical transect section with seafloor masking.
#' @export
plot_hydrodynamic_section = function(hydro_data, au, var = "temperature",
                                     coordinate = "lon", along = NULL,
                                     z_coords = NULL, slice_val = NULL,
                                     tolerance = NULL, cmap = NULL,
                                     title = NULL, ...) {
  cents = .as_coord_matrix(extract_centroids(au))
  lons = cents[, 1]; lats = cents[, 2]
  eff_coord = if (!is.null(along)) {
    if (along %in% c("lon", "longitude")) "lat" else "lon"
  } else {
    coordinate
  }
  fixed = if (eff_coord %in% c("lon", "longitude")) lons else lats
  varying = if (eff_coord %in% c("lon", "longitude")) lats else lons
  along_label = if (eff_coord %in% c("lon", "longitude")) "Latitude (deg N)" else "Longitude (deg E)"
  target = if (!is.null(slice_val)) as.numeric(slice_val) else stats::median(fixed)
  tol = if (!is.null(tolerance)) {
    as.numeric(tolerance)
  } else {
    u = sort(unique(fixed))
    spacing = if (length(u) > 1) stats::median(diff(u)) else 0.2
    max(0.04, 1.25 * spacing)
  }
  matched = which(abs(fixed - target) <= tol)
  if (length(matched) == 0) matched = which.min(abs(fixed - target))
  ord = order(varying[matched])
  matched = matched[ord]
  x_coords = varying[matched]

  if (!(var %in% names(hydro_data))) stop(sprintf("hydro_data is missing '%s'", var))
  field = as.matrix(hydro_data[[var]])
  z = if (!is.null(z_coords)) as.numeric(z_coords)
       else if (!is.null(hydro_data$depth_levels)) as.numeric(hydro_data$depth_levels)
       else seq(0, 500, length.out = ncol(field))
  if (ncol(field) < length(z)) {
    stop(sprintf("'%s' has %d depth columns but %d depth coordinates were supplied",
                 var, ncol(field), length(z)))
  }
  sec = field[matched, seq_along(z), drop = FALSE]
  pal = if (!is.null(cmap)) cmap
        else if (var %in% c("temp", "temperature", "bottom_temp")) "thermal"
        else if (var %in% c("sal", "salinity")) "haline"
        else if (var %in% c("N2", "buoyancy")) "viridis"
        else "plasma"
  ttl = if (!is.null(title)) title else
    sprintf("Vertical Transect: %s along %s=%g", var, eff_coord, target)
  seafloor = if (!is.null(hydro_data$seafloor)) as.numeric(hydro_data$seafloor)[matched]
             else if (!is.null(hydro_data$depths)) as.numeric(hydro_data$depths)[matched]
             else NULL
  # Several stations can share the same transect coordinate. Base R image()
  # requires strictly increasing x, so average duplicates along the transect.
  if (anyDuplicated(x_coords)) {
    ux = sort(unique(x_coords))
    sec = t(vapply(ux, function(xv) {
      colMeans(sec[x_coords == xv, , drop = FALSE], na.rm = TRUE)
    }, numeric(ncol(sec))))
    if (!is.null(seafloor)) {
      seafloor = vapply(ux, function(xv) mean(seafloor[x_coords == xv], na.rm = TRUE),
                        numeric(1))
    }
    x_coords = ux
  }
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 5))
    graphics::image(x_coords, z, t(sec), col = get_cscheme(pal),
                    xlab = along_label, ylab = "Depth (m)", main = ttl)
    if (!is.null(seafloor)) {
      graphics::lines(x_coords, seafloor, lwd = 2.5, col = "black")
    }
  }
  draw()
  .new_tethys_plot(draw, list(section = sec, x = x_coords, z = z), title = ttl)
}

# ------------------------------------------------------------------
# Timeseries with interval ribbon
# ------------------------------------------------------------------

#' Mean trajectory with a shaded credible or confidence ribbon.
#' @export
timeseries_ci = function(x = NULL, mean, lower, upper, color = "royalblue",
                         title = "", xlabel = "", ylabel = "",
                         theme_kwargs = list()) {
  meanv = as.numeric(mean)
  lowv = as.numeric(lower)
  upv = as.numeric(upper)
  if (length(lowv) != length(meanv) || length(upv) != length(meanv)) {
    stop("mean, lower, and upper must have equal lengths")
  }
  xvals = if (is.null(x) || length(x) == 0) seq_along(meanv) else x
  draw = function() {
    graphics::par(mar = c(4, 4, 3, 2))
    graphics::plot(xvals, meanv, type = "n", ylim = range(c(lowv, upv, meanv)),
                   xlab = xlabel, ylab = ylabel, main = title)
    graphics::polygon(c(xvals, rev(xvals)), c(lowv, rev(upv)),
                      col = grDevices::adjustcolor(color, 0.2), border = NA)
    graphics::lines(xvals, meanv, col = color, lwd = 2)
  }
  draw()
  .new_tethys_plot(draw, list(x = xvals, mean = meanv, lower = lowv, upper = upv),
                   title = title)
}

# ------------------------------------------------------------------
# Saving
# ------------------------------------------------------------------

#' Save a plot or interactive map.
#'
#' @param p A `tethys_plot` or `leaflet_map`.
#' @param path Destination path.
#' @param fmt Optional format extension.
#' @param dpi Resolution for raster devices.
#' @param width,height Figure size in pixels.
#' @return The output path.
#' @export
save_plot = function(p, path, fmt = NULL, dpi = 150, width = NULL, height = NULL) {
  if (inherits(p, "leaflet_map")) {
    return(save_html(p, path))
  }
  if (!inherits(p, "tethys_plot")) {
    stop("p must be a tethys_plot or leaflet_map")
  }
  if (!is.null(fmt)) {
    ext = paste0(".", tolower(sub("^\\.", "", fmt)))
    if (!endsWith(tolower(path), ext)) path = paste0(path, ext)
  }
  dir = dirname(path)
  if (nzchar(dir) && !dir.exists(dir)) dir.create(dir, recursive = TRUE)
  ext = tolower(tools::file_ext(path))
  w = if (is.null(width)) p$width else width
  h = if (is.null(height)) p$height else height
  if (ext == "png") {
    grDevices::png(path, width = w, height = h, res = dpi)
  } else if (ext == "pdf") {
    grDevices::pdf(path, width = w / dpi, height = h / dpi)
  } else if (ext == "svg") {
    grDevices::svg(path, width = w / dpi, height = h / dpi)
  } else if (ext %in% c("jpg", "jpeg")) {
    grDevices::jpeg(path, width = w, height = h, res = dpi)
  } else {
    stop(sprintf("unsupported plot format: %s", ext))
  }
  on.exit(grDevices::dev.off())
  p$draw()
  invisible(path)
}

#' Save every plot in a named container.
#'
#' @param plots_obj Named list of plots or maps.
#' @param save_dir Destination directory.
#' @param prefix Optional filename prefix.
#' @param fmt Raster format for static plots.
#' @param dpi Resolution.
#' @return Character vector of written paths.
#' @export
save_plots = function(plots_obj, save_dir, prefix = "", fmt = "png", dpi = 150) {
  if (!dir.exists(save_dir)) dir.create(save_dir, recursive = TRUE)
  items = if (!is.null(plots_obj$plots)) plots_obj$plots else plots_obj
  if (is.null(names(items))) names(items) = paste0("plot_", seq_along(items))
  written = character(0)
  for (nm in names(items)) {
    p = items[[nm]]
    if (inherits(p, "leaflet_map")) {
      out = file.path(save_dir, if (nzchar(prefix)) sprintf("%s_%s.html", prefix, nm) else sprintf("%s.html", nm))
      save_html(p, out)
      written = c(written, out)
    } else if (inherits(p, "tethys_plot")) {
      out = file.path(save_dir, if (nzchar(prefix)) sprintf("%s_%s.%s", prefix, nm, fmt) else sprintf("%s.%s", nm, fmt))
      save_plot(p, out, dpi = dpi)
      written = c(written, out)
    } else if (is.list(p)) {
      for (sub_nm in names(p)) {
        sub_p = p[[sub_nm]]
        if (inherits(sub_p, "leaflet_map")) {
          out = file.path(save_dir, sprintf("%s_%s.html", nm, sub_nm))
          save_html(sub_p, out)
        } else if (inherits(sub_p, "tethys_plot")) {
          out = file.path(save_dir, sprintf("%s_%s.%s", nm, sub_nm, fmt))
          save_plot(sub_p, out, dpi = dpi)
        } else {
          next
        }
        written = c(written, out)
      }
    }
  }
  written
}
