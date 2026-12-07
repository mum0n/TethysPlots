# geometry.R
# Polygon and centroid helpers, spatial domain grids, Matern-3/2 surface
# reconstruction, and graph edge extraction.
#
# Coordinates are represented as lists of (x, y) pairs, two-column matrices,
# or data frames. Every function accepts these forms and returns plain numeric
# vectors or matrices.

# Convert one coordinate-like object to an n x 2 numeric matrix.
.as_coord_matrix = function(x) {
  if (is.null(x)) {
    return(matrix(numeric(0), 0, 2))
  }
  if (is.data.frame(x)) {
    if (ncol(x) < 2) stop("coordinate data frame must have at least two columns")
    return(as.matrix(x[, 1:2, drop = FALSE]))
  }
  if (is.matrix(x)) {
    if (ncol(x) < 2) stop("coordinate matrix must have at least two columns")
    return(matrix(as.numeric(x[, 1:2, drop = FALSE]), ncol = 2))
  }
  if (is.list(x)) {
    if (length(x) == 0) return(matrix(numeric(0), 0, 2))
    if (length(x) == 2 && is.numeric(x[[1]]) && is.numeric(x[[2]]) &&
        length(x[[1]]) == 1 && length(x[[2]]) == 1) {
      return(matrix(c(x[[1]], x[[2]]), ncol = 2))
    }
    rows = lapply(x, function(p) {
      if (length(p) < 2) stop("every coordinate must have at least two values")
      c(as.numeric(p[1]), as.numeric(p[2]))
    })
    return(do.call(rbind, rows))
  }
  if (is.numeric(x) && length(x) >= 2) {
    return(matrix(as.numeric(x[1:2]), ncol = 2))
  }
  stop("unsupported coordinate representation")
}

#' Split a polygon ring into x and y vectors.
#' @export
poly_xy = function(poly) {
  m = .as_coord_matrix(poly)
  list(x = m[, 1], y = m[, 2])
}

#' Split centroids into x and y vectors.
#' @export
centroids_xy = function(centroids) {
  m = .as_coord_matrix(centroids)
  list(x = m[, 1], y = m[, 2])
}

#' Extract the polygon list from an areal-unit container.
#' @export
extract_polygons = function(au) {
  if (is.null(au)) return(NULL)
  if (is.list(au) && !is.data.frame(au) && !is.matrix(au)) {
    for (nm in c("polygons", "polygons_lonlat", "polygons_km", "poly")) {
      if (!is.null(au[[nm]])) return(au[[nm]])
    }
  }
  au
}

#' Extract the centroid list from an areal-unit container.
#' @export
extract_centroids = function(au) {
  if (is.null(au)) return(NULL)
  if (is.list(au) && !is.data.frame(au) && !is.matrix(au)) {
    for (nm in c("centroids", "centroids_lonlat", "centroids_km")) {
      if (!is.null(au[[nm]])) return(au[[nm]])
    }
  }
  au
}

#' Unit grid spanning a padded bounding box.
#' @export
build_spatial_domain_grid = function(coords, grid_res = 150, ext_factor = 0.05,
                                     domain_bbox = NULL) {
  m = .as_coord_matrix(coords)
  if (ncol(m) < 2) stop("coordinates must have at least two columns")
  if (nrow(m) < 1) stop("coordinates must contain at least one point")
  x_range = if (is.null(domain_bbox)) range(m[, 1]) else domain_bbox[1:2]
  y_range = if (is.null(domain_bbox)) range(m[, 2]) else domain_bbox[3:4]
  dx = max(diff(x_range), 1e-6)
  dy = max(diff(y_range), 1e-6)
  list(
    grid_x = seq(x_range[1] - ext_factor * dx, x_range[2] + ext_factor * dx,
                 length.out = grid_res),
    grid_y = seq(y_range[1] - ext_factor * dy, y_range[2] + ext_factor * dy,
                 length.out = grid_res)
  )
}

#' Reconstruct a continuous surface with a regularized Matern-3/2 kernel.
#'
#' @param coords Observation coordinates (n x 2).
#' @param values Scalar observations.
#' @param grid_res Grid resolution along each axis.
#' @param ext_factor Domain expansion fraction.
#' @param length_scale Optional correlation length.
#' @param nugget Tikhonov regularization fraction of the sample variance.
#' @param domain_bbox Optional `(x_min, x_max, y_min, y_max)`.
#' @return List with `grid_x`, `grid_y`, and `surface`.
#' @export
reconstruct_spatial_surface = function(coords, values, grid_res = 150,
                                       ext_factor = 0.05,
                                       length_scale = NULL, nugget = 1e-4,
                                       domain_bbox = NULL) {
  m = .as_coord_matrix(coords)
  v = as.numeric(values)
  if (nrow(m) != length(v)) {
    stop(sprintf("Coordinates rows (%d) and values length (%d) must match",
                 nrow(m), length(v)))
  }
  keep = is.finite(v) & is.finite(m[, 1]) & is.finite(m[, 2])
  m = m[keep, , drop = FALSE]
  v = v[keep]
  n = length(v)
  if (n == 0) stop("No valid non-NA coordinate and value pairs for surface reconstruction")
  grid = build_spatial_domain_grid(m, grid_res = grid_res, ext_factor = ext_factor,
                                   domain_bbox = domain_bbox)
  if (n == 1 || all(abs(v - v[1]) < .Machine$double.eps)) {
    return(list(grid_x = grid$grid_x, grid_y = grid$grid_y,
                surface = matrix(v[1], length(grid$grid_x), length(grid$grid_y))))
  }
  dx = max(diff(range(m[, 1])), 1e-6)
  dy = max(diff(range(m[, 2])), 1e-6)
  ell = if (!is.null(length_scale) && length_scale > 0) {
    as.numeric(length_scale)
  } else {
    max(1.5 * sqrt(dx * dy / (pi * max(n, 1))), 0.05 * max(dx, dy))
  }
  v_mean = mean(v)
  v_cent = v - v_mean
  reg = max(nugget * stats::var(v), 1e-8)
  matern32 = function(d) {
    rr = d / ell
    (1 + sqrt(3) * rr) * exp(-sqrt(3) * rr)
  }
  if (n <= 2000) {
    K = matrix(0, n, n)
    for (j in seq_len(n)) {
      d = sqrt((m[, 1] - m[j, 1])^2 + (m[, 2] - m[j, 2])^2)
      K[, j] = matern32(d)
    }
    diag(K) = diag(K) + reg
    alpha = as.numeric(solve(K, v_cent))
    surface = matrix(0, length(grid$grid_x), length(grid$grid_y))
    for (j in seq_along(grid$grid_y)) {
      for (i in seq_along(grid$grid_x)) {
        d = sqrt((grid$grid_x[i] - m[, 1])^2 + (grid$grid_y[j] - m[, 2])^2)
        surface[i, j] = v_mean + sum(alpha * matern32(d))
      }
    }
  } else {
    surface = matrix(0, length(grid$grid_x), length(grid$grid_y))
    for (j in seq_along(grid$grid_y)) {
      for (i in seq_along(grid$grid_x)) {
        d = sqrt((grid$grid_x[i] - m[, 1])^2 + (grid$grid_y[j] - m[, 2])^2)
        w = matern32(d)
        surface[i, j] = if (sum(w) > 1e-12) sum(w * v) / sum(w) else v_mean
      }
    }
  }
  list(grid_x = grid$grid_x, grid_y = grid$grid_y, surface = surface)
}

#' Extract undirected edges and degrees from a graph representation.
#'
#' Accepts a square adjacency matrix (dense or sparse-like), a two-column edge
#' matrix, or an object with an `edges` field.
#' @export
extract_graph_edges_and_degrees = function(g, n = NULL) {
  if (is.null(g)) {
    nn = if (is.null(n)) 0L else as.integer(n)
    return(list(edges = matrix(integer(0), 0, 2), degrees = integer(nn)))
  }
  if (is.list(g) && !is.null(g$edges)) {
    e = as.matrix(g$edges)
    nn = if (is.null(n)) max(e) else as.integer(n)
    deg = tabulate(as.vector(e), nbins = nn)
    return(list(edges = e[, 1:2, drop = FALSE], degrees = deg))
  }
  if (is.matrix(g) && nrow(g) == ncol(g)) {
    nn = nrow(g)
    ij = which(g != 0 & upper.tri(g), arr.ind = TRUE)
    e = if (nrow(ij) == 0) matrix(integer(0), 0, 2) else ij[, 2:1, drop = FALSE]
    return(list(edges = e, degrees = as.integer(rowSums(g != 0))))
  }
  if (is.matrix(g) && ncol(g) >= 2) {
    e = g[, 1:2, drop = FALSE]
    nn = if (is.null(n)) max(e) else as.integer(n)
    deg = tabulate(as.vector(e), nbins = nn)
    return(list(edges = e, degrees = deg))
  }
  stop("graph must be an adjacency matrix, an edge matrix, or a list with an edges field")
}

# Point-in-polygon test by ray casting.
.point_in_polygon = function(x, y, px, py) {
  n = length(px)
  inside = FALSE
  j = n
  for (i in seq_len(n)) {
    if (((py[i] > y) != (py[j] > y)) &&
        (x < (px[j] - px[i]) * (y - py[i]) / (py[j] - py[i]) + px[i])) {
      inside = !inside
    }
    j = i
  }
  inside
}
