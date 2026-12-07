# leaflet.R
# Interactive Leaflet HTML backend.
#
# Each map function returns a `leaflet_map` object holding a complete HTML
# document. Documents are single files with embedded GeoJSON, styles, and
# JavaScript; Leaflet itself is loaded from a public CDN.

# ------------------------------------------------------------------
# Minimal JSON serialization (no external dependency)
# ------------------------------------------------------------------

.json_escape = function(x) {
  x = gsub("\\\\", "\\\\\\\\", x)
  x = gsub("\"", "\\\\\"", x)
  x = gsub("\n", "\\\\n", x)
  x = gsub("\r", "\\\\r", x)
  gsub("\t", "\\\\t", x)
}

.to_json = function(x) {
  if (is.null(x)) return("null")
  if (is.logical(x) && length(x) == 1) return(if (is.na(x)) "null" else if (x) "true" else "false")
  if (is.numeric(x)) {
    x = round(x, 10)
    return(paste0("[", paste(ifelse(is.finite(x), format(x, scientific = FALSE, trim = TRUE), "null"), collapse = ","), "]"))
  }
  if (is.character(x)) {
    if (length(x) == 1) return(paste0("\"", .json_escape(x), "\""))
    return(paste0("[", paste0("\"", .json_escape(x), "\"", collapse = ","), "]"))
  }
  if (is.list(x)) {
    if (!is.null(names(x))) {
      parts = vapply(seq_along(x), function(i) {
        paste0("\"", .json_escape(names(x)[i]), "\":", .to_json(x[[i]]))
      }, character(1))
      return(paste0("{", paste(parts, collapse = ","), "}"))
    }
    return(paste0("[", paste(vapply(x, .to_json, character(1)), collapse = ","), "]"))
  }
  stop(sprintf("cannot serialize object of class %s to JSON", class(x)[1]))
}

# ------------------------------------------------------------------
# Map container
# ------------------------------------------------------------------

#' Interactive Leaflet map container.
#' @export
LeafletMap = function(html, title = "Tethys Leaflet Map", width = "100%",
                      height = "650px", metadata = list()) {
  structure(list(html = html, title = title, width = width, height = height,
                 metadata = metadata), class = "leaflet_map")
}

#' Print method for Leaflet maps.
#' @export
print.leaflet_map = function(x, ...) {
  cat(sprintf("LeafletMap(\"%s\", dimensions: %s x %s)\n", x$title, x$width, x$height))
  invisible(x)
}

#' Write an interactive map or raw HTML to disk.
#' @export
save_html = function(m, filepath) {
  html = if (inherits(m, "leaflet_map")) m$html else as.character(m)
  dir = dirname(filepath)
  if (nzchar(dir) && !dir.exists(dir)) dir.create(dir, recursive = TRUE)
  final_path = if (endsWith(tolower(filepath), ".html")) filepath else paste0(filepath, ".html")
  writeLines(html, final_path, useBytes = TRUE)
  normalizePath(final_path, winslash = "/", mustWork = FALSE)
}

#' Complete Leaflet HTML document.
#' @export
leaflet_document = function(title, map_id, setup_js, extra_css = "",
                            extra_html_body = "", dark_mode = TRUE,
                            width = "100%", height = "650px") {
  bg = if (dark_mode) "#0f172a" else "#f8fafc"
  panel = if (dark_mode) "rgba(30,41,59,0.85)" else "rgba(255,255,255,0.9)"
  fg = if (dark_mode) "#f1f5f9" else "#0f172a"
  muted = if (dark_mode) "#94a3b8" else "#64748b"
  border = if (dark_mode) "rgba(255,255,255,0.12)" else "rgba(0,0,0,0.1)"
  html = paste0(
    "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n",
    "<meta charset=\"UTF-8\">\n",
    "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">\n",
    "<title>", title, " - TethysPlots</title>\n",
    "<link rel=\"stylesheet\" href=\"https://unpkg.com/leaflet@1.9.4/dist/leaflet.css\">\n",
    "<script src=\"https://unpkg.com/leaflet@1.9.4/dist/leaflet.js\"></script>\n",
    "<style>\n",
    "html, body { margin: 0; padding: 0; background: ", bg, "; color: ", fg,
    "; font-family: 'Segoe UI', Roboto, sans-serif; }\n",
    "#", map_id, " { width: ", width, "; height: ", height, "; border-radius: 10px; }\n",
    ".legend { position: absolute; z-index: 1000; right: 14px; bottom: 24px;",
    " background: ", panel, "; color: ", fg, "; padding: 10px 12px; border-radius: 8px;",
    " border: 1px solid ", border, "; font-size: 12px; line-height: 1.4; }\n",
    ".legend .swatch { display: inline-block; width: 14px; height: 10px; margin-right: 6px; }\n",
    ".panel { position: absolute; z-index: 1000; left: 14px; top: 14px;",
    " background: ", panel, "; color: ", fg, "; padding: 8px 12px; border-radius: 8px;",
    " border: 1px solid ", border, "; font-size: 12px; }\n",
    ".panel .muted { color: ", muted, "; }\n",
    extra_css, "\n</style>\n</head>\n<body>\n",
    "<div id=\"", map_id, "\"></div>\n",
    extra_html_body, "\n",
    "<script>\n", setup_js, "\n</script>\n</body>\n</html>\n"
  )
  html
}

# ------------------------------------------------------------------
# Coordinate reference systems
# ------------------------------------------------------------------

#' Extract a WKT or CRS declaration from an areal-unit container.
#' @export
extract_wkt = function(au) {
  if (is.null(au)) return(NULL)
  if (is.list(au)) {
    for (nm in c("wkt", "crs", "proj", "crs_string")) {
      if (!is.null(au[[nm]]) && length(au[[nm]]) == 1 && nzchar(as.character(au[[nm]]))) {
        return(as.character(au[[nm]]))
      }
    }
  }
  if (is.character(au) && length(au) == 1) return(au)
  NULL
}

#' Whether a WKT or CRS string denotes WGS84 geographic coordinates.
#' @export
is_wgs84_wkt = function(wkt) {
  if (is.null(wkt) || !nzchar(wkt)) return(FALSE)
  grepl("4326|WGS[ _]?84|GEOGCS|GEOGRAPHIC", wkt, ignore.case = TRUE)
}

#' Coordinate transformer description.
#' @export
CoordinateTransformer = function(crs, is_geo, zone = NULL, northern = TRUE,
                                 is_km = FALSE) {
  structure(list(crs = crs, is_geo = is_geo, zone = zone,
                 northern = northern, is_km = is_km),
            class = "coordinate_transformer")
}

#' Build a coordinate transformer from an explicit CRS declaration.
#'
#' Coordinates are never classified by their numeric ranges: a CRS must be
#' supplied, or geographic coordinates must be declared with `is_geo = TRUE`.
#' @export
build_coordinate_transformer = function(points = NULL, crs = NULL, wkt = NULL,
                                        is_geo = NULL, lon_center = NULL,
                                        lat_center = NULL) {
  spec = if (!is.null(wkt) && nzchar(as.character(wkt))) as.character(wkt)
         else if (!is.null(crs)) as.character(crs)
         else NULL
  if (is.null(spec) && isTRUE(is_geo)) spec = "EPSG:4326"
  if (is.null(spec)) {
    stop("A source CRS is required. Supply 'crs' or 'wkt'; coordinate ranges are not used to infer a coordinate system.")
  }
  geo = if (is.null(is_geo)) is_wgs84_wkt(spec) else isTRUE(is_geo)
  if (isTRUE(is_geo) && !geo) {
    stop(sprintf("is_geo=TRUE conflicts with the declared projected CRS %s", spec))
  }
  if (isFALSE(is_geo) && geo) {
    stop(sprintf("is_geo=FALSE conflicts with the declared geographic CRS %s", spec))
  }
  zone = NULL
  northern = TRUE
  mm = regmatches(spec, regexpr("326[0-9]{2}", spec))
  if (length(mm) == 1) {
    zone = as.integer(substr(mm, 4, 5)); northern = TRUE
  } else {
    mm = regmatches(spec, regexpr("327[0-9]{2}", spec))
    if (length(mm) == 1) {
      zone = as.integer(substr(mm, 4, 5)); northern = FALSE
    } else {
      mm = regmatches(spec, regexpr("(UTM|utm)[^0-9]*([0-9]{1,2})", spec))
      if (length(mm) == 1) zone = as.integer(gsub("[^0-9]", "", mm))
    }
  }
  is_km = grepl("km|kilomet", spec, ignore.case = TRUE)
  CoordinateTransformer(spec, geo, zone = zone, northern = northern,
                         is_km = is_km)
}

#' Transform one point to WGS84 longitude/latitude.
#' @export
transform_point = function(tf, pt) {
  if (!inherits(tf, "coordinate_transformer")) stop("tf must be a coordinate transformer")
  if (length(pt) < 2 || !is.finite(pt[1]) || !is.finite(pt[2])) {
    return(c(NA_real_, NA_real_))
  }
  if (isTRUE(tf$is_geo)) {
    return(c(as.numeric(pt[1]), as.numeric(pt[2])))
  }
  if (!is.null(tf$zone)) {
    ll = utm_to_lonlat(pt[1], pt[2], zone = tf$zone, is_km = tf$is_km,
                       northern = tf$northern)
    return(c(ll$lon, ll$lat))
  }
  stop(sprintf("No transformation available for CRS %s", tf$crs))
}

#' Transform all vertices of a polygon to WGS84.
#' @export
transform_polygon = function(tf, poly) {
  m = .as_coord_matrix(poly)
  if (nrow(m) == 0) return(m)
  out = t(apply(m, 1, function(pt) transform_point(tf, pt)))
  out[is.finite(out[, 1]) & is.finite(out[, 2]), , drop = FALSE]
}

.utm_constants = function() {
  a = 6378137.0
  f = 1 / 298.257223563
  e2 = f * (2 - f)
  list(a = a, f = f, e2 = e2, ep2 = e2 / (1 - e2), k0 = 0.9996)
}

#' Convert UTM coordinates to longitude/latitude.
#' @param x Easting.
#' @param y Northing.
#' @param zone UTM zone (1--60).
#' @param is_km Whether coordinates are kilometres.
#' @param northern Northern hemisphere flag.
#' @return List with `lon` and `lat` in degrees.
#' @export
utm_to_lonlat = function(x, y, zone, is_km = FALSE, northern = TRUE) {
  if (zone < 1 || zone > 60) stop("UTM zone must lie in 1:60")
  if (is_km) { x = x * 1000; y = y * 1000 }
  con = .utm_constants()
  a = con$a; e2 = con$e2; ep2 = con$ep2; k0 = con$k0
  x = x - 500000
  if (!northern) y = y - 10000000
  lon0 = (zone - 1) * 6 - 180 + 3
  M = y / k0
  mu = M / (a * (1 - e2 / 4 - 3 * e2^2 / 64 - 5 * e2^3 / 256))
  e1 = (1 - sqrt(1 - e2)) / (1 + sqrt(1 - e2))
  phi1 = mu + (3 * e1 / 2 - 27 * e1^3 / 32) * sin(2 * mu) +
    (21 * e1^2 / 16 - 55 * e1^4 / 32) * sin(4 * mu) +
    (151 * e1^3 / 96) * sin(6 * mu) + (1097 * e1^4 / 512) * sin(8 * mu)
  C1 = ep2 * cos(phi1)^2
  T1 = tan(phi1)^2
  N1 = a / sqrt(1 - e2 * sin(phi1)^2)
  R1 = a * (1 - e2) / (1 - e2 * sin(phi1)^2)^1.5
  D = x / (N1 * k0)
  lat = phi1 - (N1 * tan(phi1) / R1) *
    (D^2 / 2 - (5 + 3 * T1 + 10 * C1 - 4 * C1^2 - 9 * ep2) * D^4 / 24 +
       (61 + 90 * T1 + 298 * C1 + 45 * T1^2 - 252 * ep2 - 3 * C1^2) * D^6 / 720)
  lon = (D - (1 + 2 * T1 + C1) * D^3 / 6 +
           (5 - 2 * C1 + 28 * T1 - 3 * C1^2 + 8 * ep2 + 24 * T1^2) * D^5 / 120) /
    cos(phi1)
  list(lon = lon0 + lon * 180 / pi, lat = lat * 180 / pi)
}

#' Convert longitude/latitude to UTM coordinates.
#' @export
lonlat_to_utm = function(lon, lat, zone, is_km = FALSE) {
  if (zone < 1 || zone > 60) stop("UTM zone must lie in 1:60")
  con = .utm_constants()
  a = con$a; e2 = con$e2; ep2 = con$ep2; k0 = con$k0
  lon0 = (zone - 1) * 6 - 180 + 3
  latr = lat * pi / 180
  N = a / sqrt(1 - e2 * sin(latr)^2)
  T = tan(latr)^2
  C = ep2 * cos(latr)^2
  A = cos(latr) * (lon - lon0) * pi / 180
  M = a * ((1 - e2 / 4 - 3 * e2^2 / 64 - 5 * e2^3 / 256) * latr -
             (3 * e2 / 8 + 3 * e2^2 / 32 + 45 * e2^3 / 1024) * sin(2 * latr) +
             (15 * e2^2 / 256 + 45 * e2^3 / 1024) * sin(4 * latr) -
             (35 * e2^3 / 3072) * sin(6 * latr))
  x = k0 * N * (A + (1 - T + C) * A^3 / 6 +
                  (5 - 18 * T + T^2 + 72 * C - 58 * ep2) * A^5 / 120) + 500000
  y = k0 * (M + N * tan(latr) * (A^2 / 2 + (5 - T + 9 * C + 4 * C^2) * A^4 / 24 +
                                  (61 - 58 * T + T^2 + 600 * C - 330 * ep2) * A^6 / 720))
  if (lat < 0) y = y + 10000000
  if (is_km) { x = x / 1000; y = y / 1000 }
  list(x = x, y = y)
}

# ------------------------------------------------------------------
# GeoJSON helpers
# ------------------------------------------------------------------

.polygon_features = function(polygons, values = NULL, colors = NULL,
                             tooltip_prefix = "Unit", extra = NULL) {
  lapply(seq_along(polygons), function(i) {
    m = .as_coord_matrix(polygons[[i]])
    ring = lapply(seq_len(nrow(m)), function(k) c(m[k, 1], m[k, 2]))
    props = list(id = i,
                 value = if (is.null(values)) NA_real_ else as.numeric(values[i]),
                 color = if (is.null(colors)) "#3b82f6" else colors[i],
                 tooltip = if (is.null(values)) sprintf("%s %d", tooltip_prefix, i)
                           else sprintf("%s %d: %.4g", tooltip_prefix, i, values[i]))
    if (!is.null(extra)) props = c(props, extra)
    list(type = "Feature", properties = props,
         geometry = list(type = "Polygon", coordinates = list(ring)))
  })
}

.geojson_collection = function(features) {
  list(type = "FeatureCollection", features = features)
}

.tf_for = function(au, wkt, is_geo) {
  wkt_str = if (!is.null(wkt)) as.character(wkt) else extract_wkt(au)
  effective_geo = if (is.null(wkt_str) && is.null(is_geo)) TRUE else is_geo
  build_coordinate_transformer(crs = wkt_str, is_geo = effective_geo)
}

.transform_polygons = function(tf, polygons) {
  lapply(polygons, function(p) transform_polygon(tf, p))
}

.transform_centroids = function(tf, centroids) {
  m = .as_coord_matrix(centroids)
  if (nrow(m) == 0) return(m)
  t(apply(m, 1, function(pt) transform_point(tf, pt)))
}

# ------------------------------------------------------------------
# Choropleth
# ------------------------------------------------------------------

#' Interactive polygon choropleth.
#' @export
leaflet_choropleth = function(polygons, values, title = "Spatial Choropleth Map",
                              cmap = "viridis", vmin = NULL, vmax = NULL,
                              clims = NULL, center_zero = FALSE,
                              colorbar_label = "Value", border_color = "#475569",
                              border_width = 1.0, fill_opacity = 0.82,
                              tooltip_prefix = "Unit", au = NULL, wkt = NULL,
                              is_geo = NULL, width = "100%", height = "650px",
                              dark_mode = TRUE, ...) {
  n = length(polygons)
  vals = as.numeric(values)
  if (length(vals) != n) {
    stop(sprintf("length(values) (%d) must match length(polygons) (%d)", length(vals), n))
  }
  tf = .tf_for(au, wkt, is_geo)
  tpoly = .transform_polygons(tf, polygons)
  lims = .resolve_limits(vals, clims, vmin, vmax, center_zero)
  cols = get_cscheme(if (center_zero) "RdBu" else cmap)
  fills = .field_colours(vals, cols, lims)
  features = .polygon_features(tpoly, vals, fills, tooltip_prefix)
  geojson = .to_json(.geojson_collection(features))
  m = .as_coord_matrix(do.call(rbind, tpoly))
  lon_c = mean(m[, 1], na.rm = TRUE); lat_c = mean(m[, 2], na.rm = TRUE)
  legend_cols = .legend_swatches(lims, cols, colorbar_label)
  setup = paste0(
    "var map = L.map('map').setView([", lat_c, ",", lon_c, "], 8);\n",
    "L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', ",
    "{maxZoom: 18, attribution: '&copy; OpenStreetMap contributors'}).addTo(map);\n",
    "var geojson = ", geojson, ";\n",
    "var layer = L.geoJSON(geojson, {\n",
    "  style: function(feature) { return {fillColor: feature.properties.color, ",
    "fillOpacity: ", fill_opacity, ", color: '", border_color, "', weight: ", border_width, "}; },\n",
    "  onEachFeature: function(feature, layer) { layer.bindPopup(feature.properties.tooltip); }\n",
    "}).addTo(map);\n",
    "map.fitBounds(layer.getBounds());\n"
  )
  body = paste0("<div class=\"panel\"><strong>", title, "</strong></div>\n",
                "<div class=\"legend\">", legend_cols, "</div>\n")
  html = leaflet_document(title, "map", setup, extra_html_body = body,
                          dark_mode = dark_mode, width = width, height = height)
  LeafletMap(html, title = title, width = width, height = height,
             metadata = list(n_units = n, vmin = lims[1], vmax = lims[2],
                             is_geo = tf$is_geo, wkt = tf$crs))
}

.legend_swatches = function(lims, cols, label) {
  n = 6
  idx = round(seq(1, length(cols), length.out = n))
  breaks = seq(lims[1], lims[2], length.out = n)
  sw = vapply(seq_len(n), function(i) {
    sprintf("<div><span class=\"swatch\" style=\"background:%s\"></span>%s</div>",
            cols[idx[i]], format(round(breaks[i], 4), trim = TRUE))
  }, character(1))
  paste0("<div><strong>", label, "</strong></div>", paste(rev(sw), collapse = ""))
}

# ------------------------------------------------------------------
# Spatial graph
# ------------------------------------------------------------------

#' Interactive spatial graph over polygons.
#' @export
leaflet_spatial_graph = function(centroids, g = NULL, polygons = NULL,
                                 hull_coords = NULL, pts = NULL,
                                 title = "Spatial Partitioning", au = NULL,
                                 wkt = NULL, is_geo = NULL,
                                 width = "100%", height = "650px",
                                 dark_mode = TRUE, ...) {
  tf = .tf_for(au, wkt, is_geo)
  cm = .transform_centroids(tf, centroids)
  edge_info = extract_graph_edges_and_degrees(g, nrow(cm))
  poly_features = if (!is.null(polygons)) {
    tpoly = .transform_polygons(tf, polygons)
    .polygon_features(tpoly, values = NULL, colors = rep("#93c5fd", length(tpoly)),
                      tooltip_prefix = "Unit")
  } else {
    list()
  }
  e = edge_info$edges
  line_features = list()
  if (nrow(e) > 0) {
    for (i in seq_len(nrow(e))) {
      u = e[i, 1]; v = e[i, 2]
      if (u <= nrow(cm) && v <= nrow(cm)) {
        line_features[[length(line_features) + 1L]] = list(
          type = "Feature", properties = list(kind = "edge"),
          geometry = list(type = "LineString",
                          coordinates = list(c(cm[u, 1], cm[u, 2]),
                                             c(cm[v, 1], cm[v, 2])))
        )
      }
    }
  }
  node_features = lapply(seq_len(nrow(cm)), function(i) {
    list(type = "Feature", properties = list(id = i),
         geometry = list(type = "Point", coordinates = c(cm[i, 1], cm[i, 2])))
  })
  poly_json = .to_json(.geojson_collection(poly_features))
  line_json = .to_json(.geojson_collection(line_features))
  node_json = .to_json(.geojson_collection(node_features))
  lon_c = mean(cm[, 1], na.rm = TRUE); lat_c = mean(cm[, 2], na.rm = TRUE)
  setup = paste0(
    "var map = L.map('map').setView([", lat_c, ",", lon_c, "], 8);\n",
    "L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', ",
    "{maxZoom: 18, attribution: '&copy; OpenStreetMap contributors'}).addTo(map);\n",
    "var polys = ", poly_json, ";\n",
    "L.geoJSON(polys, {style: {color: '#1e293b', weight: 0.6, fillOpacity: 0.10}}).addTo(map);\n",
    "var edges = ", line_json, ";\n",
    "L.geoJSON(edges, {style: {color: '#ef4444', weight: 1.4, opacity: 0.65}}).addTo(map);\n",
    "var nodes = ", node_json, ";\n",
    "L.geoJSON(nodes, {pointToLayer: function(f, latlng) { return L.circleMarker(latlng, ",
    "{radius: 3, color: '#ffffff', weight: 0.6, fillColor: '#111827', fillOpacity: 1}); }}).addTo(map);\n"
  )
  body = paste0("<div class=\"panel\"><strong>", title, "</strong><br>",
                "<span class=\"muted\">", nrow(cm), " units, ", nrow(e),
                " edges</span></div>\n")
  html = leaflet_document(title, "map", setup, extra_html_body = body,
                          dark_mode = dark_mode, width = width, height = height)
  LeafletMap(html, title = title, width = width, height = height,
             metadata = list(n_centroids = nrow(cm), is_geo = tf$is_geo,
                             wkt = tf$crs))
}

# ------------------------------------------------------------------
# Scalar field wrappers
# ------------------------------------------------------------------

#' Interactive habitat suitability map.
#' @export
leaflet_hsi_map = function(hsi, au, title = "Habitat Suitability Index (HSI)",
                           cmap = "viridis", show_centroids = FALSE,
                           show_hull = TRUE, colorbar_label = "HSI", ...) {
  polys = extract_polygons(au)
  leaflet_choropleth(polys, hsi, title = title, cmap = cmap,
                     colorbar_label = colorbar_label,
                     tooltip_prefix = "Habitat Unit", au = au, ...)
}

#' Interactive diffusion field.
#' @export
leaflet_diffusion_map = function(diffusion, au, title = "Spatial Diffusion Field (D)",
                                 cmap = "plasma", colorbar_label = "Diffusion (D)", ...) {
  polys = extract_polygons(au)
  s = length(polys)
  diff_vec = if (length(diffusion) == 1) rep(as.numeric(diffusion), s) else as.numeric(diffusion)
  if (length(diff_vec) != s) stop("diffusion must be scalar or have one value per unit")
  leaflet_choropleth(polys, diff_vec, title = title, cmap = cmap,
                     colorbar_label = colorbar_label,
                     tooltip_prefix = "Spatial Unit", au = au, ...)
}

#' Interactive residence distribution.
#' @export
leaflet_residence_time_map = function(Gamma, au,
                                      title = "Stationary Residence Distribution (pi)",
                                      cmap = "inferno",
                                      colorbar_label = "Stationary pi", ...) {
  Gamma = as.matrix(Gamma)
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
  leaflet_choropleth(polys, pi_vec, title = title, cmap = cmap,
                     colorbar_label = colorbar_label,
                     tooltip_prefix = "Residence Unit", au = au, ...)
}

# ------------------------------------------------------------------
# Advection arrows
# ------------------------------------------------------------------

#' Interactive advective drift field.
#' @export
leaflet_advection_arrows = function(au, hsi = NULL, velocity = 1, Gamma = NULL,
                                    relationship = "exponential", arrow_scale = 1,
                                    arrow_color = "#f8fafc", background = "hsi",
                                    cmap = "viridis",
                                    title = "Advection Drift & Velocity Field",
                                    min_speed_quantile = 0.05,
                                    wkt = NULL, is_geo = NULL,
                                    dark_mode = TRUE, width = "100%",
                                    height = "650px", ...) {
  if (min_speed_quantile < 0 || min_speed_quantile > 1) {
    stop("min_speed_quantile must reside within [0, 1]")
  }
  tf = .tf_for(au, wkt, is_geo)
  cents_raw = .as_coord_matrix(extract_centroids(au))
  cents = .transform_centroids(tf, cents_raw)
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
          dx = cents_raw[j, 1] - cents_raw[i, 1]
          dy = cents_raw[j, 2] - cents_raw[i, 2]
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
        vx[i] = vx[i] + Gamma[i, j] * (cents_raw[j, 1] - cents_raw[i, 1])
        vy[i] = vy[i] + Gamma[i, j] * (cents_raw[j, 2] - cents_raw[i, 2])
      }
    }
  }
  speeds = sqrt(vx^2 + vy^2)
  keep = speeds >= stats::quantile(speeds, min(min_speed_quantile, 0.5))
  arrows = lapply(which(keep), function(i) {
    list(lon = cents[i, 1], lat = cents[i, 2],
         angle = atan2(vy[i], vx[i]) * 180 / pi, speed = speeds[i])
  })
  base_map = if (background == "hsi" && !is.null(hsi)) {
    leaflet_choropleth(extract_polygons(au), hsi, title = title, cmap = cmap,
                       colorbar_label = "HSI", au = au)
  } else {
    leaflet_choropleth(extract_polygons(au), rep(0, length(extract_polygons(au))),
                       title = title, cmap = cmap, colorbar_label = "")
  }
  arrows_json = .to_json(arrows)
  center = colMeans(cents)
  injection = paste0(
    "<script>document.addEventListener('DOMContentLoaded', function() {",
    "var mapEl = document.querySelector('.leaflet-container');",
    "});</script>"
  )
  arrow_js = paste0(
    "var arrows = ", arrows_json, ";\n",
    "arrows.forEach(function(a) {\n",
    "  var html = '<div style=\"transform: rotate(' + (90 - a.angle) + 'deg); color: ",
    arrow_color, "; font-size: 16px;\">&#10148;</div>';\n",
    "  var icon = L.divIcon({className: '', html: html, iconSize: [16, 16]});\n",
    "  L.marker([a.lat, a.lon], {icon: icon}).addTo(map);\n",
    "});\n"
  )
  map_id = "map"
  # Inject arrows after the base map script by rebuilding the document.
  html = sub("</script>\n</body>", paste0(arrow_js, "</script>\n</body>"),
             base_map$html, fixed = TRUE)
  LeafletMap(html, title = title, width = width, height = height,
             metadata = list(n_arrows = length(arrows), max_speed = max(speeds),
                             is_geo = tf$is_geo, wkt = tf$crs))
}

# ------------------------------------------------------------------
# Spatiotemporal slider
# ------------------------------------------------------------------

#' Interactive spatiotemporal map with a time slider.
#' @export
leaflet_spacetime_map = function(unique_t, st_slice_data, au,
                                 title = "Spatiotemporal Field Evolution",
                                 cmap = "viridis",
                                 colorbar_label = "Fitted Mean",
                                 wkt = NULL, is_geo = NULL,
                                 dark_mode = TRUE, width = "100%",
                                 height = "650px", ...) {
  tf = .tf_for(au, wkt, is_geo)
  polys = extract_polygons(au)
  tpoly = .transform_polygons(tf, polys)
  all_vals = unlist(st_slice_data, use.names = FALSE)
  all_vals = all_vals[is.finite(all_vals)]
  if (length(all_vals) == 0) stop("st_slice_data contains no finite values")
  vmin = stats::quantile(all_vals, 0.02); vmax = stats::quantile(all_vals, 0.98)
  if (abs(vmax - vmin) < 1e-12) vmax = vmin + 1
  cols = get_cscheme(cmap)
  slices = lapply(unique_t, function(tt) {
    vals = as.numeric(st_slice_data[[as.character(tt)]])
    if (is.null(vals)) vals = as.numeric(st_slice_data[[which(unique_t == tt)]])
    .field_colours(vals, cols, c(vmin, vmax))
  })
  features = .polygon_features(tpoly, values = NULL, colors = slices[[1]],
                               tooltip_prefix = "Unit")
  geojson = .to_json(.geojson_collection(features))
  slice_json = .to_json(slices)
  times_json = .to_json(unique_t)
  m = .as_coord_matrix(do.call(rbind, tpoly))
  setup = paste0(
    "var map = L.map('map').setView([", mean(m[, 2]), ",", mean(m[, 1]), "], 8);\n",
    "L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', ",
    "{maxZoom: 18, attribution: '&copy; OpenStreetMap contributors'}).addTo(map);\n",
    "var geojson = ", geojson, ";\n",
    "var slices = ", slice_json, ";\n",
    "var times = ", times_json, ";\n",
    "var layer = L.geoJSON(geojson, {style: function(f) { return {fillColor: f.properties.color, ",
    "fillOpacity: 0.82, color: '#334155', weight: 0.8}; }}).addTo(map);\n",
    "map.fitBounds(layer.getBounds());\n",
    "var idx = 0;\n",
    "function applySlice(i) {\n",
    "  idx = i;\n",
    "  layer.eachLayer(function(l) {\n",
    "    var id = l.feature.properties.id - 1;\n",
    "    l.setStyle({fillColor: slices[i][id]});\n",
    "  });\n",
    "  document.getElementById('time-label').innerText = 't = ' + times[i];\n",
    "}\n",
    "document.getElementById('time-slider').max = times.length - 1;\n",
    "document.getElementById('time-slider').addEventListener('input', function(e) { applySlice(parseInt(e.target.value)); });\n",
    "var playing = false, timer = null;\n",
    "document.getElementById('play-btn').addEventListener('click', function() {\n",
    "  playing = !playing;\n",
    "  if (playing) { timer = setInterval(function() { applySlice((idx + 1) % times.length); document.getElementById('time-slider').value = idx; }, 900); }\n",
    "  else { clearInterval(timer); }\n",
    "  this.innerText = playing ? 'Pause' : 'Play';\n",
    "});\n"
  )
  body = paste0(
    "<div class=\"panel\"><strong>", title, "</strong><br><span id=\"time-label\">t = ",
    unique_t[1], "</span></div>\n",
    "<div class=\"legend\" style=\"left:14px; right:auto; bottom:24px;\">",
    .legend_swatches(c(vmin, vmax), cols, colorbar_label), "</div>\n",
    "<div style=\"position:absolute; z-index:1000; left:14px; right:14px; bottom:8px; ",
    "display:flex; gap:8px; align-items:center;\">",
    "<input id=\"time-slider\" type=\"range\" min=\"0\" max=\"", length(unique_t) - 1,
    "\" value=\"0\" style=\"flex:1;\">",
    "<button id=\"play-btn\">Play</button></div>\n"
  )
  html = leaflet_document(title, "map", setup, extra_html_body = body,
                          dark_mode = dark_mode, width = width, height = height)
  LeafletMap(html, title = title, width = width, height = height,
             metadata = list(n_time_slices = length(unique_t),
                             time_points = unique_t, is_geo = tf$is_geo,
                             wkt = tf$crs))
}

# ------------------------------------------------------------------
# Current density and pinch points
# ------------------------------------------------------------------

#' Interactive migratory current density and pinch-point map.
#' @export
leaflet_current_density_map = function(mesh, current_density,
                                       pinch_mask = NULL, pinch_score = NULL,
                                       centroids = NULL, output_html = NULL,
                                       title = "Migratory Current Density & Ecological Pinch-Points",
                                       colormap = "inferno", dark_mode = TRUE,
                                       width = "100%", height = "750px",
                                       legend_title = "Current Density (J)") {
  polys = extract_polygons(mesh)
  if (is.null(polys)) stop("mesh must provide polygons")
  s = length(polys)
  dens = as.numeric(current_density)
  if (length(dens) != s) {
    stop(sprintf("current_density length %d must match mesh units %d", length(dens), s))
  }
  pinch = if (!is.null(pinch_mask) && length(pinch_mask) == s) as.logical(pinch_mask) else rep(FALSE, s)
  score = if (!is.null(pinch_score) && length(pinch_score) == s) as.numeric(pinch_score) else rep(NA_real_, s)
  cents = if (!is.null(centroids) && length(centroids) == s) .as_coord_matrix(centroids)
           else .as_coord_matrix(extract_centroids(mesh))
  lims = range(dens, finite = TRUE)
  cols = get_cscheme(colormap)
  fills = .field_colours(dens, cols, lims)
  features = lapply(seq_len(s), function(i) {
    pr = .polygon_features(list(polys[[i]]), values = dens[i], colors = fills[i],
                           tooltip_prefix = "Unit")[[1]]
    pr$properties$pinch = pinch[i]
    pr$properties$score = score[i]
    pr$properties$tooltip = sprintf("Unit %d<br>J = %.4g<br>pinch = %s%s",
                                    i, dens[i], pinch[i],
                                    if (is.finite(score[i])) sprintf("<br>score = %.4g", score[i]) else "")
    pr
  })
  geojson = .to_json(.geojson_collection(features))
  m = .as_coord_matrix(do.call(rbind, polys))
  setup = paste0(
    "var map = L.map('map').setView([", mean(m[, 2]), ",", mean(m[, 1]), "], 8);\n",
    "L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', ",
    "{maxZoom: 18, attribution: '&copy; OpenStreetMap contributors'}).addTo(map);\n",
    "var geojson = ", geojson, ";\n",
    "var showPinchOnly = false;\n",
    "var layer = L.geoJSON(geojson, {\n",
    "  style: function(f) { return {fillColor: f.properties.color, fillOpacity: 0.82, ",
    "color: f.properties.pinch ? '#f43f5e' : '#334155', weight: f.properties.pinch ? 2.5 : 0.7}; },\n",
    "  onEachFeature: function(f, l) { l.bindPopup(f.properties.tooltip); }\n",
    "}).addTo(map);\n",
    "map.fitBounds(layer.getBounds());\n",
    "document.getElementById('pinch-toggle').addEventListener('change', function(e) {\n",
    "  showPinchOnly = e.target.checked;\n",
    "  layer.eachLayer(function(l) { l.setStyle({opacity: (!showPinchOnly || l.feature.properties.pinch) ? 1 : 0.08, fillOpacity: (!showPinchOnly || l.feature.properties.pinch) ? 0.82 : 0.05}); });\n",
    "});\n"
  )
  stats = sprintf("Units: %d &nbsp; Pinch points: %d &nbsp; Max J: %.4g",
                  s, sum(pinch), max(dens))
  body = paste0(
    "<div class=\"panel\"><strong>", title, "</strong><br><span class=\"muted\">",
    stats, "</span><br><label><input id=\"pinch-toggle\" type=\"checkbox\"> ",
    "pinch points only</label></div>\n",
    "<div class=\"legend\">", .legend_swatches(lims, cols, legend_title), "</div>\n"
  )
  html = leaflet_document(title, "map", setup, extra_html_body = body,
                          dark_mode = dark_mode, width = width, height = height)
  out = LeafletMap(html, title = title, width = width, height = height,
                   metadata = list(n_units = s, n_pinch = sum(pinch),
                                   max_density = max(dens)))
  if (!is.null(output_html)) save_html(out, output_html)
  out
}

# ------------------------------------------------------------------
# Hydrodynamic dashboard
# ------------------------------------------------------------------

#' Interactive hydrodynamic multi-layer dashboard.
#' @export
leaflet_hydrodynamic_dashboard = function(hydro_data, au,
                                          title = "Hydrodynamic Dashboard",
                                          depth_level = 1, cmap = "viridis",
                                          dark_mode = TRUE, width = "100%",
                                          height = "700px", ...) {
  polys = extract_polygons(au)
  s = length(polys)
  fields = list()
  for (nm in c("N2", "salinity", "temperature", "kappa_v", "nu_v")) {
    if (!is.null(hydro_data[[nm]])) {
      mat = as.matrix(hydro_data[[nm]])
      if (nrow(mat) == s && ncol(mat) >= depth_level) {
        fields[[nm]] = mat[, depth_level]
      }
    }
  }
  if (length(fields) == 0) stop("hydro_data has no recognized unit-by-depth fields")
  m = .as_coord_matrix(do.call(rbind, lapply(polys, function(p) .as_coord_matrix(p))))
  layers_js = character(0)
  for (nm in names(fields)) {
    vals = fields[[nm]]
    lims = range(vals, finite = TRUE)
    cols = get_cscheme(cmap)
    fills = .field_colours(vals, cols, lims)
    geojson = .to_json(.geojson_collection(.polygon_features(polys, vals, fills,
                                                             tooltip_prefix = nm)))
    layers_js = c(layers_js, paste0(
      "var layer_", nm, " = L.geoJSON(", geojson, ", {style: function(f) { return ",
      "{fillColor: f.properties.color, fillOpacity: 0.82, color: '#334155', weight: 0.7}; },",
      " onEachFeature: function(f, l) { l.bindPopup(f.properties.tooltip); }}).addTo(map);\n"
    ))
  }
  setup = paste0(
    "var map = L.map('map').setView([", mean(m[, 2]), ",", mean(m[, 1]), "], 8);\n",
    "L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', ",
    "{maxZoom: 18, attribution: '&copy; OpenStreetMap contributors'}).addTo(map);\n",
    paste(layers_js, collapse = ""),
    "var overlays = {", paste(sprintf("\"%s\": layer_%s", names(fields), names(fields)), collapse = ","), "};\n",
    "L.control.layers(null, overlays).addTo(map);\n",
    "map.fitBounds(layer_", names(fields)[1], ".getBounds());\n"
  )
  body = paste0("<div class=\"panel\"><strong>", title, "</strong><br><span class=\"muted\">",
                "depth level ", depth_level, " &middot; layers: ",
                paste(names(fields), collapse = ", "), "</span></div>\n")
  html = leaflet_document(title, "map", setup, extra_html_body = body,
                          dark_mode = dark_mode, width = width, height = height)
  LeafletMap(html, title = title, width = width, height = height,
             metadata = list(fields = names(fields), depth_level = depth_level))
}

# ------------------------------------------------------------------
# Particle tracks
# ------------------------------------------------------------------

#' Interactive particle tracks.
#'
#' @param tracks A list of trajectories; each is an n x 2 matrix of
#'   longitude/latitude (or projected coordinates with `wkt`).
#' @param times Optional list of time labels, one per track.
#' @export
leaflet_particle_tracks = function(tracks, times = NULL,
                                   title = "Particle Tracks",
                                   color = "#38bdf8", wkt = NULL,
                                   is_geo = TRUE, dark_mode = TRUE,
                                   width = "100%", height = "650px", ...) {
  tf = build_coordinate_transformer(crs = wkt, is_geo = is_geo)
  features = list()
  for (k in seq_along(tracks)) {
    m = .as_coord_matrix(tracks[[k]])
    tm = t(apply(m, 1, function(pt) transform_point(tf, pt)))
    features[[length(features) + 1L]] = list(
      type = "Feature", properties = list(track = k, color = color),
      geometry = list(type = "LineString",
                      coordinates = lapply(seq_len(nrow(tm)), function(i) c(tm[i, 1], tm[i, 2])))
    )
  }
  geojson = .to_json(.geojson_collection(features))
  all_pts = .as_coord_matrix(do.call(rbind, lapply(tracks, .as_coord_matrix)))
  pts_ll = t(apply(all_pts, 1, function(pt) transform_point(tf, pt)))
  setup = paste0(
    "var map = L.map('map').setView([", mean(pts_ll[, 2]), ",", mean(pts_ll[, 1]), "], 8);\n",
    "L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', ",
    "{maxZoom: 18, attribution: '&copy; OpenStreetMap contributors'}).addTo(map);\n",
    "var tracks = ", geojson, ";\n",
    "var layer = L.geoJSON(tracks, {style: function(f) { return {color: f.properties.color, weight: 1.6, opacity: 0.75}; }}).addTo(map);\n",
    "map.fitBounds(layer.getBounds());\n"
  )
  body = paste0("<div class=\"panel\"><strong>", title, "</strong><br><span class=\"muted\">",
                length(tracks), " tracks</span></div>\n")
  html = leaflet_document(title, "map", setup, extra_html_body = body,
                          dark_mode = dark_mode, width = width, height = height)
  LeafletMap(html, title = title, width = width, height = height,
             metadata = list(n_tracks = length(tracks)))
}
