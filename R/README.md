# TethysPlots R port

This directory ports the TethysPlots.jl API to R. Static figures use base R
graphics; interactive maps are standalone Leaflet HTML documents assembled as
strings. No external R package is required beyond the R distribution.

Load the port from the TethysPlots project root:

```r
source("R/TethysPlots.R")
```

## Files

| R file | Julia source | Contents |
| :--- | :--- | :--- |
| `TethysPlots.R` | `TethysPlots.jl` | Loader |
| `geometry.R` | Tethys geometry helpers | Polygon/centroid conversion, domain grids, Matérn-3/2 surface reconstruction, graph edge extraction |
| `colors.R` | `_get_cscheme`, `_map_color_from_range` | Palette ramps, scalar-to-colour mapping, hex/RGB conversion |
| `static.R` | `plotting.jl` | Theme, choropleths, surfaces, graphs, partitions, KDE, paths, occupancy, specialized fields, hydrodynamic diagnostics, interval time series, saving |
| `leaflet.R` | `leaflet.jl` | `LeafletMap`, HTML document generation, CRS transforms, all interactive map functions |
| `test_port.R` | `test/runtests.jl` | Smoke test |

## Conventions

- `=` assignment and roxygen-style `#'` documentation.
- Explicit `stop()` errors for invalid dimensions, unknown selectivity or
  likelihood types, missing CRS declarations, and unsupported file formats.
- Display clipping is confined to colour mapping: out-of-range values take the
  endpoint colour, and non-finite values are light gray. The data are never
  modified.
- No silent fallbacks: an unknown palette falls back to viridis (as in Julia),
  but an unknown CRS, projection, or output format raises.

## Implemented entry points

Static: `choropleth`, `plot_spatial_surface`, `spatial_graph_plot`,
`plot_partition`, `plot_kde_simple`, `render_paths`, `map_point_occupancy`,
`map_individual_occupancy`, `plot_hexagonal_field`, `plot_hsi_choropleth`,
`plot_diffusion_map`, `plot_residence_time_map`, `plot_advection_arrows`,
`plot_hydrodynamic_stratification`, `plot_hydrodynamic_diffusion`,
`plot_hydrodynamic_section`, `timeseries_ci`, `create_theme`, `save_plot`,
`save_plots`, `poly_xy`, `centroids_xy`, `extract_polygons`,
`extract_centroids`, `build_spatial_domain_grid`,
`reconstruct_spatial_surface`, `extract_graph_edges_and_degrees`.

Interactive: `LeafletMap`, `save_html`, `leaflet_choropleth`,
`leaflet_spatial_graph`, `leaflet_hsi_map`, `leaflet_diffusion_map`,
`leaflet_residence_time_map`, `leaflet_advection_arrows`,
`leaflet_spacetime_map`, `leaflet_current_density_map`,
`leaflet_hydrodynamic_dashboard`, `leaflet_particle_tracks`, `utm_to_lonlat`,
`lonlat_to_utm`, `CoordinateTransformer`, `build_coordinate_transformer`,
`transform_point`, `transform_polygon`, `extract_wkt`, `is_wgs84_wkt`.

## Differences from the Julia implementation

- Static functions return a `tethys_plot` object and draw immediately. The
  object stores a redraw function so `save_plot` can reproduce the figure on a
  PNG, PDF, SVG, or JPEG device.
- `create_theme` returns a named list of style attributes rather than a
  Plots.jl attribute set.
- `render_paths!` is named `render_paths` in R (R has no mutating `!`
  convention); it returns the modified plot object.
- The coordinate transformer supports WGS84 geographic coordinates and UTM
  (`EPSG:326xx`/`327xx`). Other projections raise an explicit error.
- Leaflet documents load Leaflet from a public CDN, as the Julia documents do.
  All project data, styles, and map logic are embedded in the HTML file.
- The hydrodynamic dashboard and current-density map expose the same layers
  and values as the Julia versions, with a simpler JavaScript layout.
- `plot_hydrodynamic_section` averages stations that share a transect
  coordinate before calling `image`, because base R requires strictly
  increasing coordinates.
- Figure text is ASCII (`N2`, `kappa_v`, `nu_v`, `pi`) so that the default
  graphics devices do not fail on Greek glyphs.
- The cubic spline is a clamped cubic with zero end derivatives. The bicubic
  selectivity form is a separable cubic interpolation.
- Colour palettes are anchor-based approximations of the Julia ColorSchemes
  ramps, not identical sampled tables.

## Testing

The smoke test runs with R 4.6.2:

```sh
Rscript R/test_port.R
```

It exercises geometry helpers, colour mapping, every static plot family,
every interactive map family, HTML saving, UTM round trips, explicit CRS
failure, and batch saving. It currently passes.
