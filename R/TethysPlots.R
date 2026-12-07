# TethysPlots.R
# Loader for the R port of TethysPlots.jl: static publication graphics and
# interactive Leaflet GIS dashboards.
#
# Source this file from an R session:
#     source("R/TethysPlots.R")

.tethysplots_source_dir = local({
  ofile = tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (is.null(ofile)) getwd() else dirname(normalizePath(ofile))
})

.tethysplots_files = c(
  "geometry.R",
  "colors.R",
  "static.R",
  "leaflet.R"
)

for (.tethysplots_file in .tethysplots_files) {
  source(file.path(.tethysplots_source_dir, .tethysplots_file), local = FALSE)
}
rm(.tethysplots_file)
