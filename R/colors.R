# colors.R
# Named colour ramps, palette resolution, and scalar-to-colour mapping.
#
# Palettes are anchor hex colours expanded with grDevices::colorRampPalette.

.PALETTE_ANCHORS = list(
  viridis = c("#440154", "#3b528b", "#21918c", "#5ec962", "#fde725"),
  plasma = c("#0d0887", "#7e03a8", "#cc4778", "#f89441", "#f0f921"),
  inferno = c("#000004", "#420a68", "#932667", "#dd513a", "#fca50a", "#fcffa4"),
  magma = c("#000004", "#3b0f70", "#8c2981", "#de4968", "#fe9f6d", "#fcfdbf"),
  cividis = c("#00224e", "#123570", "#3b496c", "#575d6d", "#707173",
              "#8a8678", "#a59c74", "#c3b369", "#e1cc55", "#fee838"),
  turbo = c("#30123b", "#4145ab", "#4675ed", "#39a2fc", "#1bcfd4",
            "#24eca6", "#61fc6c", "#a4fc3b", "#d1e834", "#f3c63a",
            "#fe9b2d", "#f36315", "#d93806", "#b11901", "#7a0402"),
  RdBu = c("#67001f", "#d6604d", "#fddbc7", "#f7f7f7", "#d1e5f0",
           "#4393c3", "#053061"),
  Blues = c("#f7fbff", "#c6dbef", "#6baed6", "#2171b5", "#08306b"),
  YlOrRd = c("#ffffcc", "#ffeda0", "#feb24c", "#f03b20", "#bd0026"),
  haline = c("#291d7c", "#2c5a8c", "#3b9e8c", "#8fd07f", "#f5f5b5"),
  thermal = c("#042333", "#593d9c", "#c33c7b", "#f66c3c", "#f9d057", "#fff6d1"),
  balance = c("#181c43", "#2c4a8a", "#6b9ac4", "#f7f7f7", "#c47c6b",
              "#8a2c2c", "#431818"),
  rainbow = c("#6e40aa", "#f05a71", "#ff8c38", "#d1d945", "#5fbf77",
              "#3fb9b9", "#4c6edb")
)

#' Resolve a colour scheme name to a hex ramp.
#'
#' @param cmap Palette name, or a character vector of colours.
#' @param n Number of colours to generate.
#' @return Character vector of hex colours.
#' @export
get_cscheme = function(cmap, n = 256) {
  if (is.character(cmap) && length(cmap) > 1) {
    return(cmap)
  }
  key = if (is.character(cmap) && length(cmap) == 1) cmap else "viridis"
  anchors = .PALETTE_ANCHORS[[key]]
  if (is.null(anchors)) {
    anchors = .PALETTE_ANCHORS[["viridis"]]
  }
  grDevices::colorRampPalette(anchors)(n)
}

#' Map a scalar to a colour in a ramp.
#'
#' Non-finite values return light gray. Values outside `[vmin, vmax]` take the
#' endpoint colours for display only.
#' @export
map_color_from_range = function(cscheme, v, vmin, vmax) {
  if (!is.finite(v)) {
    return("#E6E6E6")
  }
  denom = vmax - vmin
  t = if (abs(denom) <= 1e-12) {
    0.5
  } else if (v < vmin) {
    0.0
  } else if (v > vmax) {
    1.0
  } else {
    (v - vmin) / denom
  }
  idx = 1L + floor(t * (length(cscheme) - 1L))
  cscheme[max(1L, min(length(cscheme), idx))]
}

#' Convert hex colours to an RGB matrix (rows are colours, columns R/G/B).
#' @export
hex_to_rgb = function(hex) {
  t(grDevices::col2rgb(hex)) / 255
}

#' Convert R/G/B values in [0, 1] to hex.
#' @export
rgb_to_hex = function(r, g, b) {
  grDevices::rgb(pmin(1, pmax(0, r)), pmin(1, pmax(0, g)), pmin(1, pmax(0, b)))
}
