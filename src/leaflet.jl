"""
    leaflet.jl

Interactive Leaflet-based HTML visualization engine for the Tethys modeling ecosystem.
Provides standalone, portable, publication-grade interactive HTML visualizations for:
- Geographic tessellations, areal unit graphs, and boundary hulls
- Scalar field choropleths (HSI, diffusion, residence distribution π, random effects, fields)
- Spatiotemporal prediction animations with interactive time sliders
- Advection drift and velocity vector fields (arrowheads, drift speed, and orientation)
- Hydrodynamic multi-panel interactive dashboards
"""

# =============================================================================
# Section 1: LeafletMap Type & Serialization Helpers
# =============================================================================

"""
    LeafletMap

Container holding a complete, self-contained interactive Leaflet HTML visualization.

# Fields
- `html::String`: Complete standalone HTML string embedding CSS, JS, GeoJSON, and map logic.
- `title::String`: Human-readable title of the visualization.
- `width::String`: CSS width specification (default: `"100%"`).
- `height::String`: CSS height specification (default: `"650px"`).
- `metadata::Dict{Symbol, Any}`: Additional metadata (bounding box, number of units, layers).
"""
struct LeafletMap
    html::String
    title::String
    width::String
    height::String
    metadata::Dict{Symbol, Any}
end

function LeafletMap(html::String, title::String, width::String, height::String, metadata::AbstractDict)
    return LeafletMap(html, title, width, height, Dict{Symbol, Any}(Symbol(k) => v for (k, v) in pairs(metadata)))
end

function LeafletMap(html::String; title::String="TethysPlots Leaflet Map", width::String="100%",
           height::String="650px", metadata=Dict{Symbol, Any}())
    meta_dict = if metadata isa AbstractDict
        Dict{Symbol, Any}(Symbol(k) => v for (k, v) in pairs(metadata))
    elseif metadata isa NamedTuple
        Dict{Symbol, Any}(Symbol(k) => v for (k, v) in pairs(metadata))
    else
        Dict{Symbol, Any}()
    end
    return LeafletMap(html, title, width, height, meta_dict)
end

Base.show(io::IO, ::MIME"text/html", m::LeafletMap) = print(io, m.html)

function Base.show(io::IO, m::LeafletMap)
    print(io, "LeafletMap(\"", m.title, "\", dimensions: ", m.width, " × ", m.height, ")")
end

function Base.getproperty(m::LeafletMap, s::Symbol)
    if s === :html_content
        return getfield(m, :html)
    end
    return getfield(m, s)
end

"""
    save_html(m::LeafletMap, filepath::AbstractString)
    save_html(html_str::AbstractString, filepath::AbstractString)

Saves an interactive `LeafletMap` visualization or raw HTML string to a local `.html` file.

# Arguments
- `m`: `LeafletMap` instance or HTML `AbstractString`.
- `filepath::AbstractString`: Destination path for the HTML file.

# Returns
- `String`: Absolute path of the written HTML file.
"""
function save_html(m::LeafletMap, filepath::AbstractString)::String
    dir = dirname(filepath)
    if !isempty(dir) && !isdir(dir)
        mkpath(dir)
    end
    final_path = endswith(filepath, ".html") ? filepath : (filepath * ".html")
    write(final_path, m.html)
    return abspath(final_path)
end


function save_html(html_str::AbstractString, filepath::AbstractString)::String
    dir = dirname(filepath)
    if !isempty(dir) && !isdir(dir)
        mkpath(dir)
    end
    final_path = endswith(filepath, ".html") ? filepath : (filepath * ".html")
    write(final_path, html_str)
    return abspath(final_path)
end


# =============================================================================
# Section 2: HTML/JSON Serialization, Formatting & Unified ColorSchemes
# =============================================================================

"""
    _escape_html(s::AbstractString)::String

Escapes HTML special characters (`&`, `<`, `>`, `"`, `'`) for safe text and
attribute interpolation in generated HTML documents.
"""
function _escape_html(s::AbstractString)::String
    out = replace(String(s), "&" => "&amp;")
    out = replace(out, "<" => "&lt;")
    out = replace(out, ">" => "&gt;")
    out = replace(out, "\"" => "&quot;")
    out = replace(out, "'" => "&#39;")
    return out
end

"""
    _to_json(x)::String

Serializes Julia values to RFC 8259 compliant JSON that is safe to embed inside
HTML `<script>` elements. Non-finite floating-point values (`NaN`, `±Inf`) are
serialized as `null`, and `<`, `>`, `&` inside strings are escaped as Unicode
code points to prevent `</script>` breakout.
"""
function _to_json(x)::String
    io = IOBuffer()
    _write_json(io, x)
    return String(take!(io))
end

_write_json(io::IO, ::Nothing) = write(io, "null")
_write_json(io::IO, ::Missing) = write(io, "null")
_write_json(io::IO, b::Bool) = write(io, b ? "true" : "false")
_write_json(io::IO, n::Integer) = print(io, n)

function _write_json(io::IO, x::Real)
    fx = Float64(x)
    if isfinite(fx)
        print(io, fx)
    else
        write(io, "null")
    end
end

function _write_json(io::IO, s::AbstractString)
    write(io, '"')
    for c in s
        if c == '"'
            write(io, "\\\"")
        elseif c == '\\'
            write(io, "\\\\")
        elseif c == '\b'
            write(io, "\\b")
        elseif c == '\f'
            write(io, "\\f")
        elseif c == '\n'
            write(io, "\\n")
        elseif c == '\r'
            write(io, "\\r")
        elseif c == '\t'
            write(io, "\\t")
        elseif c == '<'
            write(io, "\\u003c")
        elseif c == '>'
            write(io, "\\u003e")
        elseif c == '&'
            write(io, "\\u0026")
        elseif codepoint(c) < 0x20
            write(io, @sprintf("\\u%04x", codepoint(c)))
        else
            write(io, c)
        end
    end
    write(io, '"')
end

_write_json(io::IO, s::Symbol) = _write_json(io, String(s))

function _write_json(io::IO, v::Union{AbstractVector, Tuple})
    write(io, '[')
    first_item = true
    for el in v
        first_item || write(io, ',')
        first_item = false
        _write_json(io, el)
    end
    write(io, ']')
end

function _write_json(io::IO, d::Union{AbstractDict, NamedTuple})
    write(io, '{')
    first_item = true
    for (k, v) in pairs(d)
        first_item || write(io, ',')
        first_item = false
        _write_json(io, string(k))
        write(io, ':')
        _write_json(io, v)
    end
    write(io, '}')
end

_write_json(io::IO, x) = _write_json(io, string(x))

"""
    _fnv1a_hex(s::AbstractString)::String

Computes a deterministic 64-bit FNV-1a hexadecimal digest of `s` for stable,
reproducible HTML element identifiers across sessions.
"""
function _fnv1a_hex(s::AbstractString)::String
    h = UInt64(0xcbf29ce484222325)
    for b in codeunits(String(s))
        h = xor(h, UInt64(b))
        h *= UInt64(0x100000001b3)
    end
    return string(h, base = 16, pad = 16)
end

"""
    _format_scalar(v::Real)::String

Formats a scalar value concisely using significant digits, switching to
scientific notation for very small or very large magnitudes and returning
`"No data"` for non-finite values.
"""
function _format_scalar(v::Real)::String
    fv = Float64(v)
    if !isfinite(fv)
        return "No data"
    elseif fv == 0.0
        return "0"
    elseif abs(fv) < 1e-3 || abs(fv) >= 1e5
        return @sprintf("%.3e", fv)
    else
        return @sprintf("%.4g", fv)
    end
end

"""
    _hex_to_rgb(hex::AbstractString)::Tuple{Float64, Float64, Float64}

Parses a hex color string (e.g. `"#440154"`) into `(r, g, b)` components in `[0, 1]`.
"""
function _hex_to_rgb(hex::AbstractString)::Tuple{Float64, Float64, Float64}
    clean = strip(String(hex), ['#', ' '])
    if length(clean) == 6
        r = parse(Int, clean[1:2], base = 16) / 255.0
        g = parse(Int, clean[3:4], base = 16) / 255.0
        b = parse(Int, clean[5:6], base = 16) / 255.0
        return (r, g, b)
    elseif length(clean) == 3
        r = parse(Int, clean[1:1] * clean[1:1], base = 16) / 255.0
        g = parse(Int, clean[2:2] * clean[2:2], base = 16) / 255.0
        b = parse(Int, clean[3:3] * clean[3:3], base = 16) / 255.0
        return (r, g, b)
    end
    throw(ArgumentError("Invalid hex color string: $(repr(hex))"))
end

"""
    _rgb_to_hex(r::Real, g::Real, b::Real)::String
    _rgb_to_hex(c)::String

Converts `(r, g, b)` floats in `[0, 1]` or a `Colorant` to a 6-digit hex string `"#rrggbb"`.
"""
function _rgb_to_hex(r::Real, g::Real, b::Real)::String
    if r < 0.0 || r > 1.0 || g < 0.0 || g > 1.0 || b < 0.0 || b > 1.0
        throw(ArgumentError("RGB components must be bounded in [0, 1], got ($r, $g, $b)"))
    end
    ir = round(Int, r * 255.0)
    ig = round(Int, g * 255.0)
    ib = round(Int, b * 255.0)
    return @sprintf("#%02x%02x%02x", ir, ig, ib)
end

function _rgb_to_hex(c)::String
    rgb = RGB(c)
    return _rgb_to_hex(Float64(rgb.r), Float64(rgb.g), Float64(rgb.b))
end

"""
    _get_cscheme(cmap)

Resolves a `ColorSchemes.ColorScheme` object from a `ColorScheme`, a `Symbol`
registered in `ColorSchemes`, a vector of hex color strings, or fallback `:viridis`.
"""
function _get_cscheme(cmap)::ColorSchemes.ColorScheme
    if cmap isa ColorSchemes.ColorScheme
        return cmap
    elseif cmap isa Symbol
        return get(ColorSchemes.colorschemes, cmap, ColorSchemes.viridis)
    elseif cmap isa AbstractVector{<:AbstractString} && !isempty(cmap)
        cols = [RGB(_hex_to_rgb(h)...) for h in cmap]
        return ColorSchemes.ColorScheme(cols)
    else
        return ColorSchemes.viridis
    end
end

"""
    _sample_cscheme_hex(cs::ColorSchemes.ColorScheme; n::Int = 256)::Vector{String}

Samples `cs` uniformly at `n` stops across `[0, 1]` and returns `"#rrggbb"` strings.
"""
function _sample_cscheme_hex(cs::ColorSchemes.ColorScheme; n::Int = 256)::Vector{String}
    n >= 2 || throw(ArgumentError("n must be at least 2, got $n"))
    return [_rgb_to_hex(get(cs, t)) for t in range(0.0, 1.0, length = n)]
end

"""
    _resolve_palette(cmap; n::Int = 256)::Vector{String}

Resolves `cmap` (a `Symbol`, `ColorSchemes.ColorScheme`, or vector of hex strings)
through `ColorSchemes` into an `n`-stop vector of hex color strings so static and
interactive backends share identical color encodings.
"""
function _resolve_palette(cmap; n::Int = 256)::Vector{String}
    cs = _get_cscheme(cmap)
    return _sample_cscheme_hex(cs; n = n)
end

"""
    _css_gradient_from_palette(palette::Vector{String}; max_stops::Int = 17)::String

Builds a compact CSS `linear-gradient(to right, ...)` string from `palette`.
"""
function _css_gradient_from_palette(palette::Vector{String}; max_stops::Int = 17)::String
    n = length(palette)
    if n <= max_stops
        return "linear-gradient(to right, " * join(palette, ", ") * ")"
    end
    idxs = unique(round.(Int, range(1, n, length = max_stops)))
    return "linear-gradient(to right, " * join(palette[idxs], ", ") * ")"
end

"""
    _map_color_from_range(cscheme, v, vmin, vmax)

Linearly maps a scalar value `v` in `[vmin, vmax]` to an `RGB` color from `cscheme`.
Values outside `[vmin, vmax]` are display-clipped to the endpoint colors without
modifying caller data; non-finite values (`NaN`, `±Inf`) return neutral light gray.
"""
function _map_color_from_range(cscheme, v, vmin, vmax)
    if !isfinite(v)
        return RGB(0.9, 0.9, 0.9)
    end
    denom = Float64(vmax) - Float64(vmin)
    t = if abs(denom) <= 1e-12
        0.5
    elseif v < vmin
        0.0
    elseif v > vmax
        1.0
    else
        (Float64(v) - Float64(vmin)) / denom
    end
    return RGB(get(cscheme, t))
end

"""
    _map_val_to_hex(v::Real, vmin::Real, vmax::Real, palette::Vector{String};
                    center_zero::Bool = false)::String
    _map_val_to_hex(v::Real, vmin::Real, vmax::Real, cs::ColorSchemes.ColorScheme;
                    center_zero::Bool = false)::String

Maps a real value `v` in `[vmin, vmax]` to a hex color string. Non-finite values
(`NaN`, `±Inf`) map to neutral gray `"#64748b"`.
"""
function _map_val_to_hex(
    v::Real,
    vmin::Real,
    vmax::Real,
    palette::Vector{String};
    center_zero::Bool = false
)::String
    if !isfinite(v)
        return "#64748b"
    end
    if center_zero
        limit = max(abs(vmin), abs(vmax))
        vmin, vmax = -limit, limit
    end
    denom = Float64(vmax) - Float64(vmin)
    t = if abs(denom) <= 1e-12
        0.5
    elseif v < vmin
        0.0
    elseif v > vmax
        1.0
    else
        (Float64(v) - Float64(vmin)) / denom
    end

    n_colors = length(palette)
    if n_colors == 1
        return palette[1]
    end
    idx = clamp(round(Int, t * (n_colors - 1)) + 1, 1, n_colors)
    return palette[idx]
end

function _map_val_to_hex(
    v::Real,
    vmin::Real,
    vmax::Real,
    cs::ColorSchemes.ColorScheme;
    center_zero::Bool = false
)::String
    if !isfinite(v)
        return "#64748b"
    end
    if center_zero
        limit = max(abs(vmin), abs(vmax))
        vmin, vmax = -limit, limit
    end
    return _rgb_to_hex(_map_color_from_range(cs, v, vmin, vmax))
end

"""
    _stationary_distribution(Gamma::AbstractMatrix{<:Real};
                             max_iter::Int = 2000, tol::Real = 1e-10)::Vector{Float64}

Computes the principal left eigenvector `π` satisfying `π * Gamma = π` via power
iteration with an L-infinity convergence check. Emits a warning if convergence is
not reached within `max_iter` iterations.
"""
function _stationary_distribution(
    Gamma::AbstractMatrix{<:Real};
    max_iter::Int = 2000,
    tol::Real = 1e-10
)::Vector{Float64}
    S, S2 = size(Gamma)
    if S != S2 || S == 0
        throw(DimensionMismatch(
            "Transition matrix Gamma must be non-empty and square, got ($S, $S2)."
        ))
    end
    pi_vec = fill(1.0 / S, S)
    res = Inf
    for _ in 1:max_iter
        pi_next = vec(pi_vec' * Gamma)
        s_sum = sum(pi_next)
        if s_sum > 1e-12
            pi_next ./= s_sum
        end
        res = maximum(abs, pi_next .- pi_vec)
        pi_vec = pi_next
        if res <= tol
            return pi_vec
        end
    end
    @warn "Stationary distribution power iteration did not converge within $max_iter iterations (L_inf residual = $res)."
    return pi_vec
end

"""
    _prepare_continuous_field(values; clims = nothing, vmin = nothing, vmax = nothing,
                              center_zero::Bool = false, scale::Symbol = :linear)

Validates and prepares a continuous scalar field for both static and interactive
choropleths. Supports `scale = :linear` and `scale = :log10`, as well as
`clims = nothing` (2nd-98th percentiles), `clims = :extrema` / `:full`, or an
explicit `(vmin, vmax)` tuple.
"""
function _prepare_continuous_field(
    values;
    clims = nothing,
    vmin = nothing,
    vmax = nothing,
    center_zero::Bool = false,
    scale::Symbol = :linear
)
    if !(scale in (:linear, :log10))
        throw(ArgumentError("scale must be :linear or :log10, got $(repr(scale))."))
    end
    if scale == :log10 && center_zero
        throw(ArgumentError("center_zero = true is incompatible with scale = :log10."))
    end

    raw_vals = collect(Float64, values)
    mask = isfinite.(raw_vals)

    work_vals = if scale == :log10
        bad_vals = [v for v in raw_vals if isfinite(v) && v <= 0.0]
        if !isempty(bad_vals)
            throw(ArgumentError(
                "scale = :log10 requires strictly positive finite values; " *
                "found $(length(bad_vals)) non-positive value(s) (min = $(minimum(bad_vals)))."
            ))
        end
        [mask[i] ? log10(raw_vals[i]) : NaN for i in eachindex(raw_vals)]
    else
        raw_vals
    end

    valid_work = work_vals[mask]

    eff_vmin::Float64 = 0.0
    eff_vmax::Float64 = 1.0

    if clims === :extrema || clims === :full
        eff_vmin = !isempty(valid_work) ? minimum(valid_work) : 0.0
        eff_vmax = !isempty(valid_work) ? maximum(valid_work) : 1.0
    elseif clims isa Tuple && length(clims) == 2
        c1, c2 = Float64(clims[1]), Float64(clims[2])
        if !(isfinite(c1) && isfinite(c2) && c1 <= c2)
            throw(ArgumentError("clims tuple must satisfy finite vmin <= vmax, got $clims."))
        end
        if scale == :log10
            if c1 <= 0.0 || c2 <= 0.0
                throw(ArgumentError("clims for scale = :log10 must be strictly positive, got $clims."))
            end
            eff_vmin, eff_vmax = log10(c1), log10(c2)
        else
            eff_vmin, eff_vmax = c1, c2
        end
    elseif clims !== nothing
        throw(ArgumentError(
            "clims must be nothing, :extrema, :full, or a 2-tuple (vmin, vmax); got $(repr(clims))."
        ))
    else
        if vmin !== nothing
            v1 = Float64(vmin)
            if scale == :log10 && v1 <= 0.0
                throw(ArgumentError("vmin for scale = :log10 must be strictly positive, got $vmin."))
            end
            eff_vmin = scale == :log10 ? log10(v1) : v1
        else
            eff_vmin = !isempty(valid_work) ?
                (length(valid_work) > 1 ? quantile(valid_work, 0.02) : minimum(valid_work)) : 0.0
        end
        if vmax !== nothing
            v2 = Float64(vmax)
            if scale == :log10 && v2 <= 0.0
                throw(ArgumentError("vmax for scale = :log10 must be strictly positive, got $vmax."))
            end
            eff_vmax = scale == :log10 ? log10(v2) : v2
        else
            eff_vmax = !isempty(valid_work) ?
                (length(valid_work) > 1 ? quantile(valid_work, 0.98) : maximum(valid_work)) : 1.0
        end
    end

    if center_zero
        lim = max(abs(eff_vmin), abs(eff_vmax))
        eff_vmin, eff_vmax = -lim, lim
    end

    return (
        raw_vals = raw_vals,
        work_vals = work_vals,
        mask = mask,
        vmin = eff_vmin,
        vmax = eff_vmax,
        scale = scale
    )
end

"""
    _prepare_uncertainty_alphas(values_sd, n_poly::Int;
                                min_alpha::Real = 0.25, max_alpha::Real = 0.95)

Validates optional per-unit uncertainty standard deviations `values_sd` and computes
per-unit fill opacity values inversely proportional to normalized uncertainty.
"""
function _prepare_uncertainty_alphas(
    values_sd,
    n_poly::Int;
    min_alpha::Real = 0.25,
    max_alpha::Real = 0.95
)
    if isnothing(values_sd)
        return (
            has_sd = false,
            sd_vals = nothing,
            alphas = fill(Float64(max_alpha), n_poly),
            max_sd = 0.0
        )
    end
    sd_vals = collect(Float64, values_sd)
    if length(sd_vals) != n_poly
        throw(DimensionMismatch(
            "length(values_sd) ($(length(sd_vals))) must match length(polygons) ($n_poly)."
        ))
    end
    finite_sd = filter(isfinite, sd_vals)
    if any(x -> x < 0.0, finite_sd)
        throw(ArgumentError(
            "values_sd must be non-negative; found minimum $(minimum(finite_sd))."
        ))
    end
    max_sd = isempty(finite_sd) ? 0.0 : maximum(finite_sd)
    alphas = Vector{Float64}(undef, n_poly)
    for i in 1:n_poly
        if !isfinite(sd_vals[i])
            alphas[i] = Float64(min_alpha)
        elseif max_sd <= 1e-12
            alphas[i] = Float64(max_alpha)
        else
            u = sd_vals[i] / max_sd
            alphas[i] = Float64(max_alpha) - u * (Float64(max_alpha) - Float64(min_alpha))
        end
    end
    return (has_sd = true, sd_vals = sd_vals, alphas = alphas, max_sd = max_sd)
end

function _is_categorical_values(values, categorical::Bool)::Bool
    categorical && return true
    for v in values
        (ismissing(v) || isnothing(v)) && continue
        if !(v isa Real)
            return true
        end
    end
    return false
end

"""
    _prepare_categorical_field(values, cmap; levels = nothing)

Maps categorical unit values to ordered level names and discrete `RGB` / hex colors.
Missing, `nothing`, or non-finite numeric entries are represented as `nothing`.
"""
function _prepare_categorical_field(values, cmap; levels = nothing)
    n = length(values)
    cats = Vector{Union{Nothing, String}}(undef, n)
    present = String[]
    for i in 1:n
        v = values[i]
        if ismissing(v) || isnothing(v) || (v isa Real && !isfinite(v))
            cats[i] = nothing
        else
            s = string(v)
            cats[i] = s
            push!(present, s)
        end
    end

    cat_levels = if !isnothing(levels)
        lvls = [string(l) for l in levels]
        unseen = setdiff(unique(present), lvls)
        if !isempty(unseen)
            throw(ArgumentError(
                "Categorical value(s) $(unseen) not found in explicit levels $(lvls)."
            ))
        end
        lvls
    else
        sort(unique(present))
    end

    effective_cmap = (cmap === :viridis) ? :tab10 : cmap
    cs = _get_cscheme(effective_cmap)
    k = length(cat_levels)
    level_rgb = Dict{String, RGB{Float64}}()
    level_hex = Dict{String, String}()

    for (idx, lbl) in enumerate(cat_levels)
        c = if k <= length(cs.colors) && length(cs.colors) <= 20
            RGB{Float64}(cs.colors[idx])
        elseif k == 1
            RGB{Float64}(get(cs, 0.5))
        else
            RGB{Float64}(get(cs, (idx - 1) / (k - 1)))
        end
        level_rgb[lbl] = c
        level_hex[lbl] = _rgb_to_hex(c)
    end

    return (
        cats = cats,
        levels = cat_levels,
        level_rgb = level_rgb,
        level_hex = level_hex,
        has_missing = any(isnothing, cats)
    )
end

# =============================================================================
# Section 3: Geodetic & Coordinate Transformations (Delegated to Tethys)
# =============================================================================

# Canonical coordinate transformation routines and types are provided by Tethys



# =============================================================================
# Section 3: Standalone HTML Template Engine
# =============================================================================

"""
    _generate_leaflet_html_document(;
        title::String,
        map_id::String,
        map_setup_js::String,
        extra_css::String = "",
        extra_html_body::String = "",
        dark_mode::Bool = true,
        width::String = "100%",
        height::String = "650px"
    )::String

Builds a self-contained, publication-grade HTML document embedding Leaflet.js,
modern styling (Outfit/Inter fonts, CSS glassmorphism, responsive controls,
layer toggles, colorbars, planar grid canvas, and tooltip logic).
"""
function _generate_leaflet_html_document(;
    title::String,
    map_id::String,
    map_setup_js::String,
    extra_css::String = "",
    extra_html_body::String = "",
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "650px"
)::String
    safe_title = _escape_html(title)
    safe_map_id = _escape_html(map_id)
    bg_color = dark_mode ? "#0f172a" : "#f8fafc"
    panel_bg = dark_mode ? "rgba(30, 41, 59, 0.85)" : "rgba(255, 255, 255, 0.9)"
    text_color = dark_mode ? "#f1f5f9" : "#0f172a"
    text_muted = dark_mode ? "#94a3b8" : "#64748b"
    border_color = dark_mode ? "rgba(255, 255, 255, 0.12)" : "rgba(0, 0, 0, 0.1)"
    accent_color = "#38bdf8"

    return """<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="UTF-8">
  <meta name="viewport" content="width=device-width, initial-scale=1.0">
  <title>$(safe_title) - TethysPlots Interactive Visualization</title>

  <!-- Modern Typography -->
  <link rel="preconnect" href="https://fonts.googleapis.com">
  <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
  <link href="https://fonts.googleapis.com/css2?family=Outfit:wght@300;400;500;600;700&family=JetBrains+Mono:wght@400;500&display=swap" rel="stylesheet">

  <!-- Leaflet CSS -->
  <link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css"
        integrity="sha256-p4NxAoJBhIIN+hmNHrzRCf9tD/miZyoHS5obTRR9BMY="
        crossorigin=""/>

  <!-- Chart.js for Interactive Metrics -->
  <script src="https://cdn.jsdelivr.net/npm/chart.js@4.4.1/dist/chart.umd.min.js"></script>

  <style>
    :root {
      --bg-main: $(bg_color);
      --panel-bg: $(panel_bg);
      --text-main: $(text_color);
      --text-muted: $(text_muted);
      --border-main: $(border_color);
      --accent: $(accent_color);
      --font-main: 'Outfit', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
      --font-mono: 'JetBrains Mono', monospace;
    }

    * {
      box-sizing: border-box;
      margin: 0;
      padding: 0;
    }

    body {
      font-family: var(--font-main);
      background-color: var(--bg-main);
      color: var(--text-main);
      line-height: 1.5;
      padding: 16px;
      overflow-x: hidden;
    }

    .tethys-plots-container {
      max-width: 1440px;
      margin: 0 auto;
      display: flex;
      flex-direction: column;
      gap: 16px;
    }

    .tethys-plots-header {
      display: flex;
      justify-content: space-between;
      align-items: center;
      padding: 14px 20px;
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      -webkit-backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      border-radius: 12px;
      box-shadow: 0 4px 20px rgba(0, 0, 0, 0.15);
    }

    .tethys-plots-title-area h1 {
      font-size: 1.25rem;
      font-weight: 600;
      letter-spacing: -0.02em;
      color: var(--text-main);
      display: flex;
      align-items: center;
      gap: 8px;
    }

    .tethys-plots-badge {
      font-size: 0.72rem;
      font-weight: 600;
      padding: 3px 8px;
      background: rgba(56, 189, 248, 0.15);
      color: var(--accent);
      border: 1px solid rgba(56, 189, 248, 0.3);
      border-radius: 9999px;
      text-transform: uppercase;
      letter-spacing: 0.05em;
    }

    .tethys-plots-subtitle {
      font-size: 0.84rem;
      color: var(--text-muted);
      margin-top: 2px;
    }

    .tethys-plots-map-wrapper {
      position: relative;
      width: $(width);
      height: $(height);
      border-radius: 12px;
      overflow: hidden;
      border: 1px solid var(--border-main);
      box-shadow: 0 8px 30px rgba(0, 0, 0, 0.2);
    }

    #$(safe_map_id) {
      width: 100%;
      height: 100%;
      background: $(dark_mode ? "#0b0f19" : "#e2e8f0");
    }

    /* Planar Grid Background (1:1 length scales for non-geographic coordinates) */
    .tethys-plots-planar-bg {
      background-color: $(dark_mode ? "#090d16" : "#f8fafc") !important;
      background-image:
        linear-gradient($(dark_mode ? "rgba(255, 255, 255, 0.05)" : "rgba(0, 0, 0, 0.06)") 1px, transparent 1px),
        linear-gradient(90deg, $(dark_mode ? "rgba(255, 255, 255, 0.05)" : "rgba(0, 0, 0, 0.06)") 1px, transparent 1px),
        linear-gradient($(dark_mode ? "rgba(255, 255, 255, 0.015)" : "rgba(0, 0, 0, 0.02)") 1px, transparent 1px),
        linear-gradient(90deg, $(dark_mode ? "rgba(255, 255, 255, 0.015)" : "rgba(0, 0, 0, 0.02)") 1px, transparent 1px) !important;
      background-size: 50px 50px, 50px 50px, 10px 10px, 10px 10px !important;
    }

    .tethys-plots-coord-indicator {
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      -webkit-backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      padding: 5px 12px;
      border-radius: 8px;
      font-family: var(--font-mono);
      font-size: 0.78rem;
      color: var(--accent);
      box-shadow: 0 4px 15px rgba(0,0,0,0.25);
      font-weight: 500;
    }

    /* Custom Leaflet Controls & Legends */
    .leaflet-control-layers {
      background: var(--panel-bg) !important;
      color: var(--text-main) !important;
      border: 1px solid var(--border-main) !important;
      border-radius: 10px !important;
      box-shadow: 0 4px 15px rgba(0,0,0,0.2) !important;
      font-family: var(--font-main) !important;
      font-size: 0.85rem !important;
      backdrop-filter: blur(10px);
    }

    .leaflet-control-layers label {
      display: flex;
      align-items: center;
      gap: 6px;
      margin: 4px 0;
      cursor: pointer;
    }

    .tethys-plots-legend {
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      padding: 10px 14px;
      border-radius: 10px;
      color: var(--text-main);
      font-size: 0.82rem;
      box-shadow: 0 4px 15px rgba(0,0,0,0.2);
      line-height: 1.3;
      max-width: 260px;
    }

    .tethys-plots-legend-title {
      font-weight: 600;
      margin-bottom: 6px;
      font-size: 0.85rem;
      color: var(--text-main);
    }

    .tethys-plots-colorbar {
      height: 12px;
      border-radius: 4px;
      margin: 6px 0 4px 0;
      border: 1px solid rgba(255, 255, 255, 0.15);
    }

    .tethys-plots-colorbar-labels {
      display: flex;
      justify-content: space-between;
      font-size: 0.75rem;
      font-family: var(--font-mono);
      color: var(--text-muted);
    }

    .tethys-plots-nodata-row {
      display: flex;
      align-items: center;
      gap: 6px;
      margin-top: 6px;
      font-size: 0.75rem;
      color: var(--text-muted);
    }

    .tethys-plots-nodata-swatch {
      width: 12px;
      height: 12px;
      border-radius: 2px;
      background: #64748b;
      border: 1px solid rgba(255, 255, 255, 0.2);
      display: inline-block;
    }

    .tethys-plots-popup {
      font-family: var(--font-main);
      font-size: 0.84rem;
      line-height: 1.4;
      color: #0f172a;
    }

    .tethys-plots-popup-title {
      font-weight: 700;
      font-size: 0.92rem;
      margin-bottom: 4px;
      color: #0369a1;
      border-bottom: 1px solid #e2e8f0;
      padding-bottom: 2px;
    }

    .tethys-plots-popup-row {
      display: flex;
      justify-content: space-between;
      gap: 12px;
      margin: 2px 0;
    }

    .tethys-plots-popup-label {
      color: #64748b;
      font-weight: 500;
    }

    .tethys-plots-popup-val {
      font-family: var(--font-mono);
      font-weight: 600;
      color: #0f172a;
    }

    .tethys-plots-controls-bar {
      display: flex;
      gap: 10px;
      align-items: center;
      flex-wrap: wrap;
    }

    .tethys-plots-btn {
      background: var(--panel-bg);
      color: var(--text-main);
      border: 1px solid var(--border-main);
      padding: 6px 12px;
      border-radius: 8px;
      cursor: pointer;
      font-family: var(--font-main);
      font-size: 0.82rem;
      font-weight: 500;
      display: inline-flex;
      align-items: center;
      gap: 6px;
      transition: all 0.2s ease;
    }

    .tethys-plots-btn:hover {
      background: rgba(56, 189, 248, 0.2);
      border-color: var(--accent);
      color: #fff;
    }

    .tethys-plots-arrow-icon-container {
      background: transparent !important;
      border: none !important;
    }

    .tethys-plots-arrow-head {
      transition: transform 0.15s ease-out;
      filter: drop-shadow(0 1px 2px rgba(0,0,0,0.6));
    }

    $(extra_css)
  </style>
</head>
<body>

  <div class="tethys-plots-container">
    <header class="tethys-plots-header">
      <div class="tethys-plots-title-area">
        <h1>
          <span>$(safe_title)</span>
          <span class="tethys-plots-badge">TethysPlots Interactive</span>
        </h1>
        <div class="tethys-plots-subtitle">Spatial &amp; Oceanographic Visualization Engine</div>
      </div>
      <div class="tethys-plots-controls-bar">
        <button class="tethys-plots-btn" onclick="resetMapView()">&#x27F2; Reset View</button>
      </div>
    </header>

    <div class="tethys-plots-map-wrapper">
      <div id="$(safe_map_id)"></div>
    </div>

    $(extra_html_body)
  </div>

  <!-- Leaflet JS -->
  <script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"
          integrity="sha256-20nQCchB9co0qIjJZRGuk2/Z9VM+kNiyxNV1lvTlZBo="
          crossorigin=""></script>

  <script>
    function escapeHtml(str) {
      return String(str)
        .replace(/&/g, '&amp;')
        .replace(/</g, '&lt;')
        .replace(/>/g, '&gt;')
        .replace(/"/g, '&quot;')
        .replace(/'/g, '&#39;');
    }
    $(map_setup_js)
  </script>
</body>
</html>
"""
end


# =============================================================================
# Section 4: Geographic Choropleths & Spatial Graph Visualizations
# =============================================================================

"""
    leaflet_choropleth(polygons, values;
                       title="Spatial Choropleth Map", cmap=:viridis,
                       vmin=nothing, vmax=nothing, clims=nothing, center_zero=false,
                       colorbar_label="Value", border_color="#333333", border_width=1.0,
                       fill_opacity=0.82, tooltip_prefix="Unit", extra_props=nothing,
                       width="100%", height="650px", dark_mode=true, kwargs...)

Renders an interactive polygon choropleth map in Leaflet HTML format.

# Mathematical Formulation
Each spatial unit ``i \\in \\{1,\\dots,S\\}`` is mapped to color ``\\mathcal{C}(v_i)``
interpolated across `cmap` over ``[v_{\\min}, v_{\\max}]``.

# Arguments
- `polygons`: Collection of polygon coordinate vectors `Vector{Vector{Tuple{Real, Real}}}`.
- `values`: Scalar value vector across polygons of length ``S``.
- `title::String`: Map super-title. Default: `"Spatial Choropleth Map"`.
- `cmap::Symbol`: Colormap (`:viridis`, `:plasma`, `:inferno`, `:turbo`, `:cividis`, `:coolwarm`, `:RdBu`, `:Blues`, `:YlOrRd`).
- `vmin`, `vmax`: Value domain bounds (defaults to 2nd and 98th empirical percentiles).
- `center_zero::Bool`: Whether to center colormap symmetrically around 0.
- `colorbar_label::String`: Label on interactive colorbar legend.
- `fill_opacity::Real`: Polygon fill transparency (default: `0.82`).

# Returns
- `LeafletMap`: Standalone interactive visualization container.
"""
function _leaflet_choropleth_categorical(
    polygons,
    values;
    title::String = "Categorical Choropleth Map",
    cmap = :tab10,
    levels = nothing,
    colorbar_label::String = "Category",
    border_color::String = "#475569",
    border_width::Real = 1.0,
    fill_opacity::Real = 0.82,
    tooltip_prefix::String = "Unit",
    extra_props = nothing,
    au = nothing,
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    width::String = "100%",
    height::String = "650px",
    dark_mode::Bool = true
)::LeafletMap
    n_poly = length(polygons)
    @assert length(values) == n_poly "length(values) ($(length(values))) must match length(polygons) ($n_poly)"

    cat_info = _prepare_categorical_field(values, cmap; levels = levels)

    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo

    all_raw_pts = Tuple{Float64, Float64}[]
    for poly in polygons, pt in poly
        if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
            push!(all_raw_pts, (float(pt[1]), float(pt[2])))
        end
    end
    tf = build_coordinate_transformer(all_raw_pts; wkt = wkt_str, is_geo = effective_geo)

    features = Vector{Dict{String, Any}}()
    all_lats = Float64[]
    all_lngs = Float64[]

    for i in 1:n_poly
        poly = polygons[i]
        length(poly) < 3 && continue
        poly_trans = transform_polygon(tf, poly)
        length(poly_trans) < 3 && continue

        ring = [[Float64(pt[1]), Float64(pt[2])] for pt in poly_trans]
        for pt in poly_trans
            push!(all_lngs, pt[1])
            push!(all_lats, pt[2])
        end
        isempty(ring) && continue
        ring[1] != ring[end] && push!(ring, ring[1])

        raw_xs = [float(p[1]) for p in poly if length(p) >= 2 && isfinite(p[1])]
        raw_ys = [float(p[2]) for p in poly if length(p) >= 2 && isfinite(p[2])]
        orig_cx = !isempty(raw_xs) ? round(mean(raw_xs), digits = 2) : 0.0
        orig_cy = !isempty(raw_ys) ? round(mean(raw_ys), digits = 2) : 0.0

        cat_val = cat_info.cats[i]
        hex_col = isnothing(cat_val) ? "#64748b" : cat_info.level_hex[cat_val]
        val_str = isnothing(cat_val) ? "No data" : cat_val

        props = Dict{String, Any}(
            "unit_id" => i,
            "category" => cat_val,
            "value" => cat_val,
            "value_str" => val_str,
            "orig_x" => orig_cx,
            "orig_y" => orig_cy,
            "fillColor" => hex_col,
            "fillOpacity" => Float64(fill_opacity)
        )
        if !isnothing(extra_props) && haskey(extra_props, i)
            for (k, v) in pairs(extra_props[i])
                props[string(k)] = v
            end
        end

        push!(features, Dict{String, Any}(
            "type" => "Feature",
            "id" => i,
            "properties" => props,
            "geometry" => Dict{String, Any}("type" => "Polygon", "coordinates" => [ring])
        ))
    end

    geojson_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => features
    ))

    min_lat = !isempty(all_lats) ? minimum(all_lats) : -1.0
    max_lat = !isempty(all_lats) ? maximum(all_lats) : 1.0
    min_lng = !isempty(all_lngs) ? minimum(all_lngs) : -1.0
    max_lng = !isempty(all_lngs) ? maximum(all_lngs) : 1.0

    map_id = "tethys_plots_cat_" * _fnv1a_hex(string(title, "|", n_poly, "|", join(cat_info.levels, ",")))
    legend_entries = [
        Dict{String, Any}("label" => lbl, "color" => cat_info.level_hex[lbl])
        for lbl in cat_info.levels
    ]
    if cat_info.has_missing
        push!(legend_entries, Dict{String, Any}("label" => "No data", "color" => "#64748b"))
    end
    legend_entries_js = _to_json(legend_entries)
    orig_row_js = !tf.is_geo ? " + '<div class=\"tethys-plots-popup-row\"><span class=\"tethys-plots-popup-label\">Orig Centroid:</span><span class=\"tethys-plots-popup-val\">(' + props.orig_x + ', ' + props.orig_y + ')</span></div>'" : ""

    map_setup_js = """
    var isGeo = $(tf.is_geo ? "true" : "false");
    var tooltipPrefix = $(_to_json(tooltip_prefix));
    var colorbarLabel = $(_to_json(colorbar_label));
    var legendEntries = $(legend_entries_js);
    var map = L.map($(_to_json(map_id)), { attributionControl: false });

    if (isGeo) {
      L.control.scale({ imperial: false }).addTo(map);
    }

    var baseLayers = {};
    var cartoDark = L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap', maxZoom: 19
    });
    var cartoLight = L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap', maxZoom: 19
    });
    var osm = L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
      attribution: '&copy; OpenStreetMap contributors', maxZoom: 19
    });
    $(dark_mode ? "cartoDark.addTo(map);" : "cartoLight.addTo(map);")
    baseLayers["CartoDB Dark"] = cartoDark;
    baseLayers["CartoDB Positron"] = cartoLight;
    baseLayers["OpenStreetMap"] = osm;

    var geojsonData = $(geojson_collection);

    function styleFeature(feature) {
      return {
        fillColor: feature.properties.fillColor,
        weight: $(Float64(border_width)),
        opacity: 0.9,
        color: $(_to_json(border_color)),
        fillOpacity: feature.properties.fillOpacity
      };
    }

    var geojsonLayer = L.geoJSON(geojsonData, {
      style: styleFeature,
      onEachFeature: function(feature, layer) {
        layer.on({
          mouseover: function(e) {
            e.target.setStyle({ weight: $(Float64(border_width) + 1.5), color: '#38bdf8', fillOpacity: 0.95 });
            e.target.bringToFront();
          },
          mouseout: function(e) { geojsonLayer.resetStyle(e.target); }
        });
        var props = feature.properties;
        var popupContent = '<div class="tethys-plots-popup">' +
          '<div class="tethys-plots-popup-title">' + escapeHtml(tooltipPrefix) + ' #' + props.unit_id + '</div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">' + escapeHtml(colorbarLabel) + ':</span><span class="tethys-plots-popup-val">' + escapeHtml(props.value_str) + '</span></div>'$(orig_row_js) +
          '</div>';
        layer.bindPopup(popupContent);
      }
    }).addTo(map);

    var bounds = [[$(min_lat), $(min_lng)], [$(max_lat), $(max_lng)]];
    map.fitBounds(bounds, { padding: [25, 25] });
    function resetMapView() { map.fitBounds(bounds, { padding: [25, 25] }); }

    var legend = L.control({ position: 'bottomright' });
    legend.onAdd = function() {
      var div = L.DomUtil.create('div', 'tethys-plots-legend');
      var rows = '<div class="tethys-plots-legend-title">' + escapeHtml(colorbarLabel) + '</div>';
      for (var i = 0; i < legendEntries.length; i++) {
        rows += '<div class="tethys-plots-nodata-row">' +
          '<span class="tethys-plots-nodata-swatch" style="background:' + escapeHtml(legendEntries[i].color) + ';"></span>' +
          '<span>' + escapeHtml(legendEntries[i].label) + '</span></div>';
      }
      div.innerHTML = rows;
      return div;
    };
    legend.addTo(map);

    L.control.layers(baseLayers, { "Categorical Layer": geojsonLayer }, { position: 'topright' }).addTo(map);
    """

    doc = _generate_leaflet_html_document(
        title = title,
        map_id = map_id,
        map_setup_js = map_setup_js,
        dark_mode = dark_mode,
        width = width,
        height = height
    )

    return LeafletMap(
        doc, title = title, width = width, height = height,
        metadata = Dict(
            :n_units => n_poly, :categorical => true,
            :levels => cat_info.levels, :is_geo => tf.is_geo, :wkt => wkt_str
        )
    )
end

function leaflet_choropleth(
    polygons,
    values;
    title::String = "Spatial Choropleth Map",
    cmap = :viridis,
    vmin = nothing,
    vmax = nothing,
    clims = nothing,
    center_zero::Bool = false,
    scale::Symbol = :linear,
    categorical::Bool = false,
    levels = nothing,
    values_sd = nothing,
    colorbar_label::String = "Value",
    border_color::String = "#475569",
    border_width::Real = 1.0,
    fill_opacity::Real = 0.82,
    tooltip_prefix::String = "Unit",
    extra_props = nothing,
    au = nothing,
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    width::String = "100%",
    height::String = "650px",
    dark_mode::Bool = true,
    kwargs...
)::LeafletMap
    if _is_categorical_values(values, categorical)
        return _leaflet_choropleth_categorical(
            polygons, values;
            title = title,
            cmap = cmap,
            levels = levels,
            colorbar_label = colorbar_label == "Value" ? "Category" : colorbar_label,
            border_color = border_color,
            border_width = border_width,
            fill_opacity = fill_opacity,
            tooltip_prefix = tooltip_prefix,
            extra_props = extra_props,
            au = au,
            wkt = wkt,
            is_geo = is_geo,
            width = width,
            height = height,
            dark_mode = dark_mode
        )
    end

    n_poly = length(polygons)
    @assert length(values) == n_poly "length(values) ($(length(values))) must match length(polygons) ($n_poly)"

    field = _prepare_continuous_field(
        values; clims = clims, vmin = vmin, vmax = vmax,
        center_zero = center_zero, scale = scale
    )
    vals = field.raw_vals
    work_vals = field.work_vals
    mask = field.mask
    vmin_w, vmax_w = field.vmin, field.vmax
    if abs(vmax_w - vmin_w) < 1e-12
        vmax_w = vmin_w + 1.0
    end
    has_missing = any(.!mask)

    sd_info = _prepare_uncertainty_alphas(
        values_sd, n_poly; min_alpha = 0.25, max_alpha = Float64(fill_opacity)
    )

    effective_cmap = (center_zero && cmap === :viridis) ? :RdBu : cmap
    cs = _get_cscheme(effective_cmap)
    palette = _sample_cscheme_hex(cs; n = 256)

    # Extract WKT from au if provided
    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo

    # Collect all raw coordinates to configure transformer
    all_raw_pts = Tuple{Float64, Float64}[]
    for poly in polygons
        for pt in poly
            if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
                push!(all_raw_pts, (float(pt[1]), float(pt[2])))
            end
        end
    end

    tf = build_coordinate_transformer(all_raw_pts; wkt = wkt_str, is_geo = effective_geo)

    # Build GeoJSON Features as structured Julia dicts for safe JSON serialization
    features = Vector{Dict{String, Any}}()
    all_lats = Float64[]
    all_lngs = Float64[]

    for i in 1:n_poly
        poly = polygons[i]
        if length(poly) < 3
            continue
        end

        poly_trans = transform_polygon(tf, poly)
        if length(poly_trans) < 3
            continue
        end

        # Leaflet GeoJSON expects [lng, lat]
        ring = Vector{Vector{Float64}}()
        for pt in poly_trans
            push!(ring, [Float64(pt[1]), Float64(pt[2])])
            push!(all_lngs, pt[1])
            push!(all_lats, pt[2])
        end
        if isempty(ring)
            continue
        end
        if ring[1] != ring[end]
            push!(ring, ring[1])
        end

        raw_xs = [float(p[1]) for p in poly if length(p) >= 2 && isfinite(p[1])]
        raw_ys = [float(p[2]) for p in poly if length(p) >= 2 && isfinite(p[2])]
        orig_cx = !isempty(raw_xs) ? round(mean(raw_xs), digits = 2) : 0.0
        orig_cy = !isempty(raw_ys) ? round(mean(raw_ys), digits = 2) : 0.0

        val = vals[i]
        wval = work_vals[i]
        hex_col = mask[i] ? _map_val_to_hex(wval, vmin_w, vmax_w, cs; center_zero = center_zero) : "#64748b"
        val_str = _format_scalar(val)

        props = Dict{String, Any}(
            "unit_id" => i,
            "value" => isfinite(val) ? val : nothing,
            "value_str" => val_str,
            "orig_x" => orig_cx,
            "orig_y" => orig_cy,
            "fillColor" => hex_col,
            "fillOpacity" => sd_info.alphas[i]
        )
        if sd_info.has_sd
            sd_i = sd_info.sd_vals[i]
            props["sd"] = isfinite(sd_i) ? sd_i : nothing
            props["sd_str"] = _format_scalar(sd_i)
        end
        if !isnothing(extra_props) && haskey(extra_props, i)
            for (k, v) in pairs(extra_props[i])
                props[string(k)] = v
            end
        end

        push!(features, Dict{String, Any}(
            "type" => "Feature",
            "id" => i,
            "properties" => props,
            "geometry" => Dict{String, Any}(
                "type" => "Polygon",
                "coordinates" => [ring]
            )
        ))
    end

    geojson_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection",
        "features" => features
    ))

    # Bounds calculation in projected space
    min_lat = !isempty(all_lats) ? minimum(all_lats) : -1.0
    max_lat = !isempty(all_lats) ? maximum(all_lats) : 1.0
    min_lng = !isempty(all_lngs) ? minimum(all_lngs) : -1.0
    max_lng = !isempty(all_lngs) ? maximum(all_lngs) : 1.0

    gradient_css = _css_gradient_from_palette(palette)
    map_id = "tethys_plots_map_" * _fnv1a_hex(string(title, "|", n_poly, "|", vmin_w, "|", vmax_w, "|", colorbar_label, "|", scale))

    disp_vmin = scale == :log10 ? 10.0^vmin_w : vmin_w
    disp_vmid = scale == :log10 ? 10.0^((vmin_w + vmax_w) / 2.0) : (vmin_w + vmax_w) / 2.0
    disp_vmax = scale == :log10 ? 10.0^vmax_w : vmax_w
    vmin_lbl = _format_scalar(disp_vmin)
    vmid_lbl = _format_scalar(disp_vmid)
    vmax_lbl = _format_scalar(disp_vmax)
    eff_cb_label = scale == :log10 ? string(colorbar_label, " (log10 scale)") : colorbar_label

    tooltip_prefix_js = _to_json(tooltip_prefix)
    colorbar_label_js = _to_json(eff_cb_label)
    border_color_js = _to_json(border_color)
    gradient_css_js = _to_json(gradient_css)
    vmin_lbl_js = _to_json(vmin_lbl)
    vmid_lbl_js = _to_json(vmid_lbl)
    vmax_lbl_js = _to_json(vmax_lbl)
    has_missing_js = has_missing ? "true" : "false"
    has_sd_js = sd_info.has_sd ? "true" : "false"

    orig_row_js = !tf.is_geo ? " + '<div class=\"tethys-plots-popup-row\"><span class=\"tethys-plots-popup-label\">Orig Centroid:</span><span class=\"tethys-plots-popup-val\">(' + props.orig_x + ', ' + props.orig_y + ')</span></div>'" : ""
    sd_row_js = sd_info.has_sd ? " + '<div class=\"tethys-plots-popup-row\"><span class=\"tethys-plots-popup-label\">Uncertainty (SD):</span><span class=\"tethys-plots-popup-val\">' + escapeHtml(props.sd_str) + '</span></div>'" : ""

    map_setup_js = """
    var isGeo = $(tf.is_geo ? "true" : "false");
    var tooltipPrefix = $(tooltip_prefix_js);
    var colorbarLabel = $(colorbar_label_js);
    var hasMissingData = $(has_missing_js);
    var hasSdOpacity = $(has_sd_js);
    var map = L.map($(_to_json(map_id)), { attributionControl: false });

    if (isGeo) {
      L.control.scale({ imperial: false }).addTo(map);
    } else {
      var coordControl = L.control({ position: 'bottomleft' });
      coordControl.onAdd = function() {
        var div = L.DomUtil.create('div', 'tethys-plots-coord-indicator');
        div.innerHTML = 'Planar Projection (1:1)';
        return div;
      };
      coordControl.addTo(map);
      map.on('mousemove', function(e) {
        var el = document.querySelector('.tethys-plots-coord-indicator');
        if (el) {
          var origX = (e.latlng.lng - ($(tf.lon_center))) / ($(tf.scale)) + ($(tf.x_mean));
          var origY = (e.latlng.lat - ($(tf.lat_center))) / ($(tf.scale)) + ($(tf.y_mean));
          el.innerHTML = 'Planar (x: ' + origX.toFixed(2) + ', y: ' + origY.toFixed(2) + ') [1:1]';
        }
      });
    }

    // Base Tile Layers
    var baseLayers = {};
    var cartoDark = L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap',
      maxZoom: 19
    });
    var cartoLight = L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap',
      maxZoom: 19
    });
    var osm = L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
      attribution: '&copy; OpenStreetMap contributors',
      maxZoom: 19
    });
    var esriOcean = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', {
      attribution: '&copy; Esri &copy; GEBCO, NOAA',
      maxZoom: 13
    });

    $(dark_mode ? "cartoDark.addTo(map);" : "cartoLight.addTo(map);")
    baseLayers["CartoDB Dark"] = cartoDark;
    baseLayers["CartoDB Positron"] = cartoLight;
    baseLayers["OpenStreetMap"] = osm;
    baseLayers["Esri Ocean"] = esriOcean;

    var geojsonData = $(geojson_collection);

    function styleFeature(feature) {
      return {
        fillColor: feature.properties.fillColor,
        weight: $(Float64(border_width)),
        opacity: 0.9,
        color: $(border_color_js),
        fillOpacity: feature.properties.fillOpacity
      };
    }

    function highlightFeature(e) {
      var layer = e.target;
      layer.setStyle({
        weight: $(Float64(border_width) + 1.5),
        color: '#38bdf8',
        fillOpacity: 0.95
      });
      layer.bringToFront();
    }

    function resetHighlight(e) {
      geojsonLayer.resetStyle(e.target);
    }

    var geojsonLayer = L.geoJSON(geojsonData, {
      style: styleFeature,
      onEachFeature: function(feature, layer) {
        layer.on({
          mouseover: highlightFeature,
          mouseout: resetHighlight
        });
        var props = feature.properties;
        var popupContent = '<div class="tethys-plots-popup">' +
          '<div class="tethys-plots-popup-title">' + escapeHtml(tooltipPrefix) + ' #' + props.unit_id + '</div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">' + escapeHtml(colorbarLabel) + ':</span><span class="tethys-plots-popup-val">' + escapeHtml(props.value_str) + '</span></div>'$(sd_row_js)$(orig_row_js) +
          '</div>';
        layer.bindPopup(popupContent);
      }
    }).addTo(map);

    // Fit map bounds
    var bounds = [[$(min_lat), $(min_lng)], [$(max_lat), $(max_lng)]];
    map.fitBounds(bounds, { padding: [25, 25] });

    function resetMapView() {
      map.fitBounds(bounds, { padding: [25, 25] });
    }

    // Legend Control
    var legend = L.control({ position: 'bottomright' });
    legend.onAdd = function(map) {
      var div = L.DomUtil.create('div', 'tethys-plots-legend');
      var noDataHtml = hasMissingData
        ? '<div class="tethys-plots-nodata-row"><span class="tethys-plots-nodata-swatch"></span><span>No data</span></div>'
        : '';
      var sdNoteHtml = hasSdOpacity
        ? '<div class="tethys-plots-nodata-row"><span>Opacity inversely reflects uncertainty (SD)</span></div>'
        : '';
      div.innerHTML = '<div class="tethys-plots-legend-title">' + escapeHtml(colorbarLabel) + '</div>' +
        '<div class="tethys-plots-colorbar" style="background: ' + $(gradient_css_js) + ';"></div>' +
        '<div class="tethys-plots-colorbar-labels">' +
        '<span>' + escapeHtml($(vmin_lbl_js)) + '</span>' +
        '<span>' + escapeHtml($(vmid_lbl_js)) + '</span>' +
        '<span>' + escapeHtml($(vmax_lbl_js)) + '</span>' +
        '</div>' + noDataHtml + sdNoteHtml;
      return div;
    };
    legend.addTo(map);

    L.control.layers(baseLayers, { "Choropleth Layer": geojsonLayer }, { position: 'topright' }).addTo(map);
    """

    doc = _generate_leaflet_html_document(
        title = title,
        map_id = map_id,
        map_setup_js = map_setup_js,
        dark_mode = dark_mode,
        width = width,
        height = height
    )

    return LeafletMap(doc, title=title, width=width, height=height,
                      metadata=Dict(:n_units=>n_poly, :vmin=>disp_vmin, :vmax=>disp_vmax,
                                    :scale=>scale, :has_sd=>sd_info.has_sd,
                                    :is_geo=>tf.is_geo, :wkt=>wkt_str))
end

# Multi-dispatch alias for standard choropleth



function leaflet_spatial_graph(au::NamedTuple, g; kwargs...)
    polys = extract_polygons(au)
    cents = extract_centroids(au)
    return leaflet_spatial_graph(cents, g; polygons = polys, kwargs...)
end

"""
    leaflet_spatial_graph(centroids, g;
                          polygons=nothing, hull_coords=nothing, pts=nothing,
                          au=nothing, wkt=nothing, is_geo=nothing,
                          title="Spatial Partitioning & Graph",
                          node_size=4.5, node_color="#38bdf8",
                          edge_color="#f43f5e", edge_width=1.8,
                          dark_mode=true, width="100%", height="650px", kwargs...)

Generates an interactive Leaflet visualization of the spatial partitioning network,
displaying polygon areal units, graph adjacency edges, centroid nodes, boundary hull,
and raw observation points with toggleable layer controls.
"""
function leaflet_spatial_graph(
    centroids,
    g;
    polygons = nothing,
    hull_coords = nothing,
    pts = nothing,
    au = nothing,
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    title::String = "Spatial Partitioning & Graph",
    node_size::Real = 4.5,
    node_color::String = "#38bdf8",
    edge_color::String = "#f43f5e",
    edge_width::Real = 1.8,
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "650px",
    kwargs...
)::LeafletMap
    S = length(centroids)
    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo

    # Collect all points to configure transformer
    all_raw_pts = Tuple{Float64, Float64}[]
    for c in centroids
        if length(c) >= 2 && !isnan(c[1]) && !isnan(c[2])
            push!(all_raw_pts, (float(c[1]), float(c[2])))
        end
    end
    if !isnothing(polygons)
        for poly in polygons, pt in poly
            if length(pt) >= 2 && !isnan(pt[1]) && !isnan(pt[2])
                push!(all_raw_pts, (float(pt[1]), float(pt[2])))
            end
        end
    end
    if !isnothing(pts)
        for pt in pts
            if length(pt) >= 2 && !isnan(pt[1]) && !isnan(pt[2])
                push!(all_raw_pts, (float(pt[1]), float(pt[2])))
            end
        end
    end

    tf = build_coordinate_transformer(all_raw_pts; wkt = wkt_str, is_geo = effective_geo)

    all_lats = Float64[]
    all_lngs = Float64[]

    # 1. Centroid Nodes GeoJSON
    edges_list, degs_list = extract_graph_edges_and_degrees(g, S)
    nodes_features = Vector{Dict{String, Any}}()
    for i in 1:S
        c = centroids[i]
        orig_x, orig_y = round(float(c[1]), digits = 2), round(float(c[2]), digits = 2)
        c_trans = transform_point(tf, c)
        push!(all_lngs, c_trans[1])
        push!(all_lats, c_trans[2])
        deg_i = i <= length(degs_list) ? degs_list[i] : 0
        push!(nodes_features, Dict{String, Any}(
            "type" => "Feature",
            "id" => i,
            "properties" => Dict{String, Any}(
                "unit_id" => i, "degree" => deg_i, "orig_x" => orig_x, "orig_y" => orig_y
            ),
            "geometry" => Dict{String, Any}(
                "type" => "Point", "coordinates" => [Float64(c_trans[1]), Float64(c_trans[2])]
            )
        ))
    end
    nodes_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => nodes_features
    ))

    # 2. Graph Edges GeoJSON
    edges_features = Vector{Dict{String, Any}}()
    for (u, v) in edges_list
        if u <= S && v <= S
            c1_trans = transform_point(tf, centroids[u])
            c2_trans = transform_point(tf, centroids[v])
            push!(edges_features, Dict{String, Any}(
                "type" => "Feature",
                "properties" => Dict{String, Any}("src" => u, "dst" => v),
                "geometry" => Dict{String, Any}(
                    "type" => "LineString",
                    "coordinates" => [
                        [Float64(c1_trans[1]), Float64(c1_trans[2])],
                        [Float64(c2_trans[1]), Float64(c2_trans[2])]
                    ]
                )
            ))
        end
    end
    edges_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => edges_features
    ))

    # 3. Polygons GeoJSON
    polys_features = Vector{Dict{String, Any}}()
    if !isnothing(polygons)
        for (i, p) in enumerate(polygons)
            if length(p) > 2
                p_trans = transform_polygon(tf, p)
                if length(p_trans) > 2
                    ring = [[Float64(pt[1]), Float64(pt[2])] for pt in p_trans]
                    if ring[1] != ring[end]
                        push!(ring, ring[1])
                    end
                    push!(polys_features, Dict{String, Any}(
                        "type" => "Feature",
                        "id" => i,
                        "properties" => Dict{String, Any}("unit_id" => i),
                        "geometry" => Dict{String, Any}(
                            "type" => "Polygon", "coordinates" => [ring]
                        )
                    ))
                end
            end
        end
    end
    polys_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => polys_features
    ))

    # 4. Hull GeoJSON
    hull_json = ""
    if !isnothing(hull_coords) && length(hull_coords) > 2
        h_trans = transform_polygon(tf, hull_coords)
        if length(h_trans) > 2
            h_ring = [[Float64(pt[1]), Float64(pt[2])] for pt in h_trans]
            if h_ring[1] != h_ring[end]
                push!(h_ring, h_ring[1])
            end
            hull_json = _to_json(Dict{String, Any}(
                "type" => "Feature",
                "geometry" => Dict{String, Any}(
                    "type" => "Polygon", "coordinates" => [h_ring]
                )
            ))
        end
    end

    # 5. Raw Points GeoJSON
    pts_features = Vector{Dict{String, Any}}()
    if !isnothing(pts)
        for (i, pt) in enumerate(pts)
            if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
                pt_trans = transform_point(tf, pt)
                push!(pts_features, Dict{String, Any}(
                    "type" => "Feature",
                    "properties" => Dict{String, Any}("pt_id" => i),
                    "geometry" => Dict{String, Any}(
                        "type" => "Point",
                        "coordinates" => [Float64(pt_trans[1]), Float64(pt_trans[2])]
                    )
                ))
            end
        end
    end
    pts_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => pts_features
    ))

    # Map Bounds
    min_lat = !isempty(all_lats) ? minimum(all_lats) : -1.0
    max_lat = !isempty(all_lats) ? maximum(all_lats) : 1.0
    min_lng = !isempty(all_lngs) ? minimum(all_lngs) : -1.0
    max_lng = !isempty(all_lngs) ? maximum(all_lngs) : 1.0

    map_id = "tethys_plots_graph_" * _fnv1a_hex(string(title, "|", S, "|", length(edges_features)))

    hull_js_block = if !isempty(hull_json)
        """
        var hullData = $(hull_json);
        var hullLayer = L.geoJSON(hullData, {
          style: {
            fillColor: 'transparent',
            color: '#fbbf24',
            weight: 2.2,
            dashArray: '5, 5'
          }
        }).addTo(map);
        overlayLayers["Boundary Hull"] = hullLayer;
        """
    else
        ""
    end

    base_layer_add = dark_mode ? "cartoDark.addTo(map);" : "cartoLight.addTo(map);"
    orig_node_row_js = !tf.is_geo ? " + '<div class=\"tethys-plots-popup-row\"><span class=\"tethys-plots-popup-label\">Orig Coords:</span><span class=\"tethys-plots-popup-val\">(' + p.orig_x + ', ' + p.orig_y + ')</span></div>'" : ""

    map_setup_js = """
    var isGeo = $(tf.is_geo ? "true" : "false");
    var map = L.map($(_to_json(map_id)), { attributionControl: false });

    if (isGeo) {
      L.control.scale({ imperial: false }).addTo(map);
    } else {
      var coordControl = L.control({ position: 'bottomleft' });
      coordControl.onAdd = function() {
        var div = L.DomUtil.create('div', 'tethys-plots-coord-indicator');
        div.innerHTML = 'Planar Projection (1:1)';
        return div;
      };
      coordControl.addTo(map);
      map.on('mousemove', function(e) {
        var el = document.querySelector('.tethys-plots-coord-indicator');
        if (el) {
          var origX = (e.latlng.lng - ($(tf.lon_center))) / ($(tf.scale)) + ($(tf.x_mean));
          var origY = (e.latlng.lat - ($(tf.lat_center))) / ($(tf.scale)) + ($(tf.y_mean));
          el.innerHTML = 'Planar (x: ' + origX.toFixed(2) + ', y: ' + origY.toFixed(2) + ') [1:1]';
        }
      });
    }

    var baseLayers = {};
    var cartoDark = L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap',
      maxZoom: 19
    });
    var cartoLight = L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap',
      maxZoom: 19
    });
    var osm = L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', { maxZoom: 19 });
    var esriOcean = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', { maxZoom: 13 });

    $(base_layer_add)
    baseLayers["CartoDB Dark"] = cartoDark;
    baseLayers["CartoDB Positron"] = cartoLight;
    baseLayers["OpenStreetMap"] = osm;
    baseLayers["Esri Ocean"] = esriOcean;

    var overlayLayers = {};

    // 1. Polygons
    var polysData = $(polys_collection);
    if (polysData.features.length > 0) {
      var polyLayer = L.geoJSON(polysData, {
        style: {
          fillColor: '#334155',
          fillOpacity: 0.15,
          color: '#64748b',
          weight: 1.0
        },
        onEachFeature: function(feature, layer) {
          layer.bindPopup('<div class="tethys-plots-popup"><div class="tethys-plots-popup-title">Areal Unit #' + feature.properties.unit_id + '</div></div>');
        }
      }).addTo(map);
      overlayLayers["Tessellation Polygons"] = polyLayer;
    }

    // 2. Hull
    $(hull_js_block)

    // 3. Graph Edges
    var edgesData = $(edges_collection);
    if (edgesData.features.length > 0) {
      var edgeLayer = L.geoJSON(edgesData, {
        style: {
          color: $(_to_json(edge_color)),
          weight: $(Float64(edge_width)),
          opacity: 0.75
        }
      }).addTo(map);
      overlayLayers["Adjacency Edges"] = edgeLayer;
    }

    // 4. Centroid Nodes
    var nodesData = $(nodes_collection);
    var nodeLayer = L.geoJSON(nodesData, {
      pointToLayer: function(feature, latlng) {
        return L.circleMarker(latlng, {
          radius: $(Float64(node_size)),
          fillColor: $(_to_json(node_color)),
          color: '#ffffff',
          weight: 1.2,
          opacity: 1.0,
          fillOpacity: 0.95
        });
      },
      onEachFeature: function(feature, layer) {
        var p = feature.properties;
        layer.bindPopup('<div class="tethys-plots-popup"><div class="tethys-plots-popup-title">Centroid Unit #' + p.unit_id + '</div><div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">Degree (Neighbors):</span><span class="tethys-plots-popup-val">' + p.degree + '</span></div>'$(orig_node_row_js) + '</div>');
      }
    }).addTo(map);
    overlayLayers["Centroids"] = nodeLayer;

    // 5. Raw Points
    var ptsData = $(pts_collection);
    if (ptsData.features.length > 0) {
      var ptLayer = L.geoJSON(ptsData, {
        pointToLayer: function(feature, latlng) {
          return L.circleMarker(latlng, {
            radius: 2.0,
            fillColor: '#94a3b8',
            color: 'transparent',
            fillOpacity: 0.4
          });
        }
      });
      overlayLayers["Raw Points"] = ptLayer;
    }

    var bounds = [[$(min_lat), $(min_lng)], [$(max_lat), $(max_lng)]];
    map.fitBounds(bounds, { padding: [25, 25] });

    function resetMapView() {
      map.fitBounds(bounds, { padding: [25, 25] });
    }

    L.control.layers(baseLayers, overlayLayers, { position: 'topright', collapsed: false }).addTo(map);
    """

    doc = _generate_leaflet_html_document(
        title = title,
        map_id = map_id,
        map_setup_js = map_setup_js,
        dark_mode = dark_mode,
        width = width,
        height = height
    )

    return LeafletMap(doc, title=title, width=width, height=height,
                      metadata=Dict(:n_centroids=>S, :is_geo=>tf.is_geo, :wkt=>wkt_str))
end

function leaflet_spatial_graph(; au=nothing, pts=nothing, title="Spatial Partitioning", kwargs...)
    if isnothing(au)
        error("leaflet_spatial_graph requires either (centroids, g) or `au=(...)`.")
    end
    polygons = hasproperty(au, :polygons) ? au.polygons : (haskey(au, :polygons) ? au[:polygons] : nothing)
    centroids = hasproperty(au, :centroids) ? au.centroids : (haskey(au, :centroids) ? au[:centroids] : nothing)
    g = hasproperty(au, :graph) ? au.graph : (haskey(au, :graph) ? au[:graph] : nothing)
    hull = hasproperty(au, :hull_coords) ? au.hull_coords : (haskey(au, :hull_coords) ? au[:hull_coords] : nothing)
    return leaflet_spatial_graph(centroids, g; polygons=polygons, hull_coords=hull, pts=pts, title=title, kwargs...)
end

leaflet_spatial_graph(au::Union{NamedTuple, AbstractDict}; kwargs...) = leaflet_spatial_graph(; au=au, kwargs...)


# =============================================================================
# Section 5: Spatial Field Maps (HSI, Diffusion, Residence Time, Velocity)
# =============================================================================

"""
    leaflet_hsi_map(hsi, au; title="Habitat Suitability Index (HSI)",
                    cmap=:viridis, show_centroids=false, show_hull=true,
                    colorbar_label="HSI", kwargs...)

Renders an interactive Leaflet choropleth map of the Habitat Suitability Index (HSI)
over the tessellated spatial domain.
"""
function leaflet_hsi_map(
    hsi::AbstractVector{<:Real},
    au::NamedTuple;
    title::String = "Habitat Suitability Index (HSI)",
    cmap = :viridis,
    show_centroids::Bool = false,
    show_hull::Bool = true,
    colorbar_label::String = "HSI",
    kwargs...
)::LeafletMap
    polys = hasproperty(au, :polygons) ? au.polygons : au[:polygons]
    return leaflet_choropleth(
        polys, hsi;
        title = title,
        cmap = cmap,
        colorbar_label = colorbar_label,
        tooltip_prefix = "Habitat Unit",
        kwargs...
    )
end

"""
    leaflet_diffusion_map(diffusion, au; title="Spatial Diffusion Field (D)",
                          cmap=:plasma, colorbar_label="Diffusion (D)", kwargs...)

Renders an interactive Leaflet choropleth map representing the spatial distribution
of dispersal or diffusion rates ``D`` across spatial units.
"""
function leaflet_diffusion_map(
    diffusion::Union{Real, AbstractVector{<:Real}},
    au::NamedTuple;
    title::String = "Spatial Diffusion Field (D)",
    cmap = :plasma,
    colorbar_label::String = "Diffusion (D)",
    kwargs...
)::LeafletMap
    polys = hasproperty(au, :polygons) ? au.polygons : au[:polygons]
    S = length(polys)
    diff_vec = diffusion isa Real ? fill(Float64(diffusion), S) : Float64.(diffusion)
    return leaflet_choropleth(
        polys, diff_vec;
        title = title,
        cmap = cmap,
        colorbar_label = colorbar_label,
        tooltip_prefix = "Spatial Unit",
        kwargs...
    )
end

"""
    leaflet_residence_time_map(Gamma, au; title="Stationary Residence Distribution (π)",
                               cmap=:inferno, colorbar_label="Stationary π", kwargs...)

Computes and maps the stationary distribution ``\\pi`` satisfying ``\\pi \\Gamma = \\pi``,
reflecting long-term spatial occupancy and residence probabilities under the fitted movement kernel.
"""
function leaflet_residence_time_map(
    Gamma::AbstractMatrix{<:Real},
    au::NamedTuple;
    title::String = "Stationary Residence Distribution (π)",
    cmap = :inferno,
    colorbar_label::String = "Stationary π",
    kwargs...
)::LeafletMap
    pi_vec = _stationary_distribution(Gamma)

    polys = hasproperty(au, :polygons) ? au.polygons : au[:polygons]
    return leaflet_choropleth(
        polys, pi_vec;
        title = title,
        cmap = cmap,
        colorbar_label = colorbar_label,
        tooltip_prefix = "Residence Unit",
        kwargs...
    )
end

"""
    leaflet_advection_arrows(au; hsi=nothing, velocity=1.0, Gamma=nothing,
                            relationship=:exponential, arrow_scale=1.0,
                            arrow_color="#f8fafc", background=:hsi, cmap=:viridis,
                            title="Advection Drift & Velocity Field",
                            min_speed_quantile=0.05, dark_mode=true,
                            width="100%", height="650px", kwargs...)

Generates an interactive Leaflet vector field visualization displaying directional
advection arrows with speed magnitudes, direction angles, and background choropleth.

# Mathematical Formulation
Vectors ``\\mathbf{v}_i = (v_x, v_y)_i`` at unit centroids ``\\mathbf{x}_i`` are computed
from the habitat suitability gradient or the net transition flux:
```math
\\mathbf{v}_i = v \\sum_{j \\in \\mathcal{N}(i)} w_{ij} f(\\text{HSI}_j - \\text{HSI}_i) \\frac{\\mathbf{x}_j - \\mathbf{x}_i}{\\|\\mathbf{x}_j - \\mathbf{x}_i\\|}
```
"""
function leaflet_advection_arrows(
    au::NamedTuple;
    hsi::Union{Nothing, AbstractVector{<:Real}} = nothing,
    velocity::Real = 1.0,
    Gamma::Union{Nothing, AbstractMatrix{<:Real}} = nothing,
    relationship::Symbol = :exponential,
    arrow_scale::Real = 1.0,
    arrow_color::String = "#f8fafc",
    background::Symbol = :hsi,
    cmap = :viridis,
    title::String = "Advection Drift & Velocity Field",
    min_speed_quantile::Real = 0.05,
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "650px",
    kwargs...
)::LeafletMap
    S = length(au.centroids)
    vx = zeros(Float64, S)
    vy = zeros(Float64, S)

    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo
    tf = build_coordinate_transformer(au.centroids; wkt = wkt_str, is_geo = effective_geo)

    mode_label = "Advective Drift"
    if !isnothing(hsi) && hasproperty(au, :W) && !isnothing(au.W)
        mode_label = "Habitat Gradient-Ascent Drift"
        W = au.W
        rows = rowvals(W)
        vals = nonzeros(W)
        hsi_vec = Float64.(hsi)

        for i in 1:S
            ci = au.centroids[i]
            for j_idx in nzrange(W, i)
                j = rows[j_idx]
                i == j && continue
                cj = au.centroids[j]
                dh = hsi_vec[j] - hsi_vec[i]
                if dh > 0.0
                    dx = cj[1] - ci[1]
                    dy = cj[2] - ci[2]
                    dist = sqrt(dx^2 + dy^2) + 1e-9
                    weight = if relationship == :exponential
                        vals[j_idx] * exp(dh)
                    elseif relationship == :logistic
                        vals[j_idx] / (1.0 + exp(-4.0 * dh))
                    else
                        vals[j_idx] * dh
                    end
                    vx[i] += weight * (dx / dist)
                    vy[i] += weight * (dy / dist)
                end
            end
        end
        vx .*= Float64(velocity)
        vy .*= Float64(velocity)
    elseif !isnothing(Gamma)
        mode_label = "Markov Expected Displacement"
        for i in 1:S
            ci = au.centroids[i]
            for j in 1:S
                i == j && continue
                cj = au.centroids[j]
                p_ij = Gamma[i, j]
                vx[i] += p_ij * (cj[1] - ci[1])
                vy[i] += p_ij * (cj[2] - ci[2])
            end
        end
    end

    speeds = sqrt.(vx.^2 .+ vy.^2)
    finite_speeds = filter(isfinite, speeds)
    max_sp = !isempty(finite_speeds) ? maximum(finite_speeds) : 0.0

    if min_speed_quantile < 0.0 || min_speed_quantile > 1.0
        throw(ArgumentError("min_speed_quantile must reside within [0.0, 1.0], got $(min_speed_quantile)"))
    end
    q_val = min(Float64(min_speed_quantile), 0.5)
    speed_cutoff = max_sp > 1e-12 ? quantile(finite_speeds, q_val) : 0.0

    # Determine average nearest centroid spacing
    dists = Float64[]
    for i in 1:min(S, 25)
        ci = au.centroids[i]
        nn_d = minimum([sqrt((cj[1]-ci[1])^2 + (cj[2]-ci[2])^2) for (j, cj) in enumerate(au.centroids) if j != i])
        push!(dists, nn_d)
    end
    avg_spacing = !isempty(dists) ? mean(dists) : 1.0
    scale_fac = max_sp > 1e-12 ? (avg_spacing * 0.7 * arrow_scale) / max_sp : 1.0

    # Build Vectors GeoJSON in transformed coordinates
    arrows_features = Vector{Dict{String, Any}}()
    heads_features = Vector{Dict{String, Any}}()
    bases_features = Vector{Dict{String, Any}}()

    for i in 1:S
        sp = speeds[i]
        if isfinite(sp) && sp >= speed_cutoff && max_sp > 1e-12
            c0_trans = transform_point(tf, au.centroids[i])
            dx_trans = vx[i] * scale_fac * tf.scale
            dy_trans = vy[i] * scale_fac * tf.scale
            x1, y1 = c0_trans[1] + dx_trans, c0_trans[2] + dy_trans
            ang_deg = rad2deg(atan(vy[i], vx[i]))
            rot_deg = 90.0 - ang_deg
            sp_str = _format_scalar(sp)
            ang_rounded = round(ang_deg, digits = 1)

            push!(arrows_features, Dict{String, Any}(
                "type" => "Feature",
                "properties" => Dict{String, Any}(
                    "unit_id" => i,
                    "speed" => sp,
                    "speed_str" => sp_str,
                    "angle_deg" => ang_rounded
                ),
                "geometry" => Dict{String, Any}(
                    "type" => "LineString",
                    "coordinates" => [
                        [Float64(c0_trans[1]), Float64(c0_trans[2])],
                        [Float64(x1), Float64(y1)]
                    ]
                )
            ))

            push!(heads_features, Dict{String, Any}(
                "type" => "Feature",
                "properties" => Dict{String, Any}(
                    "unit_id" => i,
                    "speed" => sp,
                    "speed_str" => sp_str,
                    "angle_deg" => ang_rounded,
                    "rot_deg" => rot_deg
                ),
                "geometry" => Dict{String, Any}(
                    "type" => "Point",
                    "coordinates" => [Float64(x1), Float64(y1)]
                )
            ))

            push!(bases_features, Dict{String, Any}(
                "type" => "Feature",
                "properties" => Dict{String, Any}("unit_id" => i),
                "geometry" => Dict{String, Any}(
                    "type" => "Point",
                    "coordinates" => [Float64(c0_trans[1]), Float64(c0_trans[2])]
                )
            ))
        end
    end
    arrows_collection = _to_json(Dict{String, Any}("type" => "FeatureCollection", "features" => arrows_features))
    heads_collection = _to_json(Dict{String, Any}("type" => "FeatureCollection", "features" => heads_features))
    bases_collection = _to_json(Dict{String, Any}("type" => "FeatureCollection", "features" => bases_features))

    # Background Base Map (HSI or Polygons)
    base_map = if background == :hsi && !isnothing(hsi) && hasproperty(au, :polygons)
        leaflet_hsi_map(hsi, au; title=title, cmap=cmap, wkt=wkt_str, is_geo=is_geo, dark_mode=dark_mode, width=width, height=height)
    elseif hasproperty(au, :polygons)
        polys = au.polygons
        leaflet_choropleth(polys, fill(0.5, length(polys)); au=au, title=title, wkt=wkt_str, is_geo=is_geo, dark_mode=dark_mode, width=width, height=height)
    else
        leaflet_spatial_graph(au.centroids, nothing; au=au, title=title, wkt=wkt_str, is_geo=is_geo, dark_mode=dark_mode, width=width, height=height)
    end

    arrow_color_js = _to_json(arrow_color)
    mode_label_js = _to_json(mode_label)

    # Inject vector arrows layer into HTML
    arrow_inject_js = """
    // Advection Vectors Layer (Shafts + Single SVG Arrowheads + Base Nodes)
    var arrowsData = $(arrows_collection);
    var headsData = $(heads_collection);
    var basesData = $(bases_collection);
    var arrowColor = $(arrow_color_js);
    var driftModeLabel = $(mode_label_js);

    var arrowLayer = L.geoJSON(arrowsData, {
      style: {
        color: arrowColor,
        weight: 2.2,
        opacity: 0.95
      },
      onEachFeature: function(feature, layer) {
        var p = feature.properties;
        layer.bindPopup('<div class="tethys-plots-popup">' +
          '<div class="tethys-plots-popup-title">' + escapeHtml(driftModeLabel) + ' (Unit #' + p.unit_id + ')</div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">Drift Speed:</span><span class="tethys-plots-popup-val">' + escapeHtml(p.speed_str) + '</span></div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">Heading:</span><span class="tethys-plots-popup-val">' + p.angle_deg + '&deg;</span></div>' +
          '</div>');
      }
    }).addTo(map);

    var headIconLayer = L.geoJSON(headsData, {
      pointToLayer: function(feature, latlng) {
        var p = feature.properties;
        var iconHtml = '<div class="tethys-plots-arrow-head" style="transform: rotate(' + p.rot_deg + 'deg); width: 14px; height: 14px; display: flex; align-items: center; justify-content: center; pointer-events: auto;">' +
          '<svg width="13" height="13" viewBox="0 0 13 13" style="overflow: visible;">' +
          '<polygon points="6.5,0 12,12 6.5,9 1,12" fill="' + escapeHtml(arrowColor) + '" stroke="#0f172a" stroke-width="0.75" stroke-linejoin="round"/>' +
          '</svg>' +
          '</div>';
        var arrowIcon = L.divIcon({
          className: 'tethys-plots-arrow-icon-container',
          html: iconHtml,
          iconSize: [14, 14],
          iconAnchor: [7, 7]
        });
        return L.marker(latlng, { icon: arrowIcon, interactive: true });
      },
      onEachFeature: function(feature, layer) {
        var p = feature.properties;
        layer.bindPopup('<div class="tethys-plots-popup">' +
          '<div class="tethys-plots-popup-title">' + escapeHtml(driftModeLabel) + ' (Unit #' + p.unit_id + ')</div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">Drift Speed:</span><span class="tethys-plots-popup-val">' + escapeHtml(p.speed_str) + '</span></div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">Heading:</span><span class="tethys-plots-popup-val">' + p.angle_deg + '&deg;</span></div>' +
          '</div>');
      }
    }).addTo(map);

    var baseLayer = L.geoJSON(basesData, {
      pointToLayer: function(feature, latlng) {
        return L.circleMarker(latlng, {
          radius: 2.2,
          fillColor: arrowColor,
          color: '#0f172a',
          weight: 0.8,
          fillOpacity: 1.0
        });
      }
    }).addTo(map);

    if (typeof overlayLayers !== 'undefined') {
      var vectorGroup = L.featureGroup([arrowLayer, headIconLayer, baseLayer]);
      overlayLayers["Advection Vectors"] = vectorGroup;
    }
    """

    html_modified = replace(base_map.html, "</script>\n</body>" => arrow_inject_js * "\n</script>\n</body>")
    return LeafletMap(html_modified, title=title, width=width, height=height,
                      metadata=Dict(:n_arrows=>length(arrows_features), :max_speed=>max_sp, :is_geo=>base_map.metadata[:is_geo], :wkt=>wkt_str))
end



# =============================================================================
# Section 7: Spatiotemporal Time-Slider & Animation Visualizations
# =============================================================================

"""
    leaflet_spacetime_map(unique_t, st_slice_data, au;
                          title="Spatiotemporal Field Evolution",
                          cmap=:viridis, colorbar_label="Fitted Mean",
                          wkt=nothing, is_geo=nothing,
                          dark_mode=true, width="100%", height="650px", kwargs...)

Renders an interactive spatiotemporal map featuring an interactive timeline slider
and play/pause animation control, allowing the user to scrub across time slices
and observe the dynamic spatial evolution of predictions or risk fields.
"""
function leaflet_spacetime_map(
    unique_t::AbstractVector,
    st_slice_data::Dict,
    au::NamedTuple;
    title::String = "Spatiotemporal Field Evolution",
    cmap = :viridis,
    colorbar_label::String = "Fitted Mean",
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "650px",
    kwargs...
)::LeafletMap
    polys = hasproperty(au, :polygons) ? au.polygons : au[:polygons]
    n_poly = length(polys)
    cs = _get_cscheme(cmap)
    palette = _sample_cscheme_hex(cs; n = 256)
    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo

    # Collect all polygon coordinates for transformer
    all_raw_pts = Tuple{Float64, Float64}[]
    for p in polys, pt in p
        if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
            push!(all_raw_pts, (float(pt[1]), float(pt[2])))
        end
    end

    tf = build_coordinate_transformer(all_raw_pts; wkt = wkt_str, is_geo = effective_geo)

    # Compute global min and max across all time slices
    all_vals = Float64[]
    has_missing = false
    for (_, v) in pairs(st_slice_data)
        for val in v
            if isfinite(val)
                push!(all_vals, float(val))
            else
                has_missing = true
            end
        end
    end
    vmin = !isempty(all_vals) ? (length(all_vals) > 1 ? quantile(all_vals, 0.02) : minimum(all_vals)) : 0.0
    vmax = !isempty(all_vals) ? (length(all_vals) > 1 ? quantile(all_vals, 0.98) : maximum(all_vals)) : 1.0
    abs(vmax - vmin) < 1e-12 && (vmax = vmin + 1.0)

    # Convert polygons to transformed GeoJSON
    features = Vector{Dict{String, Any}}()
    all_lats, all_lngs = Float64[], Float64[]
    for i in 1:n_poly
        p = polys[i]
        if length(p) > 2
            p_trans = transform_polygon(tf, p)
            if length(p_trans) > 2
                ring = [[Float64(pt[1]), Float64(pt[2])] for pt in p_trans]
                for pt in p_trans
                    push!(all_lngs, pt[1])
                    push!(all_lats, pt[2])
                end
                if !isempty(ring)
                    if ring[1] != ring[end]
                        push!(ring, ring[1])
                    end
                    push!(features, Dict{String, Any}(
                        "type" => "Feature",
                        "id" => i,
                        "properties" => Dict{String, Any}("unit_id" => i),
                        "geometry" => Dict{String, Any}(
                            "type" => "Polygon", "coordinates" => [ring]
                        )
                    ))
                end
            end
        end
    end
    geojson_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => features
    ))

    # Encode time slices matrix as safe JSON (non-finite values -> null)
    time_keys_str = [string(t) for t in unique_t]
    slice_dict = Dict{String, Any}()
    for t_val in unique_t
        v_vec = get(st_slice_data, t_val, zeros(Float64, n_poly))
        color_arr = [_map_val_to_hex(v_vec[k], vmin, vmax, cs) for k in 1:n_poly]
        val_arr = [isfinite(v) ? Float64(v) : nothing for v in v_vec]
        val_str_arr = [_format_scalar(v) for v in v_vec]
        slice_dict[string(t_val)] = Dict{String, Any}(
            "vals" => val_arr,
            "val_strs" => val_str_arr,
            "colors" => color_arr
        )
    end
    time_series_json = _to_json(slice_dict)
    time_steps_json = _to_json(time_keys_str)

    min_lat = !isempty(all_lats) ? minimum(all_lats) : -1.0
    max_lat = !isempty(all_lats) ? maximum(all_lats) : 1.0
    min_lng = !isempty(all_lngs) ? minimum(all_lngs) : -1.0
    max_lng = !isempty(all_lngs) ? maximum(all_lngs) : 1.0

    gradient_css = _css_gradient_from_palette(palette)
    map_id = "tethys_plots_spacetime_" * _fnv1a_hex(string(title, "|", n_poly, "|", length(unique_t)))

    extra_css = """
    .tethys-plots-timeline-panel {
      display: flex;
      align-items: center;
      gap: 16px;
      padding: 14px 20px;
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      border-radius: 12px;
      box-shadow: 0 4px 20px rgba(0,0,0,0.15);
    }
    .tethys-plots-slider {
      flex: 1;
      accent-color: var(--accent);
      cursor: pointer;
    }
    .tethys-plots-time-display {
      font-family: var(--font-mono);
      font-weight: 600;
      font-size: 1.05rem;
      min-width: 90px;
      color: var(--accent);
    }
    """

    first_t_str = _escape_html(string(unique_t[1]))
    n_t_steps = length(unique_t) - 1

    extra_html = """
    <div class="tethys-plots-timeline-panel">
      <button id="playBtn" class="tethys-plots-btn" onclick="togglePlay()">&#x25B6; Play</button>
      <span id="timeDisplay" class="tethys-plots-time-display">T = $(first_t_str)</span>
      <input type="range" id="timeSlider" class="tethys-plots-slider" min="0" max="$(n_t_steps)" value="0" step="1" oninput="onTimeChange(this.value)">
    </div>
    """

    vmin_str = _format_scalar(vmin)
    vmid_str = _format_scalar((vmin + vmax) / 2.0)
    vmax_str = _format_scalar(vmax)

    map_setup_js = """
    var isGeo = $(tf.is_geo ? "true" : "false");
    var colorbarLabel = $(_to_json(colorbar_label));
    var hasMissingData = $(has_missing ? "true" : "false");
    var map = L.map($(_to_json(map_id)), { attributionControl: false });

    if (isGeo) {
      L.control.scale({ imperial: false }).addTo(map);
    } else {
      var coordControl = L.control({ position: 'bottomleft' });
      coordControl.onAdd = function() {
        var div = L.DomUtil.create('div', 'tethys-plots-coord-indicator');
        div.innerHTML = 'Planar Projection (1:1)';
        return div;
      };
      coordControl.addTo(map);
      map.on('mousemove', function(e) {
        var el = document.querySelector('.tethys-plots-coord-indicator');
        if (el) {
          var origX = (e.latlng.lng - ($(tf.lon_center))) / ($(tf.scale)) + ($(tf.x_mean));
          var origY = (e.latlng.lat - ($(tf.lat_center))) / ($(tf.scale)) + ($(tf.y_mean));
          el.innerHTML = 'Planar (x: ' + origX.toFixed(2) + ', y: ' + origY.toFixed(2) + ') [1:1]';
        }
      });
    }

    var baseLayers = {};
    var cartoDark = L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap',
      maxZoom: 19
    });
    var cartoLight = L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; CartoDB &copy; OpenStreetMap',
      maxZoom: 19
    });
    var osm = L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
      attribution: '&copy; OpenStreetMap contributors',
      maxZoom: 19
    });
    var esriOcean = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', {
      attribution: '&copy; Esri &copy; GEBCO, NOAA',
      maxZoom: 13
    });

    $(dark_mode ? "cartoDark.addTo(map);" : "cartoLight.addTo(map);")
    baseLayers["CartoDB Dark"] = cartoDark;
    baseLayers["CartoDB Positron"] = cartoLight;
    baseLayers["OpenStreetMap"] = osm;
    baseLayers["Esri Ocean"] = esriOcean;

    var timeSteps = $(time_steps_json);
    var timeData = $(time_series_json);
    var currentIdx = 0;
    var isPlaying = false;
    var playInterval = null;

    var geojsonData = $(geojson_collection);
    var layerMap = {};

    var geojsonLayer = L.geoJSON(geojsonData, {
      style: {
        weight: 1.0,
        color: '#475569',
        fillOpacity: 0.85,
        fillColor: '#334155'
      },
      onEachFeature: function(feature, layer) {
        layerMap[feature.id] = layer;
        layer.bindPopup('<div class="tethys-plots-popup"><div class="tethys-plots-popup-title">Unit #' + feature.id + '</div><div id="popupVal_' + feature.id + '"></div></div>');
      }
    }).addTo(map);

    function updateTimeSlice(idx) {
      currentIdx = parseInt(idx);
      var tVal = timeSteps[currentIdx];
      document.getElementById('timeDisplay').innerText = 'T = ' + tVal;
      document.getElementById('timeSlider').value = currentIdx;

      var stepObj = timeData[tVal];
      if (!stepObj) return;

      for (var id in layerMap) {
        var uIdx = parseInt(id) - 1;
        if (uIdx >= 0 && uIdx < stepObj.colors.length) {
          layerMap[id].setStyle({ fillColor: stepObj.colors[uIdx] });
          var valStr = stepObj.val_strs ? stepObj.val_strs[uIdx] : String(stepObj.vals[uIdx]);
          layerMap[id].setPopupContent(
            '<div class="tethys-plots-popup"><div class="tethys-plots-popup-title">Unit #' + id + '</div>' +
            '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">' + escapeHtml(colorbarLabel) + ':</span>' +
            '<span class="tethys-plots-popup-val">' + escapeHtml(valStr) + '</span></div></div>'
          );
        }
      }
    }

    function onTimeChange(val) {
      updateTimeSlice(val);
    }

    function togglePlay() {
      isPlaying = !isPlaying;
      var btn = document.getElementById('playBtn');
      if (isPlaying) {
        btn.innerText = 'Pause';
        playInterval = setInterval(function() {
          currentIdx = (currentIdx + 1) % timeSteps.length;
          updateTimeSlice(currentIdx);
        }, 650);
      } else {
        btn.innerText = 'Play';
        clearInterval(playInterval);
      }
    }

    var bounds = [[$(min_lat), $(min_lng)], [$(max_lat), $(max_lng)]];
    map.fitBounds(bounds, { padding: [25, 25] });

    function resetMapView() {
      map.fitBounds(bounds, { padding: [25, 25] });
    }

    var legend = L.control({ position: 'bottomright' });
    legend.onAdd = function(map) {
      var div = L.DomUtil.create('div', 'tethys-plots-legend');
      var noDataHtml = hasMissingData
        ? '<div class="tethys-plots-nodata-row"><span class="tethys-plots-nodata-swatch"></span><span>No data</span></div>'
        : '';
      div.innerHTML = '<div class="tethys-plots-legend-title">' + escapeHtml(colorbarLabel) + '</div>' +
        '<div class="tethys-plots-colorbar" style="background: ' + $(_to_json(gradient_css)) + ';"></div>' +
        '<div class="tethys-plots-colorbar-labels">' +
        '<span>' + escapeHtml($(_to_json(vmin_str))) + '</span>' +
        '<span>' + escapeHtml($(_to_json(vmid_str))) + '</span>' +
        '<span>' + escapeHtml($(_to_json(vmax_str))) + '</span>' +
        '</div>' + noDataHtml;
      return div;
    };
    legend.addTo(map);

    // Initial slice render
    updateTimeSlice(0);
    """

    doc = _generate_leaflet_html_document(
        title = title,
        map_id = map_id,
        map_setup_js = map_setup_js,
        extra_css = extra_css,
        extra_html_body = extra_html,
        dark_mode = dark_mode,
        width = width,
        height = height
    )

    return LeafletMap(doc, title=title, width=width, height=height,
                      metadata=Dict(:n_time_slices=>length(unique_t), :time_points=>unique_t, :is_geo=>tf.is_geo, :wkt=>wkt_str))

end


# ==============================================================================
# SECTION: MIGRATORY CURRENT DENSITY & ECOLOGICAL PINCH-POINTS
# ==============================================================================

"""
    leaflet_current_density_map(
        mesh::NamedTuple,
        current_density::AbstractVector{<:Real};
        pinch_mask::Union{Nothing, AbstractVector{Bool}} = nothing,
        pinch_score::Union{Nothing, AbstractVector{<:Real}} = nothing,
        centroids::Union{Nothing, AbstractVector} = nothing,
        output_html::Union{Nothing, AbstractString} = nothing,
        title::String = "TethysPlots Migratory Current Density & Ecological Pinch-Points",
        colormap::Symbol = :inferno,
        dark_mode::Bool = true,
        width::String = "100%",
        height::String = "750px",
        legend_title::String = "Current Density (J)"
    ) -> LeafletMap

Constructs a standalone interactive Leaflet visualization displaying the population-level
migratory current density field and critical ecological pinch-points across the mesh.

# Visual Design
- Polygons are filled with a continuous color ramp (`:inferno`, `:plasma`, `:turbo`)
  reflecting migratory current density flux ``J_i``.
- Critical bottleneck cells (`pinch_mask .== true`) are emphasized with glowing borders.
- Interactive popups display polygon ID, current density, bottleneck status, and coordinates.
- Includes a floating stats HUD and toggleable pinch-point filter.
"""

function leaflet_current_density_map(
    mesh::NamedTuple,
    current_density::AbstractVector{<:Real};
    pinch_mask::Union{Nothing, AbstractVector{Bool}} = nothing,
    pinch_score::Union{Nothing, AbstractVector{<:Real}} = nothing,
    centroids::Union{Nothing, AbstractVector} = nothing,
    output_html::Union{Nothing, AbstractString} = nothing,
    title::String = "TethysPlots Migratory Current Density & Ecological Pinch-Points",
    colormap = :inferno,
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "750px",
    legend_title::String = "Current Density (J)"
)
    polys_raw = if hasproperty(mesh, :polygons)
        mesh.polygons
    elseif hasproperty(mesh, :poly)
        mesh.poly
    elseif hasproperty(mesh, :polygons_lonlat)
        mesh.polygons_lonlat
    elseif hasproperty(mesh, :polygons_km)
        mesh.polygons_km
    else
        error("mesh must provide :polygons, :poly, or :polygons_lonlat")
    end

    S = length(polys_raw)
    if length(current_density) != S
        throw(DimensionMismatch(
            "current_density length $(length(current_density)) must match mesh units $S"
        ))
    end

    cents_raw = if !isnothing(centroids) && length(centroids) == S
        centroids
    elseif hasproperty(mesh, :centroids) && length(mesh.centroids) == S
        mesh.centroids
    elseif hasproperty(mesh, :centroids_lonlat) && length(mesh.centroids_lonlat) == S
        mesh.centroids_lonlat
    elseif hasproperty(mesh, :centroids_km) && length(mesh.centroids_km) == S
        mesh.centroids_km
    else
        fill([NaN, NaN], S)
    end

    cs = _get_cscheme(colormap)
    pal = _sample_cscheme_hex(cs; n = 256)
    dens_vals = Float64.(current_density)
    finite_dens = filter(isfinite, dens_vals)
    max_d = !isempty(finite_dens) ? maximum(finite_dens) : 1.0
    min_d = !isempty(finite_dens) ? minimum(finite_dens) : 0.0
    has_missing = length(finite_dens) < S

    has_pinch = !isnothing(pinch_mask) && length(pinch_mask) == S
    pinch_bools = has_pinch ? pinch_mask : fill(false, S)
    n_pinch = sum(pinch_bools)

    # Convert polygons to GeoJSON FeatureCollection via structured dicts
    features = Vector{Dict{String, Any}}()
    for i in 1:S
        poly = polys_raw[i]
        length(poly) < 3 && continue
        ring = [
            [round(Float64(pt[1]), digits = 6), round(Float64(pt[2]), digits = 6)]
            for pt in poly
        ]
        if ring[1] != ring[end]
            push!(ring, ring[1])
        end

        d_val = dens_vals[i]
        col = _map_val_to_hex(d_val, min_d, max_d, cs)
        is_p = pinch_bools[i]
        p_str = is_p ? "CRITICAL PINCH-POINT" : "Normal Corridor"
        ps_str = if !isnothing(pinch_score) && length(pinch_score) == S
            _format_scalar(Float64(pinch_score[i]))
        else
            "N/A"
        end

        push!(features, Dict{String, Any}(
            "type" => "Feature",
            "id" => i,
            "properties" => Dict{String, Any}(
                "unit_id" => i,
                "density" => isfinite(d_val) ? round(d_val, digits = 5) : nothing,
                "density_str" => _format_scalar(d_val),
                "is_pinch" => is_p,
                "pinch_status" => p_str,
                "pinch_score" => ps_str,
                "fill_color" => col
            ),
            "geometry" => Dict{String, Any}(
                "type" => "Polygon", "coordinates" => [ring]
            )
        ))
    end
    geojson_str = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => features
    ))

    all_lons = [Float64(c[1]) for c in cents_raw if isfinite(c[1])]
    all_lats = [Float64(c[2]) for c in cents_raw if isfinite(c[2])]
    mid_lon = !isempty(all_lons) ? (minimum(all_lons) + maximum(all_lons)) / 2.0 : -60.0
    mid_lat = !isempty(all_lats) ? (minimum(all_lats) + maximum(all_lats)) / 2.0 : 45.0

    grad_css = _css_gradient_from_palette(pal)
    min_str = _format_scalar(min_d)
    max_str = _format_scalar(max_d)
    safe_title = _escape_html(title)
    safe_legend_title = _escape_html(legend_title)
    nodata_legend_html = has_missing ?
        "<div style=\"display:flex;align-items:center;gap:6px;margin-top:6px;font-size:0.75rem;color:var(--text-muted);\"><span style=\"width:12px;height:12px;border-radius:2px;background:#64748b;display:inline-block;\"></span><span>No data</span></div>" : ""

    html_content = """<!DOCTYPE html>
<html lang="en">
<head>
  <meta charset="UTF-8">
  <meta name="viewport" content="width=device-width, initial-scale=1.0">
  <title>$safe_title</title>
  <link rel="stylesheet" href="https://unpkg.com/leaflet@1.9.4/dist/leaflet.css" />
  <link rel="preconnect" href="https://fonts.googleapis.com">
  <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
  <link rel="stylesheet"
    href="https://fonts.googleapis.com/css2?family=Outfit:wght@400;600;700&display=swap">
  <style>
    :root {
      --bg-main: #090d16;
      --panel-bg: rgba(15, 23, 42, 0.90);
      --text-main: #f8fafc;
      --text-muted: #94a3b8;
      --border-main: rgba(255, 255, 255, 0.12);
      --accent: #38bdf8;
      --pinch-glow: #06b6d4;
      --font-main: 'Outfit', sans-serif;
      --font-mono: 'JetBrains Mono', monospace;
    }
    * { box-sizing: border-box; margin: 0; padding: 0; }
    body {
      font-family: var(--font-main);
      background-color: var(--bg-main);
      color: var(--text-main);
      height: 100vh;
      display: flex;
      flex-direction: column;
      overflow: hidden;
    }
    .tethys-plots-header {
      background: var(--panel-bg);
      border-bottom: 1px solid var(--border-main);
      padding: 10px 20px;
      display: flex;
      justify-content: space-between;
      align-items: center;
      z-index: 1000;
    }
    .tethys-plots-title {
      font-size: 1.15rem;
      font-weight: 700;
      letter-spacing: -0.01em;
      display: flex;
      align-items: center;
      gap: 10px;
    }
    .tethys-plots-badge {
      font-size: 0.70rem;
      text-transform: uppercase;
      background: rgba(56, 189, 248, 0.2);
      color: var(--accent);
      padding: 3px 8px;
      border-radius: 6px;
      font-weight: 600;
    }
    .tethys-plots-map-container {
      position: relative;
      flex: 1;
      width: 100%;
    }
    #density_map {
      width: 100%;
      height: 100%;
      background: #0b1120;
    }
    .tethys-plots-floating-panel {
      position: absolute;
      top: 15px;
      right: 15px;
      width: 320px;
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      border-radius: 12px;
      padding: 16px;
      z-index: 1000;
      box-shadow: 0 10px 25px -5px rgba(0, 0, 0, 0.5);
    }
    .tethys-plots-stat-row {
      display: flex;
      justify-content: space-between;
      align-items: center;
      padding: 6px 0;
      font-size: 0.85rem;
      border-bottom: 1px solid rgba(255, 255, 255, 0.05);
    }
    .tethys-plots-stat-val {
      font-family: var(--font-mono);
      font-weight: 600;
      color: var(--accent);
    }
    .tethys-plots-legend {
      position: absolute;
      bottom: 25px;
      left: 20px;
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      border-radius: 10px;
      padding: 12px 16px;
      z-index: 1000;
      width: 280px;
    }
    .tethys-plots-legend-bar {
      height: 12px;
      border-radius: 6px;
      margin: 8px 0 4px 0;
      background: $grad_css;
    }
    .tethys-plots-legend-labels {
      display: flex;
      justify-content: space-between;
      font-size: 0.75rem;
      font-family: var(--font-mono);
      color: var(--text-muted);
    }
    .tethys-plots-toggle-btn {
      width: 100%;
      margin-top: 12px;
      padding: 8px;
      background: rgba(56, 189, 248, 0.15);
      border: 1px solid var(--accent);
      color: var(--accent);
      border-radius: 6px;
      font-weight: 600;
      font-size: 0.82rem;
      cursor: pointer;
      transition: all 0.15s ease;
    }
    .tethys-plots-toggle-btn:hover {
      background: rgba(56, 189, 248, 0.30);
      color: #fff;
    }
  </style>
</head>
<body>
  <header class="tethys-plots-header">
    <div class="tethys-plots-title">
      <span>$safe_title</span>
      <span class="tethys-plots-badge">Circuit Theory / Ohm's Law</span>
    </div>
    <div style="font-size: 0.82rem; color: var(--text-muted);">
      Population Migratory Flux &amp; Bottleneck Corridors
    </div>
  </header>

  <div class="tethys-plots-map-container">
    <div id="density_map"></div>

    <div class="tethys-plots-floating-panel">
      <div style="font-weight: 700; font-size: 0.95rem; margin-bottom: 10px;">
        Connectivity Statistics
      </div>
      <div class="tethys-plots-stat-row">
        <span style="color: var(--text-muted);">Active Spatial Units:</span>
        <span class="tethys-plots-stat-val">$S</span>
      </div>
      <div class="tethys-plots-stat-row">
        <span style="color: var(--text-muted);">Max Current Density:</span>
        <span class="tethys-plots-stat-val">$max_str</span>
      </div>
      <div class="tethys-plots-stat-row">
        <span style="color: var(--text-muted);">Critical Pinch-Points:</span>
        <span class="tethys-plots-stat-val" style="color: #38bdf8;">$n_pinch</span>
      </div>
      <button id="toggle_pinch_btn" class="tethys-plots-toggle-btn">
        Toggle Pinch-Point Highlight
      </button>
    </div>

    <div class="tethys-plots-legend">
      <div style="font-size: 0.82rem; font-weight: 600;">$safe_legend_title</div>
      <div class="tethys-plots-legend-bar"></div>
      <div class="tethys-plots-legend-labels">
        <span>$min_str</span>
        <span>$max_str</span>
      </div>
      $nodata_legend_html
    </div>
  </div>

  <script src="https://unpkg.com/leaflet@1.9.4/dist/leaflet.js"></script>
  <script>
    var map = L.map('density_map', {
      center: [$mid_lat, $mid_lon],
      zoom: 7,
      preferCanvas: true
    });
    L.control.scale({ imperial: false }).addTo(map);

    L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', {
      attribution: '&copy; OpenStreetMap, &copy; CARTO',
      maxZoom: 19
    }).addTo(map);

    var rawGeojson = $geojson_str;
    var showPinchHighlight = true;

    function getFeatureStyle(feature) {
      var isP = feature.properties.is_pinch;
      var strokeColor = (isP && showPinchHighlight) ? '#06b6d4' : '#1e293b';
      var strokeWeight = (isP && showPinchHighlight) ? 2.5 : 0.6;
      var strokeOpacity = (isP && showPinchHighlight) ? 0.95 : 0.4;

      return {
        fillColor: feature.properties.fill_color,
        fillOpacity: 0.82,
        color: strokeColor,
        weight: strokeWeight,
        opacity: strokeOpacity
      };
    }

    var geojsonLayer = L.geoJSON(rawGeojson, {
      style: getFeatureStyle,
      onEachFeature: function(feature, layer) {
        var p = feature.properties;
        var badgeHtml = p.is_pinch
          ? "<span style='background:rgba(6,182,212,0.2);color:#06b6d4;" +
            "padding:2px 6px;border-radius:4px;font-size:0.75rem;font-weight:700;'>" +
            "CRITICAL BOTTLENECK</span>"
          : "<span style='color:#94a3b8;font-size:0.75rem;'>Standard Marine Corridor</span>";

        var scoreRow = (p.pinch_score !== 'N/A')
          ? "<div>Pinch Score: <b style='font-family:var(--font-mono);'>" +
            p.pinch_score + "</b></div>"
          : "";

        var densDisplay = (p.density !== null && typeof p.density === 'number')
          ? p.density.toExponential(4)
          : p.density_str;

        layer.bindPopup(
          "<div style='font-family:var(--font-main);font-size:0.85rem;line-height:1.4;'>" +
          "<div style='font-weight:700;font-size:0.95rem;margin-bottom:4px;'>" +
          "Polygon #" + p.unit_id + "</div>" +
          "<div>Status: " + badgeHtml + "</div>" +
          "<div>Current Density: <b style='font-family:var(--font-mono);'>" +
          densDisplay + "</b></div>" +
          scoreRow +
          "</div>"
        );

        layer.on('mouseover', function() {
          this.setStyle({ weight: 3.5, color: '#f8fafc', fillOpacity: 0.95 });
        });
        layer.on('mouseout', function() {
          geojsonLayer.resetStyle(this);
        });
      }
    }).addTo(map);

    try {
      map.fitBounds(geojsonLayer.getBounds(), { padding: [20, 20] });
    } catch(e) {}

    document.getElementById('toggle_pinch_btn').onclick = function() {
      showPinchHighlight = !showPinchHighlight;
      geojsonLayer.setStyle(getFeatureStyle);
      this.innerText = showPinchHighlight ? "Hide Pinch Highlights" : "Highlight Pinch-Points";
    };
  </script>
</body>
</html>"""

    if !isnothing(output_html)
        write(output_html, html_content)
    end

    return LeafletMap(
        html_content,
        title=title,
        width=width,
        height=height,
        metadata=Dict(:n_units=>S, :n_pinch=>n_pinch, :max_density=>max_d)
    )
end


# ==============================================================================
# SECTION: HYDRODYNAMIC INTERACTIVE DASHBOARD & LAGRANGIAN PARTICLE TRACKS
# ==============================================================================

"""
    leaflet_hydrodynamic_dashboard(hydro_data::NamedTuple, au;
                                   var = nothing, depth_level::Integer = 1,
                                   title::String = "Hydrodynamic Diagnostics Dashboard",
                                   cmap = nothing, wkt = nothing, is_geo = nothing,
                                   dark_mode::Bool = true, width::String = "100%",
                                   height::String = "650px", kwargs...) -> LeafletMap

Builds a standalone interactive Leaflet dashboard for multi-variable, multi-depth
hydrodynamic fields (`temperature`, `salinity`, `N2`, `kappa_v`, `nu_v`) over an
areal tessellation `au`, with an interactive variable selector and depth-level slider.
"""
function leaflet_hydrodynamic_dashboard(
    hydro_data::NamedTuple,
    au;
    var::Union{Nothing, Symbol} = nothing,
    depth_level::Integer = 1,
    title::String = "Hydrodynamic Diagnostics Dashboard",
    cmap = nothing,
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "650px",
    kwargs...
)::LeafletMap
    polys = extract_polygons(au)
    n_poly = length(polys)

    candidate_vars = [:temperature, :salinity, :N2, :kappa_v, :nu_v]
    avail_vars = Symbol[]
    if !isnothing(var)
        if !hasproperty(hydro_data, var)
            throw(ArgumentError("Requested variable $(repr(var)) not found in hydro_data."))
        end
        push!(avail_vars, var)
    end
    for v in candidate_vars
        if hasproperty(hydro_data, v) && !(v in avail_vars)
            push!(avail_vars, v)
        end
    end
    if isempty(avail_vars)
        throw(ArgumentError(
            "hydro_data must contain at least one spatial field (:temperature, :salinity, :N2, :kappa_v, or :nu_v)."
        ))
    end

    first_mat = getproperty(hydro_data, avail_vars[1])
    n_z = ndims(first_mat) >= 2 ? size(first_mat, 2) : 1
    z_coords = if hasproperty(hydro_data, :depth_levels)
        collect(Float64, hydro_data.depth_levels)
    elseif hasproperty(hydro_data, :depths_vec)
        collect(Float64, hydro_data.depths_vec)
    else
        collect(Float64, 1:n_z)
    end
    if length(z_coords) != n_z
        throw(DimensionMismatch(
            "Length of depth_levels ($(length(z_coords))) does not match field depth dimension ($n_z)."
        ))
    end
    if depth_level < 1 || depth_level > n_z
        throw(BoundsError(z_coords, depth_level))
    end

    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo
    all_raw_pts = Tuple{Float64, Float64}[]
    for poly in polys, pt in poly
        if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
            push!(all_raw_pts, (float(pt[1]), float(pt[2])))
        end
    end
    tf = build_coordinate_transformer(all_raw_pts; wkt = wkt_str, is_geo = effective_geo)

    features = Vector{Dict{String, Any}}()
    all_lats, all_lngs = Float64[], Float64[]
    for i in 1:n_poly
        poly = polys[i]
        length(poly) < 3 && continue
        p_trans = transform_polygon(tf, poly)
        length(p_trans) < 3 && continue
        ring = [[Float64(pt[1]), Float64(pt[2])] for pt in p_trans]
        for pt in p_trans
            push!(all_lngs, pt[1])
            push!(all_lats, pt[2])
        end
        isempty(ring) && continue
        ring[1] != ring[end] && push!(ring, ring[1])
        push!(features, Dict{String, Any}(
            "type" => "Feature",
            "id" => i,
            "properties" => Dict{String, Any}("unit_id" => i),
            "geometry" => Dict{String, Any}("type" => "Polygon", "coordinates" => [ring])
        ))
    end
    geojson_collection = _to_json(Dict{String, Any}(
        "type" => "FeatureCollection", "features" => features
    ))

    # Build per-variable, per-depth color and value tables
    hydro_dict = Dict{String, Any}()
    for v_sym in avail_vars
        mat = getproperty(hydro_data, v_sym)
        if size(mat, 1) != n_poly
            throw(DimensionMismatch(
                "Spatial dimension of $(v_sym) ($(size(mat, 1))) must match polygon count ($n_poly)."
            ))
        end
        v_cmap = if !isnothing(cmap)
            cmap
        elseif v_sym in (:temperature, :temp)
            :thermal
        elseif v_sym in (:salinity, :sal)
            :haline
        elseif v_sym == :N2
            :viridis
        else
            :plasma
        end
        cs = _get_cscheme(v_cmap)
        pal = _sample_cscheme_hex(cs; n = 256)
        all_fin = Float64[Float64(x) for x in mat if isfinite(x)]
        vmin = isempty(all_fin) ? 0.0 : (length(all_fin) > 1 ? quantile(all_fin, 0.02) : minimum(all_fin))
        vmax = isempty(all_fin) ? 1.0 : (length(all_fin) > 1 ? quantile(all_fin, 0.98) : maximum(all_fin))
        abs(vmax - vmin) < 1e-12 && (vmax = vmin + 1.0)
        has_miss = length(all_fin) < length(mat)

        slices = Vector{Dict{String, Any}}()
        for zi in 1:n_z
            col_vec = ndims(mat) >= 2 ? vec(mat[:, zi]) : vec(mat)
            push!(slices, Dict{String, Any}(
                "vals" => [isfinite(x) ? Float64(x) : nothing for x in col_vec],
                "val_strs" => [_format_scalar(x) for x in col_vec],
                "colors" => [_map_val_to_hex(x, vmin, vmax, cs) for x in col_vec]
            ))
        end

        hydro_dict[string(v_sym)] = Dict{String, Any}(
            "label" => string(v_sym),
            "gradient" => _css_gradient_from_palette(pal),
            "vmin_lbl" => _format_scalar(vmin),
            "vmid_lbl" => _format_scalar((vmin + vmax) / 2.0),
            "vmax_lbl" => _format_scalar(vmax),
            "has_missing" => has_miss,
            "slices" => slices
        )
    end

    min_lat = !isempty(all_lats) ? minimum(all_lats) : -1.0
    max_lat = !isempty(all_lats) ? maximum(all_lats) : 1.0
    min_lng = !isempty(all_lngs) ? minimum(all_lngs) : -1.0
    max_lng = !isempty(all_lngs) ? maximum(all_lngs) : 1.0

    map_id = "tethys_plots_hydro_" * _fnv1a_hex(string(title, "|", n_poly, "|", n_z, "|", join(string.(avail_vars), ",")))
    init_var = string(avail_vars[1])
    init_z_idx = Int(depth_level) - 1
    z_labels = ["$(_format_scalar(z)) m" for z in z_coords]

    options_html = join([
        "<option value=\"$(_escape_html(string(v)))\">$(_escape_html(string(v)))</option>"
        for v in avail_vars
    ], "\n")

    extra_css = """
    .tethys-plots-hydro-bar {
      display: flex;
      align-items: center;
      gap: 16px;
      flex-wrap: wrap;
      padding: 12px 18px;
      background: var(--panel-bg);
      backdrop-filter: blur(12px);
      border: 1px solid var(--border-main);
      border-radius: 12px;
    }
    .tethys-plots-select {
      background: var(--bg-main);
      color: var(--text-main);
      border: 1px solid var(--border-main);
      border-radius: 8px;
      padding: 6px 10px;
      font-family: var(--font-main);
      font-size: 0.85rem;
    }
    .tethys-plots-slider {
      flex: 1;
      min-width: 160px;
      accent-color: var(--accent);
      cursor: pointer;
    }
    """

    extra_html = """
    <div class="tethys-plots-hydro-bar">
      <label style="font-size:0.85rem;color:var(--text-muted);">Variable:</label>
      <select id="hydroVarSelect" class="tethys-plots-select" onchange="updateHydroView()">
        $(options_html)
      </select>
      <label style="font-size:0.85rem;color:var(--text-muted);">Depth:</label>
      <span id="hydroDepthDisplay" style="font-family:var(--font-mono);color:var(--accent);min-width:75px;">$(_escape_html(z_labels[depth_level]))</span>
      <input type="range" id="hydroDepthSlider" class="tethys-plots-slider" min="0" max="$(n_z - 1)" value="$(init_z_idx)" step="1" oninput="updateHydroView()">
    </div>
    """

    map_setup_js = """
    var isGeo = $(tf.is_geo ? "true" : "false");
    var map = L.map($(_to_json(map_id)), { attributionControl: false });
    if (isGeo) { L.control.scale({ imperial: false }).addTo(map); }

    var baseLayers = {};
    var cartoDark = L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', { maxZoom: 19 });
    var cartoLight = L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', { maxZoom: 19 });
    var esriOcean = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', { maxZoom: 13 });
    $(dark_mode ? "cartoDark.addTo(map);" : "cartoLight.addTo(map);")
    baseLayers["CartoDB Dark"] = cartoDark;
    baseLayers["CartoDB Positron"] = cartoLight;
    baseLayers["Esri Ocean"] = esriOcean;

    var hydroData = $(_to_json(hydro_dict));
    var depthLabels = $(_to_json(z_labels));
    var geojsonData = $(geojson_collection);
    var layerMap = {};

    var geojsonLayer = L.geoJSON(geojsonData, {
      style: { weight: 1.0, color: '#475569', fillOpacity: 0.85, fillColor: '#334155' },
      onEachFeature: function(feature, layer) {
        layerMap[feature.id] = layer;
      }
    }).addTo(map);

    var legendDiv = null;
    var legend = L.control({ position: 'bottomright' });
    legend.onAdd = function() {
      legendDiv = L.DomUtil.create('div', 'tethys-plots-legend');
      return legendDiv;
    };
    legend.addTo(map);

    function updateHydroView() {
      var vKey = document.getElementById('hydroVarSelect').value || $(_to_json(init_var));
      var zIdx = parseInt(document.getElementById('hydroDepthSlider').value) || 0;
      document.getElementById('hydroDepthDisplay').innerText = depthLabels[zIdx];
      var vObj = hydroData[vKey];
      if (!vObj) return;
      var sl = vObj.slices[zIdx];
      for (var id in layerMap) {
        var uIdx = parseInt(id) - 1;
        if (uIdx >= 0 && uIdx < sl.colors.length) {
          layerMap[id].setStyle({ fillColor: sl.colors[uIdx] });
          layerMap[id].bindPopup(
            '<div class="tethys-plots-popup">' +
            '<div class="tethys-plots-popup-title">Unit #' + id + ' (z = ' + escapeHtml(depthLabels[zIdx]) + ')</div>' +
            '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">' + escapeHtml(vObj.label) + ':</span>' +
            '<span class="tethys-plots-popup-val">' + escapeHtml(sl.val_strs[uIdx]) + '</span></div></div>'
          );
        }
      }
      if (legendDiv) {
        var noDataHtml = vObj.has_missing
          ? '<div class="tethys-plots-nodata-row"><span class="tethys-plots-nodata-swatch"></span><span>No data</span></div>'
          : '';
        legendDiv.innerHTML = '<div class="tethys-plots-legend-title">' + escapeHtml(vObj.label) + '</div>' +
          '<div class="tethys-plots-colorbar" style="background:' + vObj.gradient + ';"></div>' +
          '<div class="tethys-plots-colorbar-labels"><span>' + escapeHtml(vObj.vmin_lbl) + '</span><span>' +
          escapeHtml(vObj.vmid_lbl) + '</span><span>' + escapeHtml(vObj.vmax_lbl) + '</span></div>' + noDataHtml;
      }
    }

    var bounds = [[$(min_lat), $(min_lng)], [$(max_lat), $(max_lng)]];
    map.fitBounds(bounds, { padding: [25, 25] });
    function resetMapView() { map.fitBounds(bounds, { padding: [25, 25] }); }
    L.control.layers(baseLayers, { "Hydrodynamic Field": geojsonLayer }, { position: 'topright' }).addTo(map);
    updateHydroView();
    """

    doc = _generate_leaflet_html_document(
        title = title,
        map_id = map_id,
        map_setup_js = map_setup_js,
        extra_css = extra_css,
        extra_html_body = extra_html,
        dark_mode = dark_mode,
        width = width,
        height = height
    )

    return LeafletMap(
        doc, title = title, width = width, height = height,
        metadata = Dict(
            :n_units => n_poly, :n_depths => n_z, :variables => avail_vars,
            :depth_level => Int(depth_level), :is_geo => tf.is_geo, :wkt => wkt_str
        )
    )
end

"""
    leaflet_particle_tracks(paths; au = nothing, centroids = nothing,
                            polygons = nothing, labels = nothing,
                            title::String = "Lagrangian Particle Tracks",
                            cmap = :tab10, lw::Real = 2.0, show_endpoints::Bool = true,
                            wkt = nothing, is_geo = nothing, dark_mode::Bool = true,
                            width::String = "100%", height::String = "650px",
                            kwargs...) -> LeafletMap

Renders Lagrangian particle or individual movement trajectories onto an interactive
Leaflet map. Accepts `paths` either as an `AbstractMatrix{<:Integer}` of unit indices
(with `au` or `centroids`) or as an `AbstractVector` of coordinate trajectories.
"""
function leaflet_particle_tracks(
    paths;
    au = nothing,
    centroids = nothing,
    polygons = nothing,
    labels = nothing,
    title::String = "Lagrangian Particle Tracks",
    cmap = :tab10,
    lw::Real = 2.0,
    show_endpoints::Bool = true,
    wkt::Union{Nothing, AbstractString} = nothing,
    is_geo::Union{Nothing, Bool} = nothing,
    dark_mode::Bool = true,
    width::String = "100%",
    height::String = "650px",
    kwargs...
)::LeafletMap
    poly_list = if !isnothing(au) && hasproperty(au, :polygons)
        au.polygons
    elseif !isnothing(polygons)
        polygons
    else
        nothing
    end

    cents = if !isnothing(au) && hasproperty(au, :centroids)
        au.centroids
    elseif !isnothing(centroids)
        centroids
    else
        nothing
    end

    # Normalize paths into Vector{Vector{Tuple{Float64, Float64}}}
    tracks_raw = Vector{Vector{Tuple{Float64, Float64}}}()
    if paths isa AbstractMatrix
        if isnothing(cents)
            throw(ArgumentError(
                "When `paths` is a unit-index matrix, `au` or `centroids` must be provided."
            ))
        end
        n_indiv, n_steps = size(paths)
        for i in 1:n_indiv
            tr = Tuple{Float64, Float64}[]
            for t in 1:n_steps
                u = Int(paths[i, t])
                if 1 <= u <= length(cents)
                    c = cents[u]
                    if isfinite(c[1]) && isfinite(c[2])
                        push!(tr, (Float64(c[1]), Float64(c[2])))
                    end
                end
            end
            push!(tracks_raw, tr)
        end
    elseif paths isa AbstractVector && !isempty(paths) && !(paths[1] isa Number)
        for tr_in in paths
            tr = Tuple{Float64, Float64}[]
            for pt in tr_in
                if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
                    push!(tr, (Float64(pt[1]), Float64(pt[2])))
                end
            end
            push!(tracks_raw, tr)
        end
    else
        throw(ArgumentError(
            "leaflet_particle_tracks expects `paths` as a Matrix of unit indices or a non-empty Vector of coordinate trajectories."
        ))
    end

    wkt_str = !isnothing(wkt) ? string(wkt) : extract_wkt(au)
    effective_geo = isnothing(wkt_str) && isnothing(is_geo) ? true : is_geo

    all_raw_pts = Tuple{Float64, Float64}[]
    for tr in tracks_raw, pt in tr
        push!(all_raw_pts, pt)
    end
    if !isnothing(poly_list)
        for poly in poly_list, pt in poly
            if length(pt) >= 2 && isfinite(pt[1]) && isfinite(pt[2])
                push!(all_raw_pts, (float(pt[1]), float(pt[2])))
            end
        end
    end
    tf = build_coordinate_transformer(all_raw_pts; wkt = wkt_str, is_geo = effective_geo)

    cs = _get_cscheme(cmap)
    n_tracks = length(tracks_raw)
    track_features = Vector{Dict{String, Any}}()
    endpoint_features = Vector{Dict{String, Any}}()
    all_lats, all_lngs = Float64[], Float64[]

    for (i, tr) in enumerate(tracks_raw)
        isempty(tr) && continue
        pts_t = [transform_point(tf, pt) for pt in tr]
        for pt in pts_t
            push!(all_lngs, pt[1])
            push!(all_lats, pt[2])
        end
        col = if n_tracks <= length(cs.colors) && length(cs.colors) <= 20
            _rgb_to_hex(cs.colors[i])
        elseif n_tracks == 1
            _rgb_to_hex(get(cs, 0.5))
        else
            _rgb_to_hex(get(cs, (i - 1) / (n_tracks - 1)))
        end
        lbl = (!isnothing(labels) && i <= length(labels)) ? string(labels[i]) : "Track #$i"

        if length(pts_t) >= 2
            push!(track_features, Dict{String, Any}(
                "type" => "Feature",
                "id" => i,
                "properties" => Dict{String, Any}(
                    "track_id" => i,
                    "label" => lbl,
                    "n_steps" => length(pts_t),
                    "color" => col
                ),
                "geometry" => Dict{String, Any}(
                    "type" => "LineString",
                    "coordinates" => [[Float64(p[1]), Float64(p[2])] for p in pts_t]
                )
            ))
        end

        if show_endpoints
            push!(endpoint_features, Dict{String, Any}(
                "type" => "Feature",
                "properties" => Dict{String, Any}("label" => lbl, "kind" => "Start", "color" => "#22c55e"),
                "geometry" => Dict{String, Any}("type" => "Point", "coordinates" => [Float64(pts_t[1][1]), Float64(pts_t[1][2])])
            ))
            push!(endpoint_features, Dict{String, Any}(
                "type" => "Feature",
                "properties" => Dict{String, Any}("label" => lbl, "kind" => "End", "color" => "#ef4444"),
                "geometry" => Dict{String, Any}("type" => "Point", "coordinates" => [Float64(pts_t[end][1]), Float64(pts_t[end][2])])
            ))
        end
    end

    polys_features = Vector{Dict{String, Any}}()
    if !isnothing(poly_list)
        for (i, poly) in enumerate(poly_list)
            length(poly) < 3 && continue
            p_t = transform_polygon(tf, poly)
            length(p_t) < 3 && continue
            ring = [[Float64(pt[1]), Float64(pt[2])] for pt in p_t]
            ring[1] != ring[end] && push!(ring, ring[1])
            push!(polys_features, Dict{String, Any}(
                "type" => "Feature",
                "id" => i,
                "properties" => Dict{String, Any}("unit_id" => i),
                "geometry" => Dict{String, Any}("type" => "Polygon", "coordinates" => [ring])
            ))
        end
    end

    tracks_json = _to_json(Dict{String, Any}("type" => "FeatureCollection", "features" => track_features))
    endpoints_json = _to_json(Dict{String, Any}("type" => "FeatureCollection", "features" => endpoint_features))
    polys_json = _to_json(Dict{String, Any}("type" => "FeatureCollection", "features" => polys_features))

    min_lat = !isempty(all_lats) ? minimum(all_lats) : -1.0
    max_lat = !isempty(all_lats) ? maximum(all_lats) : 1.0
    min_lng = !isempty(all_lngs) ? minimum(all_lngs) : -1.0
    max_lng = !isempty(all_lngs) ? maximum(all_lngs) : 1.0

    map_id = "tethys_plots_tracks_" * _fnv1a_hex(string(title, "|", n_tracks, "|", length(all_lats)))

    map_setup_js = """
    var isGeo = $(tf.is_geo ? "true" : "false");
    var map = L.map($(_to_json(map_id)), { attributionControl: false });
    if (isGeo) { L.control.scale({ imperial: false }).addTo(map); }

    var baseLayers = {};
    var cartoDark = L.tileLayer('https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png', { maxZoom: 19 });
    var cartoLight = L.tileLayer('https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png', { maxZoom: 19 });
    var esriOcean = L.tileLayer('https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}', { maxZoom: 13 });
    $(dark_mode ? "cartoDark.addTo(map);" : "cartoLight.addTo(map);")
    baseLayers["CartoDB Dark"] = cartoDark;
    baseLayers["CartoDB Positron"] = cartoLight;
    baseLayers["Esri Ocean"] = esriOcean;

    var overlayLayers = {};
    var polysData = $(polys_json);
    if (polysData.features.length > 0) {
      var polyLayer = L.geoJSON(polysData, {
        style: { fillColor: '#334155', fillOpacity: 0.12, color: '#64748b', weight: 0.8 }
      }).addTo(map);
      overlayLayers["Domain Mesh"] = polyLayer;
    }

    var tracksData = $(tracks_json);
    var trackLayer = L.geoJSON(tracksData, {
      style: function(feature) {
        return { color: feature.properties.color, weight: $(Float64(lw)), opacity: 0.9 };
      },
      onEachFeature: function(feature, layer) {
        var p = feature.properties;
        layer.bindPopup(
          '<div class="tethys-plots-popup">' +
          '<div class="tethys-plots-popup-title">' + escapeHtml(p.label) + '</div>' +
          '<div class="tethys-plots-popup-row"><span class="tethys-plots-popup-label">Steps:</span>' +
          '<span class="tethys-plots-popup-val">' + p.n_steps + '</span></div></div>'
        );
      }
    }).addTo(map);
    overlayLayers["Particle Tracks"] = trackLayer;

    var endpointsData = $(endpoints_json);
    if (endpointsData.features.length > 0) {
      var epLayer = L.geoJSON(endpointsData, {
        pointToLayer: function(feature, latlng) {
          return L.circleMarker(latlng, {
            radius: 4.5,
            fillColor: feature.properties.color,
            color: '#ffffff',
            weight: 1.2,
            fillOpacity: 0.95
          });
        },
        onEachFeature: function(feature, layer) {
          var p = feature.properties;
          layer.bindPopup(
            '<div class="tethys-plots-popup"><div class="tethys-plots-popup-title">' +
            escapeHtml(p.label) + ' (' + escapeHtml(p.kind) + ')</div></div>'
          );
        }
      }).addTo(map);
      overlayLayers["Start / End Markers"] = epLayer;
    }

    var bounds = [[$(min_lat), $(min_lng)], [$(max_lat), $(max_lng)]];
    map.fitBounds(bounds, { padding: [25, 25] });
    function resetMapView() { map.fitBounds(bounds, { padding: [25, 25] }); }
    L.control.layers(baseLayers, overlayLayers, { position: 'topright' }).addTo(map);
    """

    doc = _generate_leaflet_html_document(
        title = title,
        map_id = map_id,
        map_setup_js = map_setup_js,
        dark_mode = dark_mode,
        width = width,
        height = height
    )

    return LeafletMap(
        doc, title = title, width = width, height = height,
        metadata = Dict(:n_tracks => n_tracks, :is_geo => tf.is_geo, :wkt => wkt_str)
    )
end

