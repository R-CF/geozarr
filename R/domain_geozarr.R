#' GeoZarr domain object
#'
#' @description This class implements a GeoZarr domain object. A GeoZarr domain
#'   object is a `zarr_domain` descendant object identifying groups and arrays
#'   in a `zarr` object that are formatted using GeoZarr conventions.
#'
#'   This domain supports the standard conventions for GeoZarr data sets,
#'   specifically the `cs` and `spatial` conventions, as well as two other
#'   formats for geospatial Zarr data that predate GeoZarr: the format used by
#'   the Python XArray library (Zarr v.2 and v.3) and the NCZarr format (Zarr
#'   v.2).
#' @docType class
#' @export
zarr_domain_geozarr <- R6::R6Class('zarr_domain_geozarr',
  inherit = zarr::zarr_domain,
  cloneable = FALSE,
  private = list(
    is_xarray_group = function(name, metadata, parent, store) {
      if (metadata$node_type == 'array')
        return(FALSE)

      # List immediate children of this group
      prefix <- if (is.null(parent)) ''
                else paste0(parent$prefix, name, '/')
      children <- store$list_dir(prefix)
      if (!length(children)) return(FALSE)

      # Fetch metadata for each child, keep only arrays (skip sub-groups)
      child_meta <- lapply(children, \(child) {
        childprefix <- paste0(prefix, child, '/')
        store$get_metadata(childprefix)
      })
      child_meta <- Filter(\(m) !is.null(m) && m$node_type == "array", child_meta)
      if (length(child_meta) == 0L) return(FALSE)

      # Every array must have dimension names, in either v2 or v3 form
      all(vapply(child_meta, \(m) {
        !is.null(m$dimension_names) ||             # v3 native field
        !is.null(m$attributes$`_ARRAY_DIMENSIONS`) # v2 attribute
      }, logical(1L)))
    },

    # Detect if the referenced array is XArray formatted. Dimension variables are
    # excluded.
    is_xarray_array = function(name, metadata, parent, store) {
      if (is.null(parent) || metadata$node_type == 'group')
        return(FALSE)

      attrs <- metadata$attributes %||% list()

      # v.2: unambiguous
      if (!is.null(attrs$`_ARRAY_DIMENSIONS`))
        return(TRUE)

      # v.3: dimension_names is necessary but not sufficient
      dims <- metadata$dimension_names
      if (is.null(dims) || length(dims) == 0L)
        return(FALSE)

      # Exclude dimension coordinate arrays (1D, same name as its dimension)
      if (length(dims) == 1L && dims[1L] == name)
        return(FALSE)

      # XArray data variables always carry the "coordinates" attribute
      # Secondary arrays (coordinate values, boundaries) never do
      coords_attr <- attrs$coordinates
      !is.null(coords_attr) && is.character(coords_attr) && nchar(coords_attr) > 0L
    }
  ),
  public = list(
    #' @description Create a new GeoZarr domain instance. The GeoZarr domain
    #'   instance manages the groups and arrays in the Zarr store that it refers
    #'   to. This instance provides access to all objects in the Zarr store.
    #' @returns A `zar_domain_geozarr` object.
    initialize = function() {
      super$initialize('GeoZarr')
    },

    #' @description This method will create a `geozarr_array` for an array node
    #'   and a `geozarr_group` for a group node with GeoZarr conventions
    #'   declared in its attributes. Either the "spatial" or "cs" convention
    #'   has to be declared, or "multiscales" for a group, or the array has to
    #'   be in a level of a multiscales group that uses the "spatial"
    #'   convention, or the Zarr store has to be formatted using XArray, or
    #'   this domain will decline to manage the node.
    #' @param name The name of the node.
    #' @param metadata List with the metadata of the node.
    #' @param parent The parent node of this new node. May be `NULL` for a root
    #'   node.
    #' @return A `geozarr_array` or `geozarr_group` instance if supported,
    #'   `FALSE` otherwise.
    build = function(name, metadata, parent) {
      # Array in a level of a multiscales group using the `spatial` convention
      if (!is.null(.multiscales_spatial(name, metadata, parent)))
        return(geozarr_array$new(name, metadata, parent))

      conv <- metadata$attributes$zarr_conventions
      if (is.null(conv)) {
        # Check for XArray
        if (private$is_xarray_array(name, metadata, parent)) {
          return(geozarr_array$new(name, metadata, parent))
        }

        # No fun
        return(FALSE)
      }

      # Claim the node if it declares a principal GeoZarr convention
      matched <- vapply(conv, .match_convention, character(1L), USE.NAMES = FALSE)
      if (any(matched %in% c('cs', 'spatial'))) {
        if (metadata$node_type == 'array')
          return(geozarr_array$new(name, metadata, parent))
        else
          return(geozarr_group$new(name, metadata, parent))
      }

      # A group holding a multiscales layout
      if (metadata$node_type == 'group' && 'multiscales' %in% matched)
        return(geozarr_group$new(name, metadata, parent))

      # `spatial` convention: array may use parent attributes
      if (metadata$node_type == 'array' && inherits(parent, 'geozarr_group') &&
          'spatial' %in% vapply(parent$attributes$zarr_conventions, .match_convention,
                                character(1L), USE.NAMES = FALSE))
        return(geozarr_array$new(name, metadata, parent))

      FALSE
    }
  )
)

#' Set the GeoZarr convention with array details in the metadata of the array
#'
#' This function will write the GeoZarr convention with all details into the
#' metadata of a Zarr array.
#'
#' @param metadata A `list` with the basic metadata of the array.
#' @param coord_sys The [CoordinateSystem] instance of the GeoZarr array.
#' @param crs Optional, a `list` with 1 or more CRS definitions. Named list
#'   elements can be "compound",  "spatial" (X-Y), "vertical" or "temporal".
#'   Those elements are a `list` themselves with one or more of the named
#'   elements "code", "wkt2" or "projjson" (for the attributes in the `proj`
#'   convention) with their value being the attribute to register. In the `cs`
#'   convention, a "compound" CRS will be associated with the coordinate system
#'   of the GeoZarr array, the other options will be associated with the
#'   specific CRSs of the coordinate system. In the `spatial` convention there
#'   can only be 1 CRS which must be of type "compound" or "spatial" and which
#'   is registered at the root of the "attributes" of the GeoZarr array.
#' @param ... Optional argument specific to the conventions. Currently supported
#'   arguments are "external_group": the path to the group, relative to the
#'   location of the array, that stores any external arrays with coordinate
#'   values, default is ".." (the same group as the array); "geolocation_group":
#'   the path to the group, relative to the location of the array, where
#'   geolocation data set with `CoordinateSystem$set_geolocation()` is to be
#'   stored, default is the value of "external_group"; and "registration": the
#'   registration point of the array for use with the "spatial" convention,
#'   default is "pixel". The groups for external arrays must exist when the
#'   arrays are written.
#' @return A `list` with the metadata updated with convention attributes.
#' @export
#' @examples
#' ab <- zarr::array_builder$new()
#' ab$data_type <- "int32"
#' ab$shape <- c(1000L, 20L)
#'
#' crd1 <- CoordinatesPacked$new("X_coordinates", "EAST", "m", c(0, 1000), 1000L)
#' ax1 <- CoordinateSystemAxis$new("Axis1", "X", crd1)
#' crd2 <- CoordinatesPacked$new("Y_coordinates", "NORTH", "m", c(0, 1000), 20L)
#' ax2 <- CoordinateSystemAxis$new("Axis2", "Y", crd2)
#'
#' cs <- CoordinateSystem$new("CS", list(Axis1 = ax1, Axis2 = ax2))
#'
#' crs <- list(spatial = list(code = "EPSG:4326"))
#'
#' set_convention(ab$metadata(), cs, crs)
set_convention <- function(metadata, coord_sys, crs = NULL, ...) {
  meta <- metadata
  atts <- meta$attributes %||% list()
  axes <- coord_sys$axes
  additional <- list(...)

  # Drop any existing information
  meta$dimension_names <- NULL
  atts$zarr_conventions <- NULL
  if (length(atts)) {
    atts <- atts[!startsWith(names(atts), 'spatial:')] # Drop any old spatial elements
    atts <- atts[!startsWith(names(atts), 'proj:')]    # Drop any old proj elements
    atts$cs <- NULL # Remove any previous cs information
    atts$geolocation <- NULL
  }
  geo <- .geolocation_refs(coord_sys, additional$geolocation_group %||% additional$external_group %||% '..')

  # dimension_names, axes associated with dimensions only
  axis_names <- vapply(axes, function(ax) ax$name, character(1L), USE.NAMES = FALSE)
  meta <- append(meta, list(dimension_names = axis_names[1L:length(meta$shape)]))

  # Axis abbreviation
  ax_abbr <- vapply(axes, function(ax) ax$abbreviation, FUN.VALUE = character(1), USE.NAMES = FALSE)
  ax_abbr <- toupper(ax_abbr)
  ax_abbr[which(!ax_abbr %in% c('X', 'Y', 'Z', 'T', 'OTHER'))] <- 'OTHER'
  X_axis <- which(ax_abbr == 'X')
  Y_axis <- which(ax_abbr == 'Y')
  if (!length(X_axis) && !length(Y_axis))
    stop('Cannot convert to GeoZarr: No X and/or Y axes found', call. = FALSE)

  # Set GeoZarr convention attributes
  if (length(X_axis) && length(Y_axis) && length(ax_abbr) <= 3L &&
      !('Z' %in% ax_abbr) && !('T' %in% ax_abbr) &&
      inherits(axes[[X_axis]]$coordinates, 'CoordinatesPacked') && # == numeric & regular
      inherits(axes[[Y_axis]]$coordinates, 'CoordinatesPacked') &&
      axes[[Y_axis]]$coordinates$raw[2L] < 0) {                    # == Y values descending
    # spatial convention
    # X + Y, optionally a band, no others, and X + Y coordinates are numeric and regular
    spatial <- zarr_conv_spatial$new()
    atts <- spatial$register(atts)
    spatial$dimensions <- c(axes[[Y_axis]]$name, axes[[X_axis]]$name)

    registration <- additional$registration %||% 'pixel'
    x <- axes[[X_axis]]$coordinates$raw
    y <- axes[[Y_axis]]$coordinates$raw
    if (registration == 'pixel') {
      x[1L] <- x[1L] - x[2L] * 0.5
      y[1L] <- y[1L] - y[2L] * 0.5
    }
    spatial$set_coordinates(shape = c(axes[[X_axis]]$length, axes[[Y_axis]]$length),
                            x = x, y = y, registration = registration)
    atts <- c(atts, spatial$as_list())

    if (!is.null(crs)) {
      # One CRS for the X/Y plane: the planar CRS, else a compound CRS (which
      # for these axes describes nothing more)
      p <- if (is.list(crs) && all(names(crs) %in% c('compound', 'spatial')))
        crs$spatial %||% crs$compound
      if (length(p) && all(names(p) %in% c('code', 'wkt2', 'projjson'))) {
        proj <- zarr_conv_proj$new(p)
        atts <- proj$register(atts)
        atts <- c(atts, proj$as_list())
      } else
        stop('Argument `crs` when provided must be a `list` with formatted CRS elements', call. = FALSE)    }

    if (!is.null(geo)) {
      atts <- geo$register(atts)
      atts$geolocation <- geo$as_list()
    }
  } else {
    # cs convention
    cs_conv <- zarr_convention_cs$new()
    atts    <- cs_conv$register(atts)

    has_external <- FALSE
    # Encode one set of coordinates. External arrays are named after the set
    # name `ext`, with suffix `_bounds` for the boundary values. The actual
    # writing to the external arrays should be done in the calling code.
    coords_def <- function(crd, ext, name = NULL) {
      # Values
      values <- crd$raw

      packed <- if (inherits(crd, 'CoordinatesTime')) {
        # Time coordinates are always held in unpacked form so must check if they are regular
        if (.is_regular(values)) {
          values <- c(values[1L], values[2L] - values[1L])
          TRUE
        } else FALSE
      } else inherits(crd, 'CoordinatesPacked')

      values_def <- if (packed)
        cs_conv$values_regular(values[1L], values[2L])
      else if (crd$length <= GeoZarr.options$max_explicit)
        cs_conv$values_explicit(values)
      else {
        has_external <<- TRUE
        cs_conv$values_external(paste0(additional$external_group %||% '..', '/', ext))
      }

      # Boundary values
      bnds <- crd$bounds_raw
      bnds_def <- if (is.vector(bnds))
        cs_conv$boundaries_regular(bnds[1L], bnds[2L])
      else if (is.matrix(bnds))
        cs_conv$values_external(paste0(additional$external_group %||% '..', '/', paste0(ext, '_bounds')))
      else NULL

      # Time
      time_def <- if (inherits(crd, 'CoordinatesTime')) {
        def <- strsplit(crd$time$calendar$definition, ' ', fixed = TRUE)[[1L]]
        cs_conv$time(unit = def[1L], epoch = def[3L], calendar = crd$time$calendar$name,
                     climatology = crd$climatology)
      } else NULL

      # Attributes of inlined coordinates; those of external coordinates go
      # with the external array
      crd_atts <- crd$attributes
      crd_atts <- if (is.null(values_def$external) && length(crd_atts)) crd_atts

      # Direction and unit for numeric coordinates only
      is_string <- inherits(crd, 'CoordinatesString')
      cs_conv$coordinates(values_def, name = name,
                          direction = if (!is_string) crd$direction,
                          unit = if (!is_string) .degree_unit(crd$unit),
                          boundaries = bnds_def, time = time_def,
                          attributes = crd_atts)
    }

    has_external <- FALSE
    axis_defs <- lapply(axes, function(ax) {
      # All sets of coordinates of the axis, in the order of
      # `coordinates_list` (which `write_external_coordinates()` relies on).
      # The first set keeps the axis name for its external arrays; the other
      # sets use their own name, which is then also recorded as the name of
      # the set.
      crds <- .cs_coordinate_sets(ax)
      multi <- length(crds) > 1L
      defs <- lapply(seq_along(crds), function(k)
        coords_def(crds[[k]], if (k == 1L) ax$name else crds[[k]]$name,
                   if (multi) crds[[k]]$name))

      # An ordinal axis has no coordinates; the abbreviation only for X, Y, Z, T
      abbr <- toupper(ax$abbreviation)
      cs_conv$axis(if (length(defs)) defs,
                   abbreviation = if (abbr %in% c('X', 'Y', 'Z', 'T')) abbr)
    })

    # Do we need the ref convention?
    if (has_external) {
      ref_conv <- zarr::zarr_convention_ref$new()
      atts <- ref_conv$register(atts)
    }

    if (!is.null(geo))
      atts <- geo$register(atts)

    # Group axes into separate CRS objects by axis category
    if (is.null(crs)) {
      cs_conv$add_crs(axes = axis_defs[c(X_axis, Y_axis)], type = 'planar', geolocation = geo)
      cs_conv$add_crs(axes = axis_defs[which(ax_abbr == 'Z')], type = 'vertical')
      cs_conv$add_crs(axes = axis_defs[which(ax_abbr == 'T')], type = 'temporal')
      cs_conv$add_crs(axes = axis_defs[which(ax_abbr == 'OTHER')])
    } else {
      make_proj <- function(type) {
        conv <- zarr_conv_proj$new(type)
        atts <<- conv$register(atts)
        conv
      }

      proj <- if (is.null(crs$spatial)) NULL else make_proj(crs$spatial)
      cs_conv$add_crs(axes = axis_defs[c(X_axis, Y_axis)], type = 'planar', id = proj, geolocation = geo)
      proj <- if (is.null(crs$vertical)) NULL else make_proj(crs$vertical)
      cs_conv$add_crs(axes = axis_defs[which(ax_abbr == 'Z')], type = 'vertical', id = proj)
      proj <- if (is.null(crs$temporal)) NULL else make_proj(crs$temporal)
      cs_conv$add_crs(axes = axis_defs[which(ax_abbr == 'T')], type = 'temporal', id = proj)
      cs_conv$add_crs(axes = axis_defs[which(ax_abbr == 'OTHER')])

      if (!is.null(crs$compound)) {
        proj <- make_proj(crs$compound)
        cs_conv$cs_crs <- proj
      }
    }

    atts <- c(list(cs = cs_conv$as_list()), atts)
  }

  meta$attributes <- NULL # Remove any previous attributes
  meta$attributes <- atts
  meta
}

# The geolocation of coordinate system `cs` as a `zarr_convention_geolocation`
# instance, or NULL. Geolocation data that has not yet been written is
# referenced in group `group`, a path relative to the array.
.geolocation_refs <- function(cs, group) {
  data <- cs$geolocation_data
  if (!length(data)) return(cs$geolocation)

  refs <- if (is.null(cs$geolocation)) list() else cs$geolocation$as_list()
  for (kind in names(data)) {
    d <- data[[kind]]
    crd <- function(c) {
      out <- list(values = list(ref = list(node = paste0(group, '/', c$name))))
      if (!is.null(c$bounds)) out$boundaries <- list(ref = list(node = paste0(group, '/', c$bounds$name)))
      out
    }
    refs[[kind]] <- list(x = crd(d$x), y = crd(d$y))
    if (!is.null(d$id)) refs[[kind]]$id <- d$id$as_list()
  }
  zarr_convention_geolocation$new(refs)
}

# The sets of coordinates of axis `ax` that are recorded in the cs convention:
# all but ordinal sets, which are implied by an axis without coordinates.
.cs_coordinate_sets <- function(ax) {
  crds <- ax$coordinates_list
  crds[!vapply(crds, inherits, logical(1L), 'CoordinatesOrdinal')]
}
