#' Convert an R object into a GeoZarr array
#'
#' This function creates a GeoZarr object from an R matrix or array. A GeoZarr
#' object is like a Zarr object but with special attributes to establish a
#' coordinate system. Default settings will be taken from the R object (data
#' type, shape). Data is chunked into chunks of length 100 (or less if the array
#' is smaller) and compressed.
#'
#' Depending on the properties of the R object, the GeoZarr object may use the
#' "spatial" or "cs" convention for encoding. The "spatial" encoding is the most
#' compact and it will be used for R objects that have at least X and Y
#' dimensions, identified by the names set on the dimensions, and an optional
#' third axis which is typically an image band or a discrete (class) axis -- the
#' third axis may not represent height/depth (Z) or time (T). While the
#' "spatial" convention does work on Zarr arrays with more dimensions, there is
#' no mechanism to attach coordinates to any additional axes. The coordinates
#' must be numeric and regularly spaced and the Y coordinates must be
#' decreasing. In other words, the "spatial" convention will be used for imagery
#' style, north-up arrays with a coordinate system tied to the top-left corner
#' of the array space. For all other cases the "cs" convention will be used.
#'
#' If the coordinates along the axes (the `dimnames` of the R object) are not
#' regularly spaced, secondary Zarr arrays will be created in the same group as
#' the main Zarr array with the axis coordinates, if the length of the axis is
#' longer than the option `GeoZarr.options$max_explicit` -- shorter sets of
#' coordinates are stored in the Zarr array `cs` attributes.
#'
#' Any time coordinates will be converted to a `CFtime` format with a reference
#' of "days since 1970-01-01", compatible with the standard system clock.
#'
#' For more exacting requirements, you should manually construct the GeoZarr
#' object from R objects.
#' @param x The R object to convert. Must be a matrix or array of a numeric or
#'   logical type.
#' @param name Optional. The name of the GeoZarr array to be created. If
#'   omitted, an array will be created at the root of the Zarr store.
#' @param location Optional. If supplied, either an existing [zarr_group] in a
#'   [zarr] object, or a character string giving the location on a local file
#'   system where to persist the data. If the argument is a `zarr_group`,
#'   argument `name` must be provided. If the argument gives the location for a
#'   new Zarr store then the location must be writable by the calling code. As
#'   per the Zarr specification, it is recommended to use a location that ends
#'   in ".zarr" when providing a location for a new store. If the `location`
#'   argument is not given, a `zarr` object is created in memory.
#' @param registration Optional, for the "spatial" convention only. Either
#'   "pixel" (the default) or "node". Pixel registration records the coordinates
#'   of the upper-left corner of each grid cell. Node registration records the
#'   centers of grid cells. In both cases the elements in the array are assumed
#'   to represent an area and the coordinate is located in the center of the
#'   grid cell.
#' @return The new `geozarr_array`.
#' @docType methods
#' @export
#' @examples
#' x <- array(1:400, c(5, 20, 4))
#' dimnames(x) <- list(x = 100000 + 0:4 * 10000, y = 19:0 * 5000, cls = letters[1:4])
#' arr <- as_geozarr(x, "my_data")
#' arr
as_geozarr <- function(x, name = NULL, location = NULL, registration = 'pixel') {
  if (is.null(coordinates <- dimnames(x)))
    stop('Can only convert a matrix or array to a GeoZarr object when dimnames are set', call. = FALSE)

  # Check that required attributes and dimnames are set
  axis_names <- names(coordinates)
  axes <- lapply(axis_names, function(nm) {
    # Abbreviation
    abbr <- unname(.common_axis_abbr[tolower(nm)])
    if (is.na(abbr)) abbr <- 'OTHER'

    # Values -> coordinates -> axis
    v <- suppressWarnings(as.numeric(coordinates[[nm]]))
    crds <- if (any(is.na(v))) .make_coordinate_values(coordinates[[nm]])
            else .make_coordinate_values(v)
    coords <- switch(crds$mode,
      'integer' = ,
      'double' = {
        if (!is.null(crds$length))
          CoordinatesPacked$new(name = paste0(nm, '_coordinates'),
                                direction = 'OTHER', unit = '-', values = crds$values, length = crds$length)
        else
          CoordinatesIrregular$new(name = paste0(nm, '_coordinates'),
                                 direction = 'OTHER', unit = '-', values = crds$values)
      },
      'character' = {
        if (!requireNamespace('CFtime', quietly = TRUE))
          stop('You must install package `CFtime` for this functionality', call. = FALSE)
        t <- try(CFtime::CFtime('days since 1970-01-01', 'proleptic_gregorian', crds$values), silent = TRUE)
        if (inherits(t, 'try-error'))
          # String axis
          CoordinatesString$new(name = paste0(nm, '_coordinates'),
                                direction = 'OTHER', unit = '-', values = crds$values)
        else {
          # Time axis
          off <- t$offsets
          dir <- if (length(crds$values) == 1L) 'OTHER'
                 else if (off[2L] > off[1L]) 'FUTURE'
                 else 'PAST'
          CoordinatesTime$new(name = paste0(nm, '_coordinates'), direction = dir,
                              unit = 'days', epoch = '1970-01-01', values = off)
        }
      }
    )
    CoordinateSystemAxis$new(nm, abbr, coords)
  })
  names(axes) <- vapply(axes, function(ax) ax$name, FUN.VALUE = character(1), USE.NAMES = FALSE)
  cs <- CoordinateSystem$new('coordinate_system', axes)

  ax_abbr <- vapply(axes, function(ax) ax$abbreviation, FUN.VALUE = character(1), USE.NAMES = FALSE)
  if (anyDuplicated(ax_abbr) > 0L)
    stop('Duplicate axes detected', call. = FALSE)

  # Build the array metadata from x
  ab <- zarr::array_builder$new()
  ab$data_type_from_storage.mode <- storage.mode(x)
  d <- dim(x) %||% length(x)
  ab$shape <- d
  ab$chunk_shape <- zarr::optimal_chunking(d)
  if (prod(d) > zarr::zarr_options('min_compress'))
    ab$add_codec('blosc', list(clevel = 6L))

  dimnames(x) <- NULL
  .create_gza(ab$metadata(), cs, x, name, location, registration = registration)
}

#' Create a new GeoZarr array
#'
#' @description This function creates a new GeoZarr array in an existing Zarr
#'   store. Only the structure of the array will be created; data and other
#'   properties like attributes have to be added through additional method
#'   calls. This function is particularly well suited to creating an array that
#'   mimics the structure of a netCDF data variable.
#' @details The `axes` argument provides all the details of the coordinate
#'   system of the new array in a compound `list`. The elements in the list are
#'   each a `list`, named after the names of the axes. The number of axes listed
#'   in the top-level list determines the rank of the new array: its number of
#'   dimensions. The order of the dimensions in the array that will be created
#'   is the same as the order of the axes in this argument. The sub-lists are
#'   structured as follows:
#'   * `coordinates`: A vector of coordinate values. The length of the vector
#'   becomes the length of the corresponding dimension in the array.
#'   * `boundaries`: Optional. For boundaries that are regular, meaning that the
#'   lower offset \eqn{(-\infty, 0)}{(-Inf, 0)} for each coordinate is constant and the
#'   same for the higher offset \eqn{(0, \infty)}{(0, Inf)}, then a vector of the lower
#'   and higher offset, in that order, may be supplied. Otherwise a matrix has
#'   to be supplied with as many columns as there are coordinates and the lower
#'   offsets in row 1 and the higher offsets in row 2.
#'   * `abbreviation`: A character from the set `(X, Y, Z, T)`. These values
#'   indicate the spatio-temporal dimensions of the array. If omitted, an empty
#'   string or a space character the axis will have no spatio-temporal meaning,
#'   such as for a categorical axis. Note that both "X" and "Y" must be present
#'   in the set of axes. Abbreviations may not be duplicated across axes.
#'   * `direction`: The identifier of the direction of increasing coordinate
#'   values of the axis. Its value must be present in the `AxisDirection` object
#'   in this package. If omitted, the direction will be inferred from the
#'   `abbreviation` and `coordinates` fields of the axis, which is usually
#'   correct.
#'   * `unit`: The unit-of-measure of the coordinate values. While not
#'   mandatory, it is highly recommended to include this information. For a
#'   temporal axis the acceptable values are "second", "minute", "hour", "day"
#'   and "year", as well as the abbreviation or plural version thereof; if
#'   omitted, "day" is used. When temporal coordinates are specific as numeric
#'   offsets, this field is required.
#'   * `calendar`: Temporal axis only. The name of the calendar to use. This
#'   package supports all calendars of the [CF Metadata
#'   Conventions](https://cfconventions.org/cf-conventions/cf-conventions.html#time-coordinate),
#'   including the "model" calendars and leap seconds in the "utc" calendar. If
#'   omitted, "proleptic_gregorian" is used, which is almost identical to the
#'   common calendar used by regular R date-time functions. When temporal
#'   coordinates are specific as numeric offsets, this field is required.
#'   * `epoch`: Temporal axis only. The starting point from which time
#'   coordinates are calculated. Must be specified in ISO 8601 format, but with
#'   support for model calendars. If omitted, "1970-01-01" is used, as in
#'   regular R date-time functions. When temporal coordinates are specific as
#'   numeric offsets, this field is required.
#'   * `climatology`: Temporal axis only. `TRUE` when the coordinates are
#'   climatological times (CF Metadata Conventions, section 7.4), in which case
#'   `boundaries` must be given with the start of the first and the end of the
#'   last sub-interval of the climatological period. If omitted, `FALSE`.
#'   * `chunk_weight`: Optional chunking weight of this axis. Higher values lead
#'   to less fragmentation of the axis into separate chunks compared to lower
#'   values. If omitted, it is set to 1 for this axis. Typical values are in the
#'   range of 1 - 3.
#'   * `attributes`: Optional named `list` with the attributes of the
#'   coordinates of this axis, such as "long_name" or "standard_name". They are
#'   stored with the coordinates in the `cs` attributes of the array or, for
#'   external coordinates, with the external array. The attributes are only used
#'   with the "cs" convention. An error is thrown if the value is not a named
#'   `list`.
#'
#'   The top-level list may have an additional element called `.convention` that
#'   can hold additional information specific to the convention used for
#'   encoding of the array metadata; see below for details.
#'
#'   Depending on the details of the `coordinates` argument, the GeoZarr object
#'   may use the "spatial" or "cs" convention for encoding.
#'
#'   **"spatial" convention:** The "spatial" convention
#'   encoding is the most compact and it will be used for arrays that have X and
#'   Y axes and an optional third axis which is typically an image band or a
#'   discrete (class) axis -- the third axis may not represent height/depth (Z)
#'   or time (T). While the "spatial" convention does work on Zarr arrays with
#'   more dimensions, it has no mechanism to attach coordinates to any axes
#'   other than X and Y. The X and Y coordinates must be numeric and regularly
#'   spaced and the Y coordinate values must be decreasing. In other words, the
#'   "spatial" convention will be used for imagery style, north-up arrays with a
#'   coordinate system tied to the top-left corner of the array space. The
#'   `axis` sub-list only requires the `coordinates` and `abbreviation` fields
#'   for each of the axes; `chunk_weight` will be used when specified, all other
#'   fields are ignored.
#'
#'   No attributes will be assigned to the axes given that the "spatial"convention has no support for that.
#'
#'   If a `.convention` element is present in the top-level `axes` list then it
#'   is searched for a `registration` member. Its value is a character string
#'   with a value of "node" or "pixel". If omitted, a value of "pixel" is used.
#'   Pixel registration records the coordinates of the upper-left corner of each
#'   grid cell. Node registration records the centers of grid cells. In both
#'   cases the elements in the array are assumed to represent an area and the
#'   coordinate is located in the center of the grid cell.
#'
#'   An axis without coordinate values, such as a netCDF dimension without a
#'   coordinate variable, is given by a `length` field instead of
#'   `coordinates`. It is an ordinal axis, a sequence `0..n-1`, which has no
#'   coordinates in the "cs" convention. An error is thrown when an axis has
#'   neither `coordinates` nor a positive `length`.
#'
#'   **"cs" convention:** The "cs" convention is used for all cases where the
#'   "spatial" convention does not apply. All fields for the `axis` sub-lists in
#'   the `axes` argument are interpreted.
#'
#'   If the coordinates along an axis are not regularly spaced, a secondary Zarr
#'   array will be created to hold the coordinate values. By default the
#'   secondary array will be stored in the same group as the main array or
#'   another existing group may be indicated. If the length of the axis is no
#'   more than the option `GeoZarr.options$max_explicit` its coordinates are
#'   stored in the array `cs` attributes.
#'
#'   Any time coordinates will be converted to a `CFtime` format with a
#'   user-defined epoch and calendar, or default values can be used to align
#'   with the common calendar. Time coordinates may be specified as a character
#'   vector with coordinates in ISO 8601 format, or as a numeric vector of
#'   offsets from an epoch. In this latter case, the vector may not be packed
#'   and the fields "unit", "calendar" and "epoch" must be given for the
#'   temporal axis. Boundary values may be set around numerical coordinates
#'   (both spatial and temporal).
#'
#'   If a `.convention` element is present in the top-level `axes` list then it
#'   is searched for a `coordinate_group` member. Its value is a character
#'   string giving the relative path from the newly created array to the group
#'   where external coordinate arrays are to be stored. That group must already
#'   exist. If omitted, a value of ".." is used, meaning that any external
#'   coordinate arrays are placed in the same group as the new array.
#' @param name The name of the GeoZarr array to be created.
#' @param location A [zarr_group] instance. The new array will be created in
#'   this group, with the indicated `name`.
#' @param axes A named `list` with the axis information for the array. For every
#'   element in the list an axis will be created in the array with a length that
#'   equals the number of coordinates contained in the list element. See the
#'   Details section and the example for the formatting details of the list.
#' @param data_type Character. The Zarr data type for the array.
#' @param fill_value Optional. The sentinel value used to indicate parts of the
#'   array that do not have data assigned. The value of this argument must agree
#'   with the `data_type`. If not provided a default value will be used that is
#'   specific to the `data_type`.
#' @param crs Optional. A `list` with one or more CRS definitions, in the
#'   format of the `crs` argument of [set_convention()]: named elements can be
#'   "compound", "spatial", "vertical" or "temporal", each a `list` with one or
#'   more of the elements "code", "wkt2" or "projjson". An error is thrown if
#'   the argument is not correctly formatted. By default no CRS is set.
#' @return The new `geozarr_array` instance.
#' @docType methods
#' @export
#' @examples
#' \dontshow{old_cli <- zarr::zarr_options("use_cli"); zarr::zarr_options("use_cli", FALSE)}
#' z <- create_zarr()
#' grp <- z$add_group("/", "my_data_group")
#' ext <- z$add_group("/", "coords")
#' gza <- create_geozarr_array(name = "my_data_array", location = grp,
#'                             data_type = "float32", fill_value = -9e12,
#'                             axes = list(
#'          longitude   = list(coordinates = seq(from = -175, to = 175, by = 10),
#'                             boundaries = rbind(seq(from = -180, to = 170, by = 10),
#'                                                seq(from = -170, to = 180, by = 10)),
#'                             abbreviation = "X",
#'                             unit = "degree",
#'                             attributes = list(long_name = "longitude",
#'                                              standard_name = "Longitude")),
#'          latitude    = list(coordinates = c(-90, -75, -60, -50, -40, -30, -20, -10,
#'                                             0, 10, 20, 30, 40, 50, 60, 75, 90),
#'                             abbreviation = "Y",
#'                             unit = "degree",
#'                             attributes = list(long_name = "latitude",
#'                                               standard_name = "Latitude")),
#'          time        = list(coordinates = sprintf("2026-%02d-%02d",
#'                                                   rep(1:12, each = 30),
#'                                                   rep(1:30, times = 12)),
#'                             abbreviation = "T",
#'                             unit = "day",
#'                             calendar = "360_day",
#'                             epoch = "1850-01-01",
#'                             chunk_weight = 1.5),
#'          .convention = list(coordinate_group = "../../coords")
#'          )
#'        )
#' z$hierarchy()
#' gza
#' \dontshow{if (!is.null(old_cli)) zarr::zarr_options("use_cli", old_cli)}
create_geozarr_array <- function(name, location, axes, data_type, fill_value, crs = NULL) {
  if (!inherits(location, 'zarr_group'))
    stop('Argument "location" must be a zarr_group instance', call. = FALSE)
  if (!is.list(axes))
    stop('Argument "axes" must be a list with axis descriptions', call. = FALSE)

  # Get .convention, then delete the element
  conv <- axes$.convention
  axes$.convention <- NULL

  axis_names <- names(axes)
  if (is.null(axis_names) || any(!nzchar(axis_names)))
    stop('Argument "axes" must have named elements for each of the axes', call. = FALSE)

  # Chunk weights
  chunking <- vapply(axes, function(ax) ax$chunk_weight %||% 1, numeric(1L), USE.NAMES = FALSE)

  # Build the coordinate system
  ax <- lapply(seq_along(axes), function(i) {
    nm <- axis_names[i]

    # Abbreviation
    abbr <- axes[[i]]$abbreviation
    if (is.null(abbr) || !nzchar(abbr) || abbr == ' ') {
      abbr <- unname(.common_axis_abbr[tolower(nm)])
      abbr <- if (is.na(abbr)) 'OTHER' else toupper(abbr)
    }
    if (!abbr %in% c('X', 'Y', 'Z', 'T', 'OTHER'))
      stop('Bad abbreviation for axis "', nm, '"', call. = FALSE)

    # Direction
    # The direction is that of the axis, also when it has a single coordinate
    dir <- axes[[i]]$direction
    if (is.null(dir))
      dir <- unname(c('X' = 'EAST', 'Y' = 'NORTH', 'Z' = 'UP', 'T' = 'FUTURE', 'OTHER' = 'OTHER')[abbr])

    # Attributes
    atts <- axes[[i]]$attributes %||% list()
    if (!is.list(atts) || is.data.frame(atts) || (length(atts) && (is.null(names(atts)) || any(!nzchar(names(atts))))))
      stop('The attributes of axis "', nm, '" must be a named list', call. = FALSE)

    # Units, calendar, epoch
    unit <- axes[[i]]$unit
    calendar <- axes[[i]]$calendar
    epoch <- axes[[i]]$epoch

    # Coordinate values
    crds <- axes[[i]]$coordinates
    if (is.null(crds)) {
      # An ordinal axis, defined by its length only
      len <- axes[[i]]$length
      if (!is.numeric(len) || length(len) != 1L || is.na(len) || len < 1)
        stop('Axis "', nm, '" must have `coordinates` or a positive `length`', call. = FALSE)
      coords <- CoordinatesOrdinal$new(name = paste0(nm, '_coordinates'), direction = 'OTHER',
                                       length = as.integer(len), attributes = atts)
    } else if (!is.null(unit) && !is.null(calendar) && !is.null(epoch) && is.numeric(crds)) {
      # Catch numeric time early on so that regular coordinates do not get packed
      coords <- CoordinatesTime$new(name = paste0(nm, '_coordinates'), direction = dir,
                                    unit = unit, epoch = epoch, calendar = calendar,
                                    values = crds, bounds = axes[[i]]$boundaries, attributes = atts,
                                    climatology = isTRUE(axes[[i]]$climatology))
    } else {
      crds <- .make_coordinate_values(crds)
      coords <- switch(crds$mode,
        'integer' = ,
        'double' = {
          if (!is.null(crds$length))
            CoordinatesPacked$new(name = paste0(nm, '_coordinates'), direction = dir,
                                  unit = unit %||% '-', values = crds$values,
                                  length = crds$length, bounds = axes[[i]]$boundaries, attributes = atts)
          else {
            CoordinatesIrregular$new(name = paste0(nm, '_coordinates'), direction = dir,
                                   unit = unit %||% '-', values = crds$values,
                                   bounds = axes[[i]]$boundaries, attributes = atts)
          }
        },
        'character' = {
          if (!requireNamespace('CFtime', quietly = TRUE))
            stop('You must install package `CFtime` for this functionality', call. = FALSE)
          epoch <- epoch %||% '1970-01-01'
          calendar <- calendar %||% 'proleptic_gregorian'
          unit_time <- if (is.null(unit) || unit == '-') 'days' else unit
          t <- try(CFtime::CFTime$new(paste(unit_time, 'since', epoch), calendar, crds$values), silent = TRUE)
          if (inherits(t, 'try-error'))
            # String axis
            CoordinatesString$new(name = paste0(nm, '_coordinates'), direction = dir,
                                  unit = '-', values = crds$values, attributes = atts)
          else
            # Time axis
            CoordinatesTime$new(name = paste0(nm, '_coordinates'), direction = dir,
                                unit = unit_time, epoch = epoch, calendar = calendar,
                                values = t$offsets, bounds = axes[[i]]$boundaries, attributes = atts,
                                climatology = isTRUE(axes[[i]]$climatology))
        }
      )
    }
    CoordinateSystemAxis$new(nm, abbr, coords)
  })
  names(ax) <- axis_names
  shp <- vapply(ax, function(x) x$length, integer(1L), USE.NAMES = FALSE)
  cs <- CoordinateSystem$new('coordinate_system', ax)

  ax_abbr <- vapply(ax, function(x) x$abbreviation, FUN.VALUE = character(1), USE.NAMES = FALSE)
  if (anyDuplicated(ax_abbr) > 0L)
    stop('Duplicate axis abbreviations detected', call. = FALSE)

  # Make the geozarr array
  ab <- zarr::define_array(data_type, shp)
  if (!missing(fill_value))
    ab$fill_value <- fill_value
  ab$chunk_shape <- zarr::optimal_chunking(shp, chunking)
  meta <- set_convention(ab$metadata(), cs, crs = crs, external_group = conv$coordinate_group %||% '..',
                         registration = conv$registration %||% 'pixel')
  gza <- geozarr_array$new(name, meta, location, cs)
  gza$write_external_coordinates()
  gza
}

