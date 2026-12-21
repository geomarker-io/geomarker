#' Extract annual AlphaEarth satellite embeddings
#'
#' Extracts the 64-dimensional AlphaEarth Foundations Satellite Embedding V1
#' at S2 cell centers. The Source Cooperative distribution covers calendar
#' years 2017 through 2025 at 10 m resolution over land and shallow water.
#'
#' The first request downloads the published GeoPackage index (about 514 MiB).
#' Each intersecting tile is downloaded in full and retained under
#' `stow/get_alphaearth_data` in geomarker's user data directory. Compressed
#' tiles vary in size and can occupy several GiB each. Disk use increases with
#' the number of tiles and years. Set `R_GEOMARKER_NO_DOWNLOAD` to use existing
#' managed files offline. Use `overwrite = TRUE` to refresh the index and the
#' selected tiles, for example when a new year is published.
#'
#' Point values are decoded from signed 8-bit integers and retain their
#' quantized magnitudes. For buffers, decoded vectors are weighted by their
#' pixel intersection areas in native UTM coordinates. The weighted mean is
#' normalized to unit length. Masked pixels contribute no area. Published
#' footprints are clipped at UTM zone boundaries. Where footprints overlap,
#' the first tile in source path order owns the shared area. A point with
#' multiple candidate tiles uses the first unmasked pixel in that order.
#'
#' The AlphaEarth Foundations Satellite Embedding dataset is produced by
#' Google and Google DeepMind. The dataset is licensed under
#' [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).
#' See the [Google data guide](https://developers.google.com/earth-engine/guides/aef_on_gcs_readme)
#' and [Source Cooperative distribution](https://source.coop/tge-labs/aef).
#'
#' @param x an `s2cd` vector (see [s2cd()]).
#' @param buffer a single finite, nonnegative distance in meters. Zero selects
#'   the containing pixel. A positive distance summarizes a circular buffer.
#' @param ... passed to [stow::stow()]. Geomarker fixes `package` and `subdir`
#'   and sets `etag = FALSE` so managed files can be reused without a network
#'   request.
#' @return A list in input order, named by S2 cell token. Each numeric matrix
#'   has one row per distinct requested calendar year in chronological order,
#'   with years as row names and columns `A00` through `A63`. Unavailable years,
#'   uncovered or masked locations, empty buffers and zero-length mean vectors
#'   yield all-`NA_real_` rows. A location with no dates has a zero-row matrix.
#' @export
#' @examples
#' local({
#'   withr::local_envvar(
#'     R_USER_DATA_DIR = system.file("gmrkr--8841", package = "geomarker"),
#'     R_GEOMARKER_NO_DOWNLOAD = "true"
#'   )
#'   # The bundled patches contain synthetic embeddings for these two locations.
#'   embeddings <- get_alphaearth_data(s2cd_example(), quiet = TRUE)
#'   print(embeddings[[1]][, 1:4, drop = FALSE])
#' })
get_alphaearth_data <- function(x, buffer = 0, ...) {
  stopifnot(
    "x must be a s2_cell_dates vector" = is_s2cd(x),
    "buffer must be a single finite, nonnegative number" = is.numeric(buffer) &&
      length(buffer) == 1L &&
      is.finite(buffer) &&
      buffer >= 0
  )

  cells <- s2cd_s2_cell(x)
  tokens <- as.character(cells)
  locations <- cells[!duplicated(tokens)]
  date_years <- lapply(s2cd_dates(x), \(dates) unique(format(dates, "%Y")))
  requests <- data.frame(
    location = rep(match(tokens, unique(tokens)), lengths(date_years)),
    year = as.integer(unlist(date_years, use.names = FALSE))
  )
  unique_requests <- unique(requests)
  values <- alphaearth_matrix(nrow(unique_requests))
  available <- which(unique_requests$year >= 2017L)
  if (length(available)) {
    check_installed("sf", "to read the AlphaEarth tile index.")
    check_installed("terra", "to extract AlphaEarth data.")
    points <- s2_cell_to_vect(locations)
    areas <- if (buffer == 0) {
      points
    } else {
      terra::buffer(points, buffer, quadsegs = 30)
    }
    regions <- sf::st_as_s2(sf::st_as_sf(areas), rebuild = TRUE)
    needed <- unique_requests[available, , drop = FALSE]
    tiles <- alphaearth_find_tiles(regions[needed$location], needed$year, ...)
    values[available, ] <- alphaearth_extract(
      points,
      needed$location,
      regions,
      tiles,
      buffer,
      ...
    )
  }

  request_ids <- vctrs::vec_match(requests, unique_requests)
  rows <- split(request_ids, rep(seq_along(cells), lengths(date_years)))
  out <- lapply(seq_along(cells), \(i) {
    result <- values[rows[[as.character(i)]], , drop = FALSE]
    rownames(result) <- date_years[[i]]
    result
  })
  stats::setNames(out, tokens)
}

alphaearth_bands <- sprintf("A%02d", 0:63)
alphaearth_base_url <- "https://data.source.coop/tge-labs/aef/v1/annual/"
alphaearth_index_url <- paste0(alphaearth_base_url, "aef_index.gpkg")
alphaearth_index_layer <- "aef_index_updated"
alphaearth_subdir <- "get_alphaearth_data"

alphaearth_matrix <- function(n) {
  matrix(
    NA_real_,
    nrow = n,
    ncol = length(alphaearth_bands),
    dimnames = list(NULL, alphaearth_bands)
  )
}

alphaearth_stow <- function(url, ..., check, validate = NULL) {
  geomarker_stow(
    url,
    alphaearth_subdir,
    ...,
    .etag = FALSE,
    validate = function(path) {
      check(path)
      if (is.null(validate)) TRUE else validate(path)
    }
  )
}

alphaearth_read_index <- function(path, query) {
  sf::st_read(path, query = query, drivers = "GPKG", quiet = TRUE)
}

alphaearth_find_tiles <- function(regions, years, ...) {
  # A zero-ID row keeps GDAL's geometry column available when no tiles match.
  first <- paste0(
    "SELECT 0 AS request_id, path, crs, geom FROM ",
    alphaearth_index_layer,
    " LIMIT 1"
  )
  tree <- paste0("rtree_", alphaearth_index_layer, "_geom")
  index <- alphaearth_stow(alphaearth_index_url, ..., check = function(path) {
    alphaearth_read_index(
      path,
      paste0(
        "SELECT t.path, t.crs, t.year, t.geom FROM ",
        alphaearth_index_layer,
        " t JOIN ",
        tree,
        " r ON t.fid = r.id LIMIT 1"
      )
    )
  })

  bounds <- s2::s2_bounds_rect(regions)
  bounds$id <- seq_along(years)
  bounds$year <- years
  # S2 uses a wrapped longitude interval for regions that cross the date line.
  wrapped <- bounds$lng_lo > bounds$lng_hi
  west <- bounds[wrapped, ]
  west$lng_lo <- rep(-180, nrow(west))
  bounds$lng_hi[wrapped] <- 180
  bounds <- rbind(bounds, west)
  # The R-tree bounds the published vertices. Allow for the small curvature
  # between vertices before testing the actual spherical footprints below.
  boxes <- sprintf(
    "(%d,%d,%.10f,%.10f,%.10f,%.10f)",
    bounds$id,
    bounds$year,
    bounds$lng_lo - 0.001,
    bounds$lat_lo - 0.001,
    bounds$lng_hi + 0.001,
    bounds$lat_hi + 0.001
  )
  batches <- split(boxes, ceiling(seq_along(boxes) / 500L))
  candidates <- lapply(batches, \(batch) {
    query <- paste0(
      "WITH requests(id,year,west,south,east,north) AS (VALUES ",
      paste(batch, collapse = ","),
      ") ",
      "SELECT * FROM (",
      first,
      ") UNION ALL ",
      "SELECT DISTINCT q.id, t.path, t.crs, t.geom FROM requests q CROSS JOIN ",
      tree,
      " r CROSS JOIN ",
      alphaearth_index_layer,
      " t ",
      "WHERE r.minx <= q.east AND r.maxx >= q.west AND r.miny <= q.north ",
      "AND r.maxy >= q.south AND t.fid = r.id AND t.year = q.year"
    )
    found <- alphaearth_read_index(index, query)
    found[found$request_id > 0L, ]
  })
  nonempty <- vapply(candidates, nrow, integer(1)) > 0L
  tiles <- if (any(nonempty)) {
    do.call(rbind, candidates[nonempty])
  } else {
    candidates[[1L]]
  }
  tiles <- tiles[
    !duplicated(data.frame(id = tiles$request_id, path = tiles$path)),
  ]
  tiles <- tiles[order(tiles$path, method = "radix"), ]
  footprints <- sf::st_as_s2(tiles, rebuild = TRUE)
  intersects <- s2::s2_intersects(
    regions[tiles$request_id],
    footprints,
    options = s2::s2_options(model = "closed")
  )
  data.frame(
    id = tiles$request_id[intersects],
    path = tiles$path[intersects],
    crs = tiles$crs[intersects],
    footprint = I(footprints[intersects])
  )
}

alphaearth_tile_url <- function(path) {
  prefix <- "s3://us-west-2.opendata.source.coop/tge-labs/aef/v1/annual/"
  relative <- substring(path, nchar(prefix) + 1L)
  if (
    !startsWith(path, prefix) ||
      !grepl("^[0-9]{4}/[1-9][0-9]?[NS]/[A-Za-z0-9_-]+[.]tiff$", relative)
  ) {
    stop(
      "Unexpected AlphaEarth tile path in the published index: ",
      path,
      call. = FALSE
    )
  }
  paste0(alphaearth_base_url, relative)
}

alphaearth_open_tile <- function(path, crs) {
  # raw = TRUE also bypasses any GDAL scale and offset metadata.
  r <- terra::rast(path, drivers = "GTiff", raw = TRUE, guessCRS = FALSE)
  if (
    !identical(names(r), alphaearth_bands) ||
      !all(terra::datatype(r) %in% c("INT1S", "INT1U")) ||
      !all(abs(terra::res(r) - 10) < 1e-6) ||
      !terra::same.crs(r, crs)
  ) {
    stop("Unexpected AlphaEarth raster metadata: ", path, call. = FALSE)
  }
  r
}

alphaearth_stow_tile <- function(path, crs, ...) {
  local <- alphaearth_stow(
    alphaearth_tile_url(path),
    ...,
    check = \(file) alphaearth_open_tile(file, crs)
  )
  alphaearth_open_tile(local, crs)
}

alphaearth_north_up <- function(r, vrt) {
  if (!any(terra::is.flipped(r))) {
    return(r)
  }

  # Write the local VRT directly. sf's warp wrapper closes the source before
  # the warped VRT, which still needs the source when it is flushed.
  escape_xml <- function(x) {
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    gsub(">", "&gt;", x, fixed = TRUE)
  }
  bounds <- as.vector(terra::ext(r))
  resolution <- terra::res(r)
  transform <- c(bounds[1L], resolution[1L], 0, bounds[4L], 0, -resolution[2L])
  transform <- paste(
    format(transform, trim = TRUE, scientific = FALSE, decimal.mark = "."),
    collapse = ","
  )
  # The source and destination grids differ only in row order. In pixel
  # coordinates the flip is its own inverse.
  flip_rows <- sprintf("0,1,0,%d,0,-1", nrow(r))
  bands <- seq_len(terra::nlyr(r))
  signed <- terra::datatype(r) == "INT1S"
  xml <- c(
    sprintf(
      '<VRTDataset rasterXSize="%d" rasterYSize="%d" subClass="VRTWarpedDataset">',
      ncol(r),
      nrow(r)
    ),
    sprintf("<SRS>%s</SRS>", escape_xml(terra::crs(r))),
    sprintf("<GeoTransform>%s</GeoTransform>", transform),
    sprintf(
      paste0(
        '<VRTRasterBand dataType="%s" band="%d" subClass="VRTWarpedRasterBand">',
        "<Description>%s</Description><NoDataValue>-128</NoDataValue></VRTRasterBand>"
      ),
      ifelse(signed, "Int8", "Int16"),
      bands,
      names(r)
    ),
    "<GDALWarpOptions>",
    "<ResampleAlg>NearestNeighbour</ResampleAlg>",
    "<WorkingDataType>Int16</WorkingDataType>",
    '<Option name="INIT_DEST">NO_DATA</Option>',
    sprintf(
      '<SourceDataset relativeToVRT="0">%s</SourceDataset>',
      escape_xml(terra::sources(r))
    ),
    "<Transformer><GenImgProjTransformer>",
    "<SrcGeoTransform>0,1,0,0,0,1</SrcGeoTransform>",
    "<SrcInvGeoTransform>0,1,0,0,0,1</SrcInvGeoTransform>",
    sprintf("<DstGeoTransform>%s</DstGeoTransform>", flip_rows),
    sprintf("<DstInvGeoTransform>%s</DstInvGeoTransform>", flip_rows),
    "</GenImgProjTransformer></Transformer>",
    "<BandList>",
    sprintf(
      paste0(
        '<BandMapping src="%d" dst="%d"><SrcNoDataReal>%d</SrcNoDataReal>',
        "<DstNoDataReal>-128</DstNoDataReal></BandMapping>"
      ),
      bands,
      bands,
      ifelse(signed, -128L, 128L)
    ),
    "</BandList></GDALWarpOptions></VRTDataset>"
  )
  writeLines(enc2utf8(xml), vrt, useBytes = TRUE)
  terra::rast(vrt, drivers = "VRT", raw = TRUE)
}

decode_alphaearth <- function(x) {
  # Older GDAL versions expose signed bytes through the unsigned Byte type.
  unsigned <- which(x > 127)
  x[unsigned] <- x[unsigned] - 256
  x[which(x == -128)] <- NA_real_
  sign(x) * (x / 127.5)^2
}

alphaearth_extract <- function(points, location, regions, tiles, buffer, ...) {
  out <- alphaearth_matrix(length(location))
  if (!nrow(tiles)) {
    return(out)
  }

  if (buffer > 0) {
    remaining <- regions[location]
    area <- numeric(length(location))
    out[] <- 0
    polygon_options <- s2::s2_options(dimensions = "polygon")
  }
  by_path <- split(tiles, factor(tiles$path, levels = unique(tiles$path)))
  vrt <- tempfile("geomarker-alphaearth-", fileext = ".vrt")
  on.exit(unlink(vrt), add = TRUE)
  for (tile in by_path) {
    r <- alphaearth_stow_tile(tile$path[[1L]], tile$crs[[1L]], ...)
    r <- alphaearth_north_up(r, vrt)
    ids <- tile$id
    if (buffer == 0) {
      ids <- ids[is.na(out[ids, 1L])]
      if (length(ids)) {
        xy <- terra::crds(terra::project(points[location[ids], ], r))
        values <- decode_alphaearth(as.matrix(terra::extract(r, xy)))
        valid <- stats::complete.cases(values)
        out[ids[valid], ] <- values[valid, , drop = FALSE]
      }
    } else {
      covered <- s2::s2_intersection(
        remaining[ids],
        tile$footprint,
        polygon_options
      )
      remaining[ids] <- s2::s2_difference(
        remaining[ids],
        tile$footprint,
        polygon_options
      )
      for (i in which(!s2::s2_is_empty(covered))) {
        polygon <- sf::st_transform(sf::st_as_sfc(covered[i]), terra::crs(r))
        contribution <- alphaearth_buffer_sum(r, terra::vect(polygon))
        out[ids[i], ] <- out[ids[i], ] + contribution$sum
        area[ids[i]] <- area[ids[i]] + contribution$area
      }
    }
    unlink(vrt)
  }

  if (buffer > 0) {
    average <- out / area
    resultant_length <- sqrt(rowSums(average^2))
    out <- average / resultant_length
    out[
      !is.finite(resultant_length) |
        resultant_length <= sqrt(.Machine$double.eps),
    ] <- NA_real_
  }
  out
}

install_alphaearth_geomarker_fixture <- function(
  cell,
  dates,
  output_dir,
  buffer = 0
) {
  check_installed("sf", "to create AlphaEarth fixture index data.")
  check_installed("terra", "to create AlphaEarth raster fixtures.")
  years <- as.integer(geomarker_fixture_years(dates))
  region <- geomarker_fixture_region(cell, buffer)
  output_dir <- geomarker_fixture_output_dir(output_dir)
  directory <- geomarker_fixture_stow_dir(output_dir, alphaearth_subdir)
  tiles <- alphaearth_find_tiles(
    rep(region, length(years)),
    years,
    quiet = TRUE
  )
  covered <- s2::s2_intersection(
    region,
    tiles$footprint,
    s2::s2_options(dimensions = "polygon")
  )
  positive <- !s2::s2_is_empty(covered)
  tiles <- tiles[positive, , drop = FALSE]
  covered <- covered[positive]
  if (!nrow(tiles)) {
    stop(
      "No AlphaEarth tiles cover the fixture region and years.",
      call. = FALSE
    )
  }

  vrt <- tempfile("geomarker-alphaearth-fixture-", fileext = ".vrt")
  on.exit(unlink(vrt), add = TRUE)
  for (i in seq_len(nrow(tiles))) {
    path <- tiles$path[[i]]
    r <- alphaearth_stow_tile(path, tiles$crs[[i]], quiet = TRUE)
    r <- alphaearth_north_up(r, vrt)
    cover <- terra::vect(sf::st_transform(
      sf::st_as_sfc(covered[i]),
      terra::crs(r)
    ))
    dest <- file.path(
      directory,
      geomarker_stow_filename(alphaearth_tile_url(path))
    )
    terra::crop(
      r,
      cover,
      snap = "out",
      filename = dest,
      overwrite = TRUE,
      datatype = "INT1S",
      NAflag = -128,
      gdal = "COMPRESS=LZW"
    )
    unlink(vrt)
  }
  alphaearth_write_fixture_index(
    directory,
    tiles$path,
    tiles$crs,
    years[tiles$id],
    covered
  )
  invisible(output_dir)
}

alphaearth_write_fixture_index <- function(
  directory,
  path,
  crs,
  year,
  footprint
) {
  features <- sf::st_sf(
    data.frame(path = path, crs = crs, year = year),
    geometry = sf::st_as_sfc(footprint)
  )
  sf::st_write(
    features,
    file.path(directory, geomarker_stow_filename(alphaearth_index_url)),
    layer = alphaearth_index_layer,
    delete_layer = TRUE,
    quiet = TRUE,
    layer_options = c("GEOMETRY_NAME=geom", "SPATIAL_INDEX=YES")
  )
}

alphaearth_buffer_sum <- function(r, polygon) {
  total <- numeric(length(alphaearth_bands))
  area <- 0
  extent <- terra::intersect(terra::ext(r), terra::ext(polygon))
  if (is.null(extent)) {
    return(list(sum = total, area = area))
  }

  bounds <- as.vector(terra::align(extent, r, snap = "out"))
  resolution <- terra::res(r)
  columns <- round((bounds[2L] - bounds[1L]) / resolution[1L])
  # Limit each exact extraction to about 65,536 native pixels (64 bands each).
  height <- max(1, floor(65536 / columns)) * resolution[2L]
  for (bottom in seq(bounds[3L], bounds[4L] - resolution[2L], by = height)) {
    top <- min(bottom + height, bounds[4L])
    window <- r
    terra::window(window) <- terra::ext(bounds[1L], bounds[2L], bottom, top)
    pixels <- terra::extract(
      window,
      polygon,
      exact = TRUE,
      raw = TRUE,
      ID = FALSE
    )
    if (!nrow(pixels)) {
      next
    }
    values <- decode_alphaearth(pixels[, alphaearth_bands, drop = FALSE])
    weights <- pixels[, "fraction"] * prod(resolution)
    valid <- stats::complete.cases(values) & is.finite(weights) & weights > 0
    total <- total + colSums(values[valid, , drop = FALSE] * weights[valid])
    area <- area + sum(weights[valid])
  }
  list(sum = total, area = area)
}
