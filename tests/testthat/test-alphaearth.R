alphaearth_test_directory <- function() {
  geomarker_fixture_stow_dir(
    file.path(Sys.getenv("R_USER_DATA_DIR"), "R", "geomarker"),
    alphaearth_subdir
  )
}

alphaearth_test_path <- function(year, zone, name) {
  paste0(
    "s3://us-west-2.opendata.source.coop/tge-labs/aef/v1/annual/",
    year,
    "/",
    zone,
    "/",
    name,
    ".tiff"
  )
}

alphaearth_test_queries <- function(xy, crs, dates) {
  points <- terra::vect(xy, crs = crs)
  lnglat <- terra::crds(terra::project(points, "EPSG:4326"))
  s2cd(s2::as_s2_cell(s2::s2_lnglat(lnglat[, 1L], lnglat[, 2L])), dates)
}

alphaearth_test_footprint <- function(bounds, crs) {
  terra::as.polygons(terra::ext(bounds), crs = crs) |>
    sf::st_as_sf() |>
    sf::st_transform(4326) |>
    sf::st_as_s2()
}

alphaearth_test_tile <- function(directory, path, bounds, crs, encoded) {
  r <- terra::rast(
    ext = terra::ext(bounds),
    resolution = 10,
    nlyrs = 64,
    crs = crs
  )
  names(r) <- alphaearth_bands
  raw <- matrix(0, nrow = terra::ncell(r), ncol = 64L)
  raw[, seq_along(encoded)] <- rep(encoded, each = nrow(raw))
  terra::values(r) <- raw
  path <- file.path(
    directory,
    geomarker_stow_filename(alphaearth_tile_url(path))
  )
  terra::writeRaster(
    r,
    path,
    datatype = "INT1S",
    NAflag = -128,
    overwrite = TRUE
  )
  invisible(path)
}

test_that("AlphaEarth decodes signed bytes, including masked and legacy unsigned bytes", {
  raw <- matrix(c(-128, -127, -32, 0, 32, 127, 128, 224, 255, NA), nrow = 2L)
  expected <- matrix(
    c(NA, -127^2, -32^2, 0, 32^2, 127^2, NA, -32^2, -1, NA),
    nrow = 2L
  )
  expect_equal(decode_alphaearth(raw), expected / 127.5^2)
  expect_error(get_alphaearth_data(list()), "s2_cell_dates")
  for (buffer in list(-1, NA_real_, c(0, 1), Inf, "8")) {
    expect_error(get_alphaearth_data(s2cd_example(), buffer), "buffer must be")
  }
  expect_length(get_alphaearth_data(s2cd_example()[0]), 0)
})

test_that("requests share tile downloads and preserve location and unique year ordering", {
  withr::local_envvar(
    R_USER_DATA_DIR = withr::local_tempdir(),
    R_GEOMARKER_NO_DOWNLOAD = "true"
  )
  directory <- alphaearth_test_directory()
  crs <- "EPSG:32616"
  bounds <- c(700000, 700030, 4330000, 4330030)
  years <- 2023:2024
  paths <- alphaearth_test_path(years, "16N", "years")
  footprint <- alphaearth_test_footprint(bounds, crs)
  alphaearth_write_fixture_index(
    directory,
    paths,
    rep(crs, 2),
    years,
    rep(footprint, 2)
  )
  alphaearth_test_tile(directory, paths[1L], bounds, crs, c(55, -60))
  alphaearth_test_tile(directory, paths[2L], bounds, crs, c(-90, 88))

  cells <- rbind(
    c(700015, 4330015),
    c(700025, 4330015),
    c(700015, 4330015),
    c(700015, 4330015),
    c(700065, 4330015)
  )
  dates <- lapply(
    list(
      c("2016-05-01", "2023-01-01", "2023-01-01", "2024-01-01", "2030-01-01"),
      "2024-01-01",
      "2024-01-01",
      character(),
      "2024-01-01"
    ),
    as.Date
  )
  x <- alphaearth_test_queries(cells, crs, dates)
  seen <- character()
  stow <- geomarker_stow
  local_mocked_bindings(geomarker_stow = function(url, ...) {
    seen <<- c(seen, url)
    stow(url, ...)
  })
  out <- get_alphaearth_data(x, quiet = TRUE)
  expect_identical(
    seen,
    c(
      alphaearth_index_url,
      vapply(paths, alphaearth_tile_url, "", USE.NAMES = FALSE)
    )
  )
  expect_identical(names(out), as.character(x))
  expect_identical(rownames(out[[1L]]), c("2016", "2023", "2024", "2030"))
  expect_identical(colnames(out[[1L]]), alphaearth_bands)
  expect_equal(unname(out[[1L]]["2023", 1:2]), c(55^2, -60^2) / 127.5^2)
  expect_equal(unname(out[[2L]]["2024", 1:2]), c(-90^2, 88^2) / 127.5^2)
  expect_identical(out[[2L]], out[[3L]])
  expect_true(all(is.na(out[[1L]][c(1, 4), ])))
  expect_identical(dim(out[[4L]]), c(0L, 64L))
  expect_true(all(is.na(out[[5L]])))
  expect_no_warning(uncovered <- get_alphaearth_data(x[5L], quiet = TRUE))
  expect_true(all(is.na(uncovered[[1L]])))

  withr::local_envvar(R_GEOMARKER_NO_DOWNLOAD = "")
  probes <- 0L
  local_mocked_bindings(
    .stow_probe_etag = function(...) {
      probes <<- probes + 1L
      NA_character_
    },
    .stow_download_file = function(...) stop("unexpected download"),
    .package = "stow"
  )
  expect_identical(get_alphaearth_data(x, quiet = TRUE), out)
  expect_identical(probes, 0L)
})

test_that("buffer summaries weight decoded values across adjacent and overlapping tiles", {
  withr::local_envvar(
    R_USER_DATA_DIR = withr::local_tempdir(),
    R_GEOMARKER_NO_DOWNLOAD = "true"
  )
  directory <- alphaearth_test_directory()
  crs <- "EPSG:32616"
  west <- c(699980, 700000, 4329990, 4330020)
  east <- c(700000, 700020, 4329990, 4330020)
  paths <- alphaearth_test_path(
    c(2024, 2024, 2024, 2025, 2025),
    "16N",
    c("a-west", "b-east", "c-overlap", "a-west", "b-east")
  )
  west_footprint <- alphaearth_test_footprint(west, crs)
  east_footprint <- alphaearth_test_footprint(east, crs)
  footprints <- c(
    west_footprint,
    east_footprint,
    east_footprint,
    west_footprint,
    east_footprint
  )
  alphaearth_write_fixture_index(
    directory,
    rev(paths),
    rep(crs, 5),
    rev(c(2024L, 2024L, 2024L, 2025L, 2025L)),
    rev(footprints)
  )
  alphaearth_test_tile(directory, paths[1L], west, crs, c(100, 45))
  alphaearth_test_tile(directory, paths[2L], east, crs, c(-20, 110))
  alphaearth_test_tile(directory, paths[3L], east, crs, c(0, -127))
  alphaearth_test_tile(directory, paths[4L], west, crs, c(-128, 83))
  alphaearth_test_tile(directory, paths[5L], east, crs, c(-20, 110))
  x <- alphaearth_test_queries(
    rbind(c(699998, 4330005), c(699995, 4330005)),
    crs,
    list(as.Date(c("2024-01-01", "2025-01-01")), as.Date("2025-01-01"))
  )
  out <- get_alphaearth_data(x, buffer = 8, quiet = TRUE)[[1L]]

  # Analytic area of the circular segment east of a boundary 2 m from the center.
  fraction <- (acos(2 / 8) - (2 / 8) * sqrt(1 - (2 / 8)^2)) / pi
  west_values <- c(100^2, 45^2)
  east_values <- c(-20^2, 110^2)
  normalize <- function(v) v / sqrt(sum(v^2))
  expect_equal(
    unname(out["2024", 1:2]),
    normalize((1 - fraction) * west_values + fraction * east_values),
    tolerance = 0.002
  )
  expect_equal(unname(out["2025", 1:2]), normalize(east_values))
  expect_equal(unname(rowSums(out^2)), c(1, 1))
  expect_true(all(is.na(get_alphaearth_data(x[2], quiet = TRUE)[[1L]])))
  expect_true(all(is.na(get_alphaearth_data(x[2], buffer = 1, quiet = TRUE)[[
    1L
  ]])))

  alphaearth_test_tile(directory, paths[4L], west, crs, c(0, 0))
  expect_true(all(is.na(get_alphaearth_data(x[2], buffer = 1, quiet = TRUE)[[
    1L
  ]])))
})

test_that("buffers spanning UTM zones and the antimeridian include both sides once", {
  withr::local_envvar(
    R_USER_DATA_DIR = withr::local_tempdir(),
    R_GEOMARKER_NO_DOWNLOAD = "true"
  )
  directory <- alphaearth_test_directory()
  longitude <- c(-84, 180)
  for (i in seq_along(longitude)) {
    lon <- longitude[i]
    east <- if (lon == 180) -180 else lon
    zones <- if (lon == 180) c(60, 1) else c(16, 17)
    crs <- paste0("EPSG:", 32600 + zones)
    paths <- alphaearth_test_path(2024, paste0(zones, "N"), "seam")
    footprints <- c(
      alphaearth_test_footprint(
        c(lon - 0.002, lon, 38.998, 39.002),
        "EPSG:4326"
      ),
      alphaearth_test_footprint(
        c(east, east + 0.002, 38.998, 39.002),
        "EPSG:4326"
      )
    )
    for (side in 1:2) {
      xy <- terra::crds(terra::project(
        terra::vect(cbind(c(lon, east)[side], 39), crs = "EPSG:4326"),
        crs[side]
      ))
      center <- floor(xy / 10) * 10
      bounds <- c(center[1L] + c(-120, 120), center[2L] + c(-120, 120))
      alphaearth_test_tile(
        directory,
        paths[side],
        bounds,
        crs[side],
        c(127, 0)[c(side, 3 - side)]
      )
    }
    alphaearth_write_fixture_index(
      directory,
      paths,
      crs,
      rep(2024L, 2),
      footprints
    )
    x <- alphaearth_test_queries(
      cbind(lon, 39),
      "EPSG:4326",
      list(as.Date("2024-01-01"))
    )
    out <- get_alphaearth_data(x, buffer = 50, quiet = TRUE)[[1L]]
    expect_equal(unname(out[1L, 1:2]), rep(sqrt(1 / 2), 2), tolerance = 0.001)
  }
})

test_that("the bottom-up publisher crop matches independent GDAL reference pixels", {
  withr::local_envvar(
    R_USER_DATA_DIR = withr::local_tempdir(pattern = "alphaearth & "),
    R_GEOMARKER_NO_DOWNLOAD = "true"
  )
  directory <- alphaearth_test_directory()
  crs <- "EPSG:32701"
  path <- alphaearth_test_path(
    2019,
    "1S",
    "x8qqwcsisbgygl2ry-0000008192-0000000000"
  )
  fixture <- test_path("fixtures", "alphaearth")
  dest <- file.path(
    directory,
    geomarker_stow_filename(alphaearth_tile_url(path))
  )
  file.copy(file.path(fixture, "source-crop.tiff"), dest)
  r <- terra::rast(dest)
  expect_true(terra::is.flipped(r))
  footprint <- alphaearth_test_footprint(as.vector(terra::ext(r)), crs)
  alphaearth_write_fixture_index(directory, path, crs, 2019L, footprint)
  reference <- utils::read.csv(file.path(fixture, "reference.csv"))
  x <- alphaearth_test_queries(
    as.matrix(reference[1:2]),
    crs,
    rep(list(as.Date("2019-01-01")), nrow(reference))
  )
  raw <- as.matrix(reference[alphaearth_bands])
  expected <- raw * abs(raw) / 127.5^2
  observed <- do.call(rbind, get_alphaearth_data(x, quiet = TRUE))
  expect_equal(unname(observed), unname(expected))
  # A 1 m buffer around each pixel center is entirely inside that pixel.
  buffered <- do.call(rbind, get_alphaearth_data(x, buffer = 1, quiet = TRUE))
  expect_equal(unname(buffered), unname(expected / sqrt(rowSums(expected^2))))

  cell <- s2::s2_cell_parent(s2cd_s2_cell(x)[1L], 6L)
  output <- file.path(withr::local_tempdir(), "R", "geomarker")
  install_alphaearth_geomarker_fixture(cell, as.Date("2019-01-01"), output)
  withr::local_envvar(R_USER_DATA_DIR = dirname(dirname(output)))
  expect_equal(do.call(rbind, get_alphaearth_data(x, quiet = TRUE)), observed)
})

test_that("offline operation requires both the index and any intersecting files", {
  withr::local_envvar(
    R_USER_DATA_DIR = withr::local_tempdir(),
    R_GEOMARKER_NO_DOWNLOAD = "true"
  )
  expect_error(
    get_alphaearth_data(s2cd_example(), offline = FALSE, quiet = TRUE),
    "aef_index[.]gpkg"
  )
  directory <- alphaearth_test_directory()
  crs <- "EPSG:32616"
  path <- alphaearth_test_path(2024, "16N", "absent")
  footprint <- alphaearth_test_footprint(
    c(699980, 700020, 4329990, 4330020),
    crs
  )
  alphaearth_write_fixture_index(directory, path, crs, 2024L, footprint)
  x <- alphaearth_test_queries(
    cbind(700001, 4330001),
    crs,
    list(as.Date("2024-01-01"))
  )
  expect_error(
    get_alphaearth_data(x, offline = FALSE, quiet = TRUE),
    "absent[.]tiff"
  )
})

test_that("the bundled Cincinnati patches work through the ordinary offline API", {
  withr::local_envvar(
    R_USER_DATA_DIR = system.file("gmrkr--8841", package = "geomarker"),
    R_GEOMARKER_NO_DOWNLOAD = "true"
  )
  out <- get_alphaearth_data(s2cd_example(), buffer = 20, quiet = TRUE)
  expect_length(out, 2L)
  expect_true(all(vapply(out, \(m) identical(rownames(m), "2024"), logical(1))))
  expect_equal(vapply(unname(out), \(m) sum(m^2), numeric(1)), c(1, 1))
})
