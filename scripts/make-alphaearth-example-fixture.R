# Run from the repository root with Rscript scripts/make-alphaearth-example-fixture.R.
pkgload::load_all()

# Small synthetic patches around the two fixed s2cd_example() sites.
directory <- file.path(
  "inst",
  "gmrkr--8841",
  "R",
  "geomarker",
  "stow",
  "get_alphaearth_data"
)
dir.create(directory, recursive = TRUE, showWarnings = FALSE)
crs <- "EPSG:32616"
points <- terra::crds(terra::project(s2_cell_to_vect(s2cd_example()), crs))
paths <- paste0(
  "s3://us-west-2.opendata.source.coop/tge-labs/aef/v1/annual/2024/16N/",
  "cincy-",
  seq_len(nrow(points)),
  ".tiff"
)
footprints <- lapply(seq_len(nrow(points)), function(i) {
  xy <- floor(points[i, ] / 10) * 10
  r <- terra::rast(
    xmin = xy[1L] - 200,
    xmax = xy[1L] + 210,
    ymin = xy[2L] - 200,
    ymax = xy[2L] + 210,
    resolution = 10,
    nlyrs = 64,
    crs = crs
  )
  names(r) <- alphaearth_bands
  values <- matrix(0, nrow = terra::ncell(r), ncol = 64)
  values[, 1:2] <- cbind(-90 + seq_len(nrow(values)) %% (i + 2L), 90)
  terra::values(r) <- values
  dest <- file.path(
    directory,
    geomarker_stow_filename(alphaearth_tile_url(paths[i]))
  )
  terra::writeRaster(
    r,
    dest,
    overwrite = TRUE,
    datatype = "INT1S",
    NAflag = -128,
    gdal = "COMPRESS=LZW"
  )
  terra::as.polygons(terra::ext(r), crs = crs) |>
    sf::st_as_sf() |>
    sf::st_transform(4326) |>
    sf::st_as_s2()
})
alphaearth_write_fixture_index(
  directory,
  paths,
  rep(crs, length(paths)),
  rep(2024L, length(paths)),
  do.call(c, footprints)
)
