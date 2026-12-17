# Inter-class transformers -----------------------------------------------
# Terra to SF transformer
# This function is five time faster than
# st::st_as_sf() due to {wk} package
terra_to_sf <- function(input) {
  spatial_data <- terra::as.data.frame(input)

  if (length(spatial_data) == 0) {
    terra::geom(input, wk = TRUE) |>
      wk::as_wkt() |>
      sf::st_as_sf() |>
      sf::st_set_crs(terra::crs(input))
  } else {
    terra::geom(input, wk = TRUE) |>
      wk::as_wkt() |>
      sf::st_as_sf() |>
      sf::st_set_crs(terra::crs(input)) |>
      cbind(terra::as.data.frame(spatial_data))
  }
}

as_centerline_geos <- function(input) {
  if (inherits(input, "SpatVector")) {
    return(terra_to_geos(input))
  }
  geos::as_geos_geometry(input)
}

terra_to_geos <- function(input) {
  input |> sf::st_as_sf() |> geos::as_geos_geometry()
}

# GEOS to terra transformer
geos_to_terra <- function(input, attributes = NULL) {
  result <- terra::vect(sf::st_as_sf(input))
  if (length(attributes)) {
    result <- cbind(result, attributes)
  }
  result
}

part_attributes <- function(attributes, polygons) {
  # GEOS unnests parts in feature order, including mixed polygon types.
  if (!nrow(attributes)) {
    return(attributes)
  }
  rows <- rep(seq_along(polygons), geos::geos_num_geometries(polygons))
  attributes[rows, , drop = FALSE]
}

# geos_geometry polygon to matrix of coordinates
geos_to_matrix <- function(geos_obj) {
  coords <- wk::wk_coords(geos_obj)
  matrix(c(coords$x, coords$y), ncol = 2)
}
