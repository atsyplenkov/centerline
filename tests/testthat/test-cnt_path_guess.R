# 91 POLYGONS
shapes_sf <- sf::st_read(
  system.file("extdata/example.gpkg", package = "centerline"),
  layer = "shapes",
  quiet = TRUE
)
shapes_sf$id <- seq_len(nrow(shapes_sf))

# One POLYGON
polygon_sf <- subset(shapes_sf, id == 89)
skeleton_sf <- cnt_skeleton(polygon_sf, keep = 1)

# One MULTIPOLYGON
multipolygon_sf <- sf::st_read(
  system.file("extdata/example.gpkg", package = "centerline"),
  layer = "lake_island",
  quiet = TRUE
)

test_that("cnt_path_guess inherits params", {
  polygon <- polygon_sf

  result <- cnt_path_guess(polygon)
  result_keep1 <- cnt_path_guess(polygon, keep = 1)

  # All objects should be 'sf'
  expect_s3_class(result, "sf")
  expect_s3_class(result_keep1, "sf")

  # All geometries should be 'LINESTRING'
  expect_contains(get_geom_type(result), "LINESTRING")
  expect_contains(get_geom_type(result_keep1), "LINESTRING")

  expect_error(cnt_path_guess(polygon, keep = 10))
  expect_error(cnt_path_guess(polygon, keep = -1))
})

test_that("single edges are routes and closed loops lack terminals", {
  polygon <- geos::as_geos_geometry("POLYGON ((0 0,10 0,10 2,0 2,0 0))")
  edge <- geos::as_geos_geometry("LINESTRING (0 1,10 1)")
  path <- cnt_path_guess(polygon, edge, return_geos = TRUE)
  expect_true(geos::geos_equals(path, edge))
  expect_true(geos::geos_equals(cnt_path_guess(polygon, keep = 0.05), edge))
  expect_error(
    cnt_path_guess(polygon, geos::geos_boundary(polygon)),
    "terminal"
  )
  expect_error(cnt_path_guess(polygon, c(edge, edge)), "one skeleton")
  expect_error(cnt_skeleton(geos::as_geos_geometry("POLYGON EMPTY")), "empty")
})

test_that("cnt_path_guess ignores components without a terminal pair", {
  polygon <- geos::as_geos_geometry("POLYGON ((0 0,100 0,100 10,0 10,0 0))")
  skeleton <- geos::as_geos_geometry(paste0(
    "MULTILINESTRING ((1 2,2 2),",
    "(10 1,90 1,90 3,10 3,10 1),",
    "(10 1,5 1))"
  ))
  expected <- geos::as_geos_geometry("LINESTRING (1 2,2 2)")

  path <- cnt_path_guess(polygon, skeleton, return_geos = TRUE)

  expect_length(path, 1L)
  expect_true(geos::geos_equals(path, expected))

  separate <- geos::as_geos_geometry(paste0(
    "MULTILINESTRING ((1 1,3 1,3 3,1 3,1 1),(1 1,0 1),",
    "(10 1,90 1,90 3,10 3,10 1),(10 1,5 1))"
  ))
  expect_error(cnt_path_guess(polygon, separate), "two connected terminal")
})

test_that("multipart results retain the attributes of each source feature", {
  polygons <- sf::st_sf(
    id = c(5L, 7L),
    geometry = sf::st_as_sfc(
      c(
        "MULTIPOLYGON (((0 0,4 0,4 2,0 2,0 0)),((6 0,10 0,10 2,6 2,6 0)))",
        "POLYGON ((12 0,16 0,16 2,12 2,12 0))"
      ),
      crs = 3857
    )
  )
  skeleton <- cnt_skeleton(polygons)
  ids <- c(5L, 5L, 7L)
  expect_identical(skeleton[["id"]], ids)
  expect_identical(cnt_path_guess(polygons)[["id"]], ids)
  expect_identical(cnt_path_guess(polygons, skeleton)[["id"]], ids)
  expect_equal(nrow(cnt_path_guess(polygons[, 0])), 3)
  wrong_crs <- sf::st_transform(skeleton, 4326)
  expect_error(cnt_path_guess(polygons, wrong_crs), "CRS")

  if (requireNamespace("terra", quietly = TRUE)) {
    input <- terra::vect(polygons)
    expect_equal(terra::as.data.frame(cnt_skeleton(input))[["id"]], ids)
    paths <- cnt_path_guess(input, skeleton)
    expect_equal(terra::as.data.frame(paths)[["id"]], ids)
    expect_true(terra::same.crs(input, paths))
  }
})

test_that("cnt_path_guess works with 'sf' geometries", {
  polygon <- polygon_sf
  skeleton <- skeleton_sf
  result <- cnt_path_guess(polygon, keep = 1)
  result_geos <- cnt_path_guess(polygon, keep = 1, return_geos = TRUE)

  ## Check classes and CRS
  expect_s3_class(result, c("sf"))
  expect_contains(get_geom_type(result), "LINESTRING")
  expect_equal(wk::wk_crs(result), wk::wk_crs(polygon))

  ## Check classes and CRS of the GEOS geometry
  expect_s3_class(result_geos, c("geos_geometry"))
  expect_contains(get_geom_type(result_geos), "linestring")
  expect_equal(wk::wk_crs(result_geos), wk::wk_crs(polygon))

  ## Check centerline lengths
  expect_equal(nrow(result), 1)
  expect_equal(as.numeric(round(sf::st_length(result), 5)), 50.95459)

  # Various input classes are OK
  result2 <- cnt_path_guess(polygon, skeleton_sf)

  expect_s3_class(result2, c("sf"))
  expect_contains(get_geom_type(result2), "LINESTRING")
  expect_equal(wk::wk_crs(result2), wk::wk_crs(polygon))
  expect_equal(result, result2)

  # Path guessing should work with any 'keep' parameter
  keep_list <- lapply(seq(0.1, 2, by = 0.2), function(x) {
    tryCatch(cnt_path_guess(polygon, keep = x), error = \(e) NA)
  })

  ## Estimate lengths
  keep_lengths <- vapply(
    keep_list,
    sf::st_length,
    FUN.VALUE = numeric(1),
    USE.NAMES = FALSE
  )

  ## Check that all paths are not NA nor NULL nor zero
  expect_true(!anyNA(keep_list))
  expect_true(!any(is.null(keep_lengths)))
  expect_true(all(keep_lengths > 0))
  expect_vector(keep_lengths, ptype = double(), size = 10)
  expect_gt(length(unique(keep_lengths)), 1)

  # Several POLYGON objects are handled correctly
  shapes <- shapes_sf
  shapes_centerline <- cnt_path_guess(shapes)

  expect_s3_class(shapes_centerline, c("sf"))
  expect_contains(get_geom_type(shapes_centerline), "LINESTRING")
  expect_equal(wk::wk_crs(shapes_centerline), wk::wk_crs(shapes))
  expect_equal(nrow(shapes_centerline), nrow(shapes))
  expect_identical(
    sf::st_drop_geometry(shapes_centerline),
    sf::st_drop_geometry(shapes)
  )

  # MULTIPOLYGON objects are handled correctly
  multipolygon <- multipolygon_sf
  multipolygon_centerline <- cnt_path_guess(multipolygon)

  expect_s3_class(multipolygon_centerline, c("sf"))
  expect_contains(get_geom_type(multipolygon_centerline), "LINESTRING")
  expect_equal(wk::wk_crs(multipolygon_centerline), wk::wk_crs(multipolygon))
  expect_equal(nrow(multipolygon_centerline), 8L)
  expect_identical(
    sf::st_drop_geometry(multipolygon_centerline)[1, ],
    sf::st_drop_geometry(multipolygon)
  )

  # Incorrect inputs
  expect_error(cnt_path_guess(input = polygon, skeleton = polygon))
  expect_error(cnt_path_guess(input = skeleton))
  expect_error(cnt_path_guess(skeleton = polygon))
})

test_that("cnt_path_guess works with 'sfc' geometries", {
  polygon <- sf::st_as_sfc(polygon_sf)
  skeleton <- sf::st_as_sfc(skeleton_sf)
  result <- cnt_path_guess(polygon, keep = 1)
  result_geos <- cnt_path_guess(polygon, keep = 1, return_geos = TRUE)

  ## Check classes and CRS
  expect_s3_class(result, c("sfc"))
  expect_contains(get_geom_type(result), "LINESTRING")
  expect_equal(wk::wk_crs(result), wk::wk_crs(polygon))

  ## Check classes and CRS of the GEOS geometry
  expect_s3_class(result_geos, c("geos_geometry"))
  expect_contains(get_geom_type(result_geos), "linestring")
  expect_equal(wk::wk_crs(result_geos), wk::wk_crs(polygon))

  ## Check centerline lengths
  expect_length(result, 1)
  expect_equal(as.numeric(round(sf::st_length(result), 5)), 50.95459)

  # Various input classes are OK
  result2 <- cnt_path_guess(polygon, skeleton_sf)

  expect_s3_class(result2, c("sfc"))
  expect_contains(get_geom_type(result2), "LINESTRING")
  expect_equal(wk::wk_crs(result2), wk::wk_crs(polygon))
  expect_equal(sf::st_as_sf(result), sf::st_as_sf(result2))

  # Path guessing should work with any 'keep' parameter
  keep_list <- lapply(seq(0.1, 2, by = 0.2), function(x) {
    tryCatch(cnt_path_guess(polygon, keep = x), error = \(e) NA)
  })

  ## Estimate lengths
  keep_lengths <- vapply(
    keep_list,
    sf::st_length,
    FUN.VALUE = numeric(1),
    USE.NAMES = FALSE
  )

  ## Check that all paths are not NA nor NULL nor zero
  expect_true(!anyNA(keep_list))
  expect_true(!any(is.null(keep_lengths)))
  expect_true(all(keep_lengths > 0))
  expect_vector(keep_lengths, ptype = double(), size = 10)
  expect_gt(length(unique(keep_lengths)), 1)

  # Several POLYGON objects are handled correctly
  shapes <- sf::st_as_sfc(shapes_sf)
  shapes_centerline <- cnt_path_guess(shapes)

  expect_s3_class(shapes_centerline, c("sfc"))
  expect_contains(get_geom_type(shapes_centerline), "LINESTRING")
  expect_equal(wk::wk_crs(shapes_centerline), wk::wk_crs(shapes))
  expect_equal(length(shapes_centerline), length(shapes))

  # MULTIPOLYGON objects are handled correctly
  multipolygon <- sf::st_as_sfc(multipolygon_sf)
  multipolygon_centerline <- cnt_path_guess(multipolygon)

  expect_s3_class(multipolygon_centerline, c("sfc"))
  expect_contains(get_geom_type(multipolygon_centerline), "LINESTRING")
  expect_equal(wk::wk_crs(multipolygon_centerline), wk::wk_crs(multipolygon))
  expect_equal(length(multipolygon_centerline), 8L)

  # Incorrect inputs
  expect_error(cnt_path_guess(input = polygon, skeleton = polygon))
  expect_error(cnt_path_guess(input = skeleton))
  expect_error(cnt_path_guess(skeleton = polygon))
})

test_that("cnt_path_guess works with 'geos' geometries", {
  polygon <- geos::as_geos_geometry(polygon_sf)
  skeleton <- geos::as_geos_geometry(skeleton_sf)
  result <- cnt_path_guess(polygon, keep = 1)

  ## Check classes and CRS
  expect_s3_class(result, c("geos_geometry"))
  expect_contains(get_geom_type(result), "linestring")
  expect_equal(wk::wk_crs(result), wk::wk_crs(polygon))

  ## Check centerline lengths
  expect_length(result, 1)
  expect_equal(round(geos::geos_length(result), 5), 50.95459)

  # Various input classes are OK
  result2 <- cnt_path_guess(polygon, skeleton_sf)

  expect_s3_class(result2, c("geos_geometry"))
  expect_contains(get_geom_type(result2), "linestring")
  expect_equal(wk::wk_crs(result2), wk::wk_crs(polygon))
  expect_equal(sf::st_as_sf(result), sf::st_as_sf(result2))

  # Path guessing should work with any 'keep' parameter
  keep_list <- lapply(seq(0.1, 2, by = 0.2), function(x) {
    tryCatch(cnt_path_guess(polygon, keep = x), error = \(e) NA)
  })

  ## Estimate lengths
  keep_lengths <- vapply(
    keep_list,
    geos::geos_length,
    FUN.VALUE = numeric(1),
    USE.NAMES = FALSE
  )

  ## Check that all paths are not NA nor NULL nor zero
  expect_true(!anyNA(keep_list))
  expect_true(!any(is.null(keep_lengths)))
  expect_true(all(keep_lengths > 0))
  expect_vector(keep_lengths, ptype = double(), size = 10)
  expect_gt(length(unique(keep_lengths)), 1)

  # Several POLYGON objects are handled correctly
  shapes <- geos::as_geos_geometry(shapes_sf)
  shapes_centerline <- cnt_path_guess(shapes)

  expect_s3_class(shapes_centerline, c("geos_geometry"))
  expect_contains(get_geom_type(shapes_centerline), "linestring")
  expect_equal(wk::wk_crs(shapes_centerline), wk::wk_crs(shapes))
  expect_equal(length(shapes_centerline), length(shapes))

  # MULTIPOLYGON objects are handled correctly
  multipolygon <- geos::as_geos_geometry(multipolygon_sf)
  multipolygon_centerline <- cnt_path_guess(multipolygon)

  expect_s3_class(multipolygon_centerline, c("geos_geometry"))
  expect_contains(get_geom_type(multipolygon_centerline), "linestring")
  expect_equal(wk::wk_crs(multipolygon_centerline), wk::wk_crs(multipolygon))
  expect_equal(length(multipolygon_centerline), 8L)

  # Incorrect inputs
  expect_error(cnt_path_guess(input = polygon, skeleton = polygon))
  expect_error(cnt_path_guess(input = skeleton))
  expect_error(cnt_path_guess(skeleton = polygon))
})


test_that("cnt_path_guess works with 'terra' geometries", {
  skip_if_not_installed("terra")

  polygon <- terra::vect(polygon_sf)
  skeleton <- terra::vect(skeleton_sf)
  result <- cnt_path_guess(polygon, keep = 1)
  result_geos <- cnt_path_guess(polygon, keep = 1, return_geos = TRUE)

  ## Check classes and CRS
  expect_s4_class(result, c("SpatVector"))
  expect_contains(get_geom_type(result), "lines")
  expect_equal(terra::crs(result), terra::crs(polygon))

  ## Check classes and CRS of the GEOS geometry
  expect_s3_class(result_geos, c("geos_geometry"))
  expect_contains(get_geom_type(result_geos), "linestring")
  expect_equal(wk::wk_crs(result_geos), wk::wk_crs(sf::st_as_sf(polygon)))

  ## Check centerline lengths
  expect_length(result, 1)
  expect_equal(round(terra::perim(result), 5), 50.95459)

  # Various input classes are OK
  result2 <- cnt_path_guess(polygon, skeleton_sf)

  expect_s4_class(result2, c("SpatVector"))
  expect_contains(get_geom_type(result2), "lines")
  expect_equal(terra::crs(result2), terra::crs(polygon))
  expect_equal(sf::st_as_sf(result), sf::st_as_sf(result2))

  # Path guessing should work with any 'keep' parameter
  keep_list <- lapply(seq(0.1, 2, by = 0.2), function(x) {
    tryCatch(cnt_path_guess(polygon, keep = x), error = \(e) NA)
  })

  ## Estimate lengths
  keep_lengths <- vapply(
    keep_list,
    terra::perim,
    FUN.VALUE = numeric(1),
    USE.NAMES = FALSE
  )

  ## Check that all paths are not NA nor NULL nor zero
  expect_true(!anyNA(keep_list))
  expect_true(!any(is.null(keep_lengths)))
  expect_true(all(keep_lengths > 0))
  expect_vector(keep_lengths, ptype = double(), size = 10)
  expect_gt(length(unique(keep_lengths)), 1)

  # Several POLYGON objects are handled correctly
  shapes <- terra::vect(shapes_sf)
  shapes_centerline <- cnt_path_guess(shapes)

  expect_s4_class(shapes_centerline, c("SpatVector"))
  expect_contains(get_geom_type(shapes_centerline), "lines")
  expect_equal(terra::crs(shapes_centerline), terra::crs(shapes))
  expect_equal(nrow(shapes_centerline), nrow(shapes))
  expect_identical(
    terra::as.data.frame(shapes_centerline),
    terra::as.data.frame(shapes)
  )

  # MULTIPOLYGON objects are handled correctly
  multipolygon <- terra::vect(multipolygon_sf)
  multipolygon_centerline <- cnt_path_guess(multipolygon)

  expect_s4_class(multipolygon_centerline, c("SpatVector"))
  expect_contains(get_geom_type(multipolygon_centerline), "lines")
  expect_equal(terra::crs(multipolygon_centerline), terra::crs(multipolygon))
  expect_equal(nrow(multipolygon_centerline), 8L)
  expect_identical(
    terra::as.data.frame(multipolygon_centerline)[1, ],
    terra::as.data.frame(multipolygon)
  )

  # Incorrect inputs
  expect_error(cnt_path_guess(input = polygon, skeleton = polygon))
  expect_error(cnt_path_guess(input = skeleton))
  expect_error(cnt_path_guess(skeleton = polygon))
})


test_that("cnt_path_guess errors on incorrect input classes", {
  expect_error(cnt_path_guess(input = "polygon_sf"))
  expect_error(cnt_path_guess(input = 1))
  expect_error(cnt_path_guess(input = "polygon_sfc", skeleton = polygon_sf))
})

# Issue 22
test_that("cnt_path_guess works with geometry-only SpatVector", {
  skip_if_not_installed("terra")

  f <- system.file("extdata/example.gpkg", package = "centerline")
  v <- terra::vect(f, layer = "lake", what = "geom")

  result <- cnt_path_guess(v)

  expect_s4_class(result, "SpatVector")
  expect_contains(get_geom_type(result), "lines")
  expect_equal(terra::crs(result), terra::crs(v))
  expect_equal(nrow(result), nrow(v))
})

test_that("cnt_path_guess forwards anchors only when building a skeleton", {
  polygon <- sf::st_read(
    system.file("extdata/example.gpkg", package = "centerline"),
    layer = "polygon",
    quiet = TRUE
  )
  points <- sf::st_read(
    system.file("extdata/example.gpkg", package = "centerline"),
    layer = "polygon_points",
    quiet = TRUE
  )
  boundary <- sf::st_boundary(polygon)
  anchors <- points[as.numeric(sf::st_distance(points, boundary)) == 0, ]
  anchors <- anchors[1:2, ]

  # With skeleton = NULL, anchors pass through ... while building.
  result_built <- cnt_path_guess(polygon, keep = 1, anchors = anchors)
  expect_s3_class(result_built, "sf")
  expect_contains(get_geom_type(result_built), "LINESTRING")

  # With a valid supplied skeleton, the same extra argument is ignored.
  skeleton <- cnt_skeleton(polygon, keep = 1)
  result_supplied <- cnt_path_guess(
    polygon,
    skeleton = skeleton,
    anchors = anchors
  )
  expect_s3_class(result_supplied, "sf")
  expect_contains(get_geom_type(result_supplied), "LINESTRING")
})


test_that("cnt_path_guess shapes[89] matches graph-migration baseline", {
  baseline <- readRDS(test_path("fixtures/graph-migration-baseline.rds"))
  shapes <- sf::st_read(
    system.file("extdata/example.gpkg", package = "centerline"),
    layer = "shapes",
    quiet = TRUE
  )
  gpath <- cnt_path_guess(shapes[89, ], keep = 1, return_geos = TRUE)
  tol <- max(1e-3, 1e-6 * baseline$lengths[["guessed_path"]])
  expect_equal(
    as.numeric(geos::geos_length(gpath)),
    baseline$lengths[["guessed_path"]],
    tolerance = tol
  )
  base_geom <- geos::as_geos_geometry(baseline$guessed_path_wkb)
  equal_exact <- tryCatch(
    isTRUE(geos::geos_equals_exact(gpath, base_geom, tol)),
    error = function(e) FALSE
  )
  if (!equal_exact) {
    equal_rev <- tryCatch(
      isTRUE(geos::geos_equals_exact(
        gpath,
        geos::geos_reverse(base_geom),
        tol
      )),
      error = function(e) FALSE
    )
    if (!equal_rev) {
      hd <- as.numeric(geos::geos_distance_hausdorff(gpath, base_geom))
      expect_lte(hd, tol)
    }
  }
})
