test_that("boundary insertion orders points on shared and closing segments", {
  polygon <- geos::as_geos_geometry(paste0(
    "POLYGON ((0 0,10 0,10 10,0 10,0 0),",
    "(2 2,2 4,4 4,4 2,2 2))"
  ))
  snapped <- 10 - 2e-7
  anchors <- geos::geos_make_point(
    x = c(10, snapped, 4, 2, 3, 0, 0, 2),
    y = c(0, 10, 0, 0, 0, 3, 1, 3)
  )

  inserted <- insert_points_on_boundary(polygon, anchors)
  coords <- wk::wk_coords(inserted)
  exterior <- coords[["ring_id"]] == 1L
  hole <- coords[["ring_id"]] == 2L
  expect_identical(
    coords[["x"]][exterior],
    c(0, 2, 3, 4, 10, snapped, 0, 0, 0, 0)
  )
  expect_identical(coords[["y"]][exterior], c(0, 0, 0, 0, 0, 10, 10, 3, 1, 0))
  expect_identical(coords[["x"]][hole], c(2, 2, 2, 4, 4, 2))
  expect_identical(coords[["y"]][hole], c(2, 3, 4, 4, 2, 2))
})

test_that("an anchor survives simplification of the closing chain", {
  polygon <- geos::as_geos_geometry(
    "POLYGON ((0 0,10 0,10 10,0 10,0 9,0 1,0 0))"
  )
  anchor <- geos::geos_make_point(0, 5)
  prepared <- prepare_polygon_for_skeleton(
    polygon,
    keep = 0.3,
    protect = anchor
  )
  expect_true(geos::geos_is_valid(prepared))
  expect_true(geos::geos_covers(geos::geos_unique_points(prepared), anchor))
  expect_lt(
    geos::geos_num_coordinates(prepared),
    geos::geos_num_coordinates(polygon)
  )
})
