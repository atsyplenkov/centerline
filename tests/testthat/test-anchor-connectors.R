test_that("anchors attach exactly at extreme coordinate ratios", {
  polygon <- geos::as_geos_geometry(paste0(
    "POLYGON ((0 0,1 0,2 0,3 0,20000000 0,20000000 2,",
    "3 2,2 2,1 2,0 2,0 0))"
  ))
  a <- geos::as_geos_geometry("POINT (1 0)")
  b <- geos::as_geos_geometry("POINT (0 1)")
  anchors <- c(a, b)

  anchored <- cnt_skeleton(polygon, keep = 1, anchors = anchors)
  graph <- skeleton_graph_build(anchored, crs = wk::wk_crs(anchored))
  nodes <- skeleton_graph_node_points(graph)
  degree <- skeleton_graph_degree(graph)

  for (i in seq_along(anchors)) {
    d <- as.numeric(geos::geos_distance(anchors[i], nodes))
    exact <- which(d == 0)
    expect_equal(length(exact), 1L)
    expect_equal(unname(degree[[exact[[1]]]]), 1L)
  }

  a_id <- which(as.numeric(geos::geos_distance(a, nodes)) == 0)
  a_neighbours <- skeleton_graph_neighbors(graph, a_id[[1]])
  expect_equal(length(a_neighbours), 1L)
  target_xy <- c(
    graph$nodes$x[[a_neighbours[[1]]]],
    graph$nodes$y[[a_neighbours[[1]]]]
  )
  visible_targets <- rbind(c(0.5, 1), c(1.5, 1))
  target_d <- sqrt(rowSums(
    (visible_targets - matrix(target_xy, nrow = 2L, ncol = 2L, byrow = TRUE))^2
  ))
  expect_true(any(target_d < 1e-9))

  path <- expect_no_warning(cnt_path(anchored, a, b))
  expect_equal(geos::geos_distance(geos::geos_point_start(path), a), 0)
  expect_equal(geos::geos_distance(geos::geos_point_end(path), b), 0)
})

test_that("full chords exhaust all junctions before first-hit fallback", {
  polygon <- geos::as_geos_geometry("POLYGON ((0 0,100 0,100 100,0 100,0 0))")
  branch_length <- 0.1
  t_junction_lines <- function(x, y) {
    c(
      geos::geos_make_linestring(x = c(x, x), y = c(y, y + branch_length)),
      geos::geos_make_linestring(x = c(x, x), y = c(y, y - branch_length)),
      geos::geos_make_linestring(x = c(x, x + branch_length), y = c(y, y))
    )
  }

  lines <- geos::as_geos_geometry("LINESTRING (1 49, 1 51)")
  for (x in 2:33) {
    lines <- c(lines, t_junction_lines(x, 50))
  }
  lines <- c(lines, t_junction_lines(40, 95))
  skeleton <- lines |> geos::geos_make_collection() |> geos::geos_line_merge()
  anchor <- geos::as_geos_geometry("POINT (0 50)")

  augmented <- add_boundary_anchors(skeleton, polygon, anchor)
  expect_true(geos::geos_covers(augmented, skeleton))

  graph <- skeleton_graph_build(augmented, crs = wk::wk_crs(augmented))
  nodes <- skeleton_graph_node_points(graph)
  degree <- skeleton_graph_degree(graph)
  d <- as.numeric(geos::geos_distance(anchor, nodes))
  exact <- which(d == 0)
  expect_equal(length(exact), 1L)
  expect_equal(unname(degree[[exact[[1]]]]), 1L)

  neighbours <- skeleton_graph_neighbors(graph, exact[[1]])
  expect_equal(length(neighbours), 1L)
  target_id <- neighbours[[1]]
  expect_equal(graph$nodes$x[[target_id]], 40, tolerance = 1e-9)
  expect_equal(graph$nodes$y[[target_id]], 95, tolerance = 1e-9)
  expect_gte(degree[[target_id]], 3L)
})
