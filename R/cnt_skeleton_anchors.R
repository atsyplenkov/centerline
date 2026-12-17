# Existing boundary terminals need no connector. Other coincident nodes
# cannot become terminals without removing ordinary skeleton branches.
anchors_to_connect <- function(graph, anchors) {
  ids <- skeleton_graph_nearest_nodes(graph, anchors)
  exact <- geos::geos_equals(anchors, graph$nodes$geom[ids])
  degree <- skeleton_graph_degree(graph)
  for (i in which(exact)) {
    id <- ids[[i]]
    if (
      degree[[id]] != 1L || degree[skeleton_graph_neighbors(graph, id)] < 3L
    ) {
      stop(
        "No valid interior junction connector for anchor ",
        i,
        "; anchor lies on the ordinary skeleton but is not a terminal ",
        "node with a unique degree-at-least-three neighbor"
      )
    }
  }
  which(!exact)
}

add_boundary_anchors <- function(skeleton, polygon, anchors) {
  if (!length(anchors)) {
    return(skeleton)
  }

  crs <- wk::wk_crs(polygon)
  graph <- skeleton_graph_build(skeleton, crs = crs)
  junctions <- anchor_junctions(skeleton, graph, polygon)
  active <- anchors_to_connect(graph, anchors)
  augmented <- skeleton
  if (length(active)) {
    boundary <- geos::geos_boundary(polygon)
    connectors <- lapply(active, function(i) {
      find_anchor_connector(
        i,
        anchors[i],
        junctions,
        polygon,
        boundary,
        skeleton
      )
    })
    connectors <- do.call(c, connectors)
    validate_connector_crossings(connectors)
    augmented <- c(skeleton, connectors) |>
      geos::geos_make_collection() |>
      geos::geos_node()
    wk::wk_crs(augmented) <- crs
    graph <- skeleton_graph_build(augmented, crs = crs)
  }

  # Verify all anchors, including those that were terminals before noding.
  ids <- skeleton_graph_nearest_nodes(graph, anchors)
  exact <- geos::geos_equals(anchors, graph$nodes$geom[ids])
  bad <- which(!exact | skeleton_graph_degree(graph)[ids] != 1L)
  if (length(bad)) {
    stop(
      "Postcondition failed: anchor ",
      bad[[1L]],
      " is not a unique degree-one graph node"
    )
  }
  if (!geos::geos_covers(augmented, skeleton)) {
    stop("Postcondition failed: ordinary skeleton branches were not preserved")
  }

  # Do not line-merge: it can erase explicit junctions.
  if (geos::geos_type(augmented) != "multilinestring") {
    augmented <- geos::geos_make_collection(
      augmented,
      type_id = "multilinestring"
    )
    wk::wk_crs(augmented) <- crs
  }
  augmented
}
