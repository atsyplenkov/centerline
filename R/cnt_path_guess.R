#' Guess a polygon's centerline
#'
#' Among terminals that can reach another terminal on the same skeleton,
#' select the one with the lowest weighted closeness. Follow the shortest
#' path to its most distant reachable terminal. This heuristic does not
#' guarantee the graph diameter.
#'
#' @param input An `sf`, `sfc`, `SpatVector` or `geos_geometry` polygon object.
#' @param skeleton `NULL` (default) or [cnt_skeleton()] output, with one
#' skeleton per polygon part in input order and in the same CRS.
#' @param return_geos If `TRUE`, return a `geos_geometry` object.
#' @inheritDotParams cnt_skeleton -input
#' @details Additional arguments, including `anchors`, are only used when
#' building a skeleton. A supplied skeleton must have at least two connected
#' terminal nodes per part.
#' @return One `LINESTRING` per polygon part, in the same spatial class as
#' `input` unless `return_geos = TRUE`. Each part inherits the attributes of
#' its source feature when the output class supports attributes.
#' @export
#'
#' @examples
#' library(sf)
#' library(geos)
#' lake <-
#'   sf::st_read(
#'     system.file("extdata/example.gpkg", package = "centerline"),
#'     layer = "lake",
#'     quiet = TRUE
#'   ) |>
#'   geos::as_geos_geometry()
#' # Find lake's centerline
#' lake_centerline <- cnt_path_guess(input = lake, keep = 1)
#' # Plot
#' plot(lake)
#' plot(lake_centerline, col = "firebrick", lwd = 2, add = TRUE)
cnt_path_guess <- function(input, skeleton = NULL, return_geos = FALSE, ...) {
  UseMethod("cnt_path_guess")
}

guess_paths <- function(input, skeleton = NULL, return_geos = FALSE, ...) {
  checkmate::assert_flag(return_geos)
  if (!is.null(skeleton) && is.na(spatial_container_family(skeleton))) {
    warning("skeleton is not of supported class, rebuilding it...")
    skeleton <- NULL
  }

  built <- is.null(skeleton)
  if (built) {
    skeleton <- cnt_skeleton(input, ...)
    lines <- as_centerline_geos(skeleton)
  } else {
    check_polygons(input)
    check_lines(skeleton)
    lines <- as_centerline_geos(skeleton)
    polygons <- as_centerline_geos(input)
    if (
      !length(polygons) || anyNA(polygons) || any(geos::geos_is_empty(polygons))
    ) {
      stop("Input must contain non-empty polygons.")
    }
    if (!wk::wk_crs_equal(wk::wk_crs(polygons), wk::wk_crs(lines))) {
      stop("Input and skeleton must use the same CRS.")
    }
    counts <- geos::geos_num_geometries(polygons)
    if (!length(lines) || length(lines) != sum(counts)) {
      stop("Supply one skeleton per polygon part.")
    }
    wk::wk_crs(lines) <- wk::wk_crs(polygons)
  }

  paths <- do.call(c, lapply(lines, cnt_path_guess_master))
  if (return_geos || inherits(input, "geos_geometry")) {
    return(paths)
  }
  if (inherits(input, "sfc")) {
    return(sf::st_as_sfc(paths))
  }
  # Newly built skeletons already carry attributes in polygon-part order.
  source <- if (built) skeleton else input
  attributes <- if (inherits(input, "sf")) {
    sf::st_drop_geometry(source)
  } else {
    terra::as.data.frame(source)
  }
  if (!built) {
    attributes <- part_attributes(attributes, polygons)
  }
  if (inherits(input, "sf")) {
    return(cbind(sf::st_as_sf(paths), attributes))
  }
  geos_to_terra(paths, attributes)
}

#' @export
cnt_path_guess.geos_geometry <- guess_paths

#' @export
cnt_path_guess.sf <- guess_paths

#' @export
cnt_path_guess.sfc <- guess_paths

#' @export
cnt_path_guess.SpatVector <- guess_paths

cnt_path_guess_master <- function(skeleton_geos) {
  g <- skeleton_graph_build(skeleton_geos)
  # Keep end-before-start ordering for ties on symmetric skeletons.
  endpoints <- c(g$edges$to, g$edges$from)
  terminal_ids <- endpoints[skeleton_graph_degree(g)[endpoints] == 1L]
  if (length(terminal_ids) < 2L) {
    stop("The skeleton needs at least two terminal nodes.")
  }

  membership <- igraph::components(g$graph)$membership
  terminal_components <- membership[terminal_ids]
  counts <- tabulate(terminal_components)
  terminal_ids <- terminal_ids[counts[terminal_components] >= 2L]
  if (!length(terminal_ids)) {
    stop("The skeleton needs two connected terminal nodes.")
  }

  closeness <- igraph::closeness(
    g$graph,
    vids = terminal_ids,
    weights = g$edges$weight
  )
  source <- terminal_ids[which.min(closeness)]
  # Ignore unreachable terminals outside the source component.
  terminal_ids <- terminal_ids[membership[terminal_ids] == membership[source]]
  # Materialize just the winning route, not every path from the source.
  distances <- igraph::distances(
    g$graph,
    v = source,
    to = terminal_ids,
    weights = g$edges$weight
  )
  target <- terminal_ids[which.max(distances)]
  path <- skeleton_graph_paths(g, from = source, to = target)
  skeleton_graph_path_line(g, path[[1]])
}
