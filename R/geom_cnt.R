group_polygon_parts <- function(polygons) {
  check_polygons(polygons)
  multi <- which(geos::geos_num_geometries(polygons) > 1L)
  if (!length(multi)) {
    return(polygons)
  }

  hulls <- geos::geos_concave_hull_of_polygons(
    polygons[multi],
    ratio = 0.5,
    is_tight = FALSE
  )
  # The polygon hull can leave distant islands disconnected. The vertex
  # hull connects them so the skeleton still yields one path per feature.
  separate <- geos::geos_num_geometries(hulls) > 1L
  if (any(separate)) {
    hulls[separate] <- geos::geos_concave_hull(
      polygons[multi[separate]],
      ratio = 0.5
    )
  }
  polygons[multi] <- hulls
  polygons
}

centerline_layer_data <- function(data, keep, simplify, as_group) {
  # Capture the layer settings now, even when ggplot supplies data at build time.
  checkmate::assert_flag(as_group)
  force(keep)
  checkmate::assert_flag(simplify)
  extract <- function(data) {
    checkmate::assert_class(data, "sf")
    polygons <- geos::as_geos_geometry(data)
    if (as_group) {
      polygons <- group_polygon_parts(polygons)
    }
    paths <- cnt_path_guess(polygons, keep = keep)
    if (simplify) {
      paths <- geos_ksmooth(paths)
    }
    cbind(
      sf::st_as_sf(paths),
      part_attributes(sf::st_drop_geometry(data), polygons)
    )
  }

  if (is.null(data)) {
    return(extract)
  }
  extract(data)
}

#' Plot centerline with ggplot2
#'
#' @description Binding for [ggplot2::geom_sf()], therefore it supports
#' only `sf` objects.
#'
#' @param mapping Set of aesthetic mappings created by [ggplot2::aes()]. See
#' [ggplot2::geom_sf()] for details.
#'
#' @param data An `sf` object containing polygons. If `NULL`, the layer uses
#' the `sf` data supplied to [ggplot2::ggplot()].
#'
#' @param stat The statistical transformation to use on the data for this layer.
#' See [ggplot2::geom_sf()] for details.
#'
#' @param position A position adjustment to use on the data for this layer.
#' See [ggplot2::geom_sf()] for details.
#'
#' @param na.rm If \code{FALSE}, the default, missing values are removed with
#' a warning. If \code{TRUE}, missing values are silently removed.
#'
#' @param show.legend logical. Should this layer be included in the legends?
#' See [ggplot2::geom_sf()] for details.
#'
#' @param inherit.aes If \code{FALSE}, overrides the default aesthetics,
#' rather than combining with them. See [ggplot2::geom_sf()] for details.
#'
#' @param simplify logical, if \code{TRUE} (default) then the
#' centerline will be smoothed with [smoothr::smooth_ksmooth()]
#'
#' @param as_group If `TRUE`, draw one centerline per `sf` row. For each
#' multipart polygon, the path follows a concave hull and may cross gaps
#' between parts. Combine islands into one `MULTIPOLYGON` per label first.
#' By default (`FALSE`), each polygon part gets its own centerline.
#' @param keep Boundary detail factor (0.05-5.0; see [cnt_skeleton()]).
#' Defaults to 2 for grouped layers to densify long hull edges, otherwise 0.5.
#'
#' @param ... Other arguments passed on to [ggplot2::layer()]. See
#' [ggplot2::geom_sf()] for details.
#'
#' @inheritSection ggplot2::geom_sf CRS
#' @inheritSection ggplot2::geom_sf Combining sf layers and regular geoms
#'
#' @seealso [geom_cnt_text()], [geom_cnt_label()], [ggplot2::geom_sf()]
#'
#' @return A `Layer` ggproto object that can be added to a plot.
#'
#' @export
#'
#' @examplesIf requireNamespace("geomtextpath", quietly = TRUE)
#' \donttest{
#' library(sf)
#' library(ggplot2)
#'
#' lake <-
#'   sf::st_read(
#'     system.file("extdata/example.gpkg", package = "centerline"),
#'     layer = "lake",
#'     quiet = TRUE
#'   )
#'
#' ggplot() +
#'   geom_sf(data = lake) +
#'   geom_cnt(
#'     data = lake,
#'     keep = 1,
#'     simplify = TRUE
#'   ) +
#'   theme_void()
#' }
geom_cnt <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  stat = "sf",
  position = "identity",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  keep = if (as_group) 2 else 0.5,
  simplify = TRUE,
  as_group = FALSE,
  ...
) {
  check_package("ggplot2")

  data_centerline <- centerline_layer_data(data, keep, simplify, as_group)

  ggplot2::geom_sf(
    mapping = mapping,
    data = data_centerline,
    stat = stat,
    position = position,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    ...
  )
}

#' Plot label or text on centerline with ggplot2
#' @rdname geom_cnt_text
#'
#' @description Binding for [geomtextpath::geom_textsf()] and
#' [geomtextpath::geom_labelsf()]
#'
#' @param simplify logical, if \code{TRUE} (default) then the
#' centerline will be smoothed with [smoothr::smooth_ksmooth()]
#'
#' @param data An `sf` object containing polygons. If `NULL`, the layer uses
#' the `sf` data supplied to [ggplot2::ggplot()].
#' @inheritParams geomtextpath::geom_textsf
#' @inheritParams geom_cnt
#'
#' @details
#' ## Aesthetics
#' \code{geom_cnt_text()} understands the following aesthetics:
#' \itemize{
#'   \item `x`
#'   \item `y`
#'   \item `label`
#'   \item `alpha`
#'   \item `angle`
#'   \item `colour`
#'   \item `family`
#'   \item `fontface`
#'   \item `group`
#'   \item `hjust`
#'   \item `linecolour`
#'   \item `lineheight`
#'   \item `linetype`
#'   \item `linewidth`
#'   \item `size`
#'   \item `spacing`
#'   \item `textcolour`
#'   \item `vjust`
#' }
#'
#' In addition to aforementioned aesthetics, \code{geom_cnt_label()} also
#' understands:
#' \itemize{
#'   \item `boxcolour`
#'   \item `boxlinetype`
#'   \item `boxlinewidth`
#'   \item `fill`
#' }
#'
#' @seealso [geom_cnt()], [geomtextpath::geom_textsf()],
#' [geomtextpath::geom_labelsf()], [ggplot2::geom_sf()]
#'
#' @export
#'
#' @examplesIf requireNamespace("geomtextpath", quietly = TRUE)
#' \donttest{
#' library(sf)
#' library(ggplot2)
#'
#' lake <-
#'   sf::st_read(
#'     system.file("extdata/example.gpkg", package = "centerline"),
#'     layer = "lake",
#'     quiet = TRUE
#'   )
#'
#' # Plot centerline and lake name as text
#' ggplot() +
#'   geom_sf(data = lake) +
#'   geom_cnt_text(
#'     data = lake,
#'     aes(label = "Lake Ohau"),
#'     size = 8,
#'     simplify = TRUE
#'   ) +
#' theme_void()
#'
#' # Plot lake name as label
#' ggplot() +
#'   geom_sf(data = lake) +
#'   geom_cnt_label(
#'     data = lake,
#'     aes(label = "Lake Ohau"),
#'     linecolor = NA, # disable line drawing
#'     size = 10,
#'     simplify = TRUE
#'   ) +
#' theme_void()
#'
#' # One label spanning two islands in a single feature
#' islands <- st_sf(
#'   name = "Twin Islands",
#'   geometry = st_as_sfc(
#'     paste0(
#'       "MULTIPOLYGON (((0 0, 4 0, 4 2, 0 2, 0 0)), ",
#'       "((7 0, 11 0, 11 2, 7 2, 7 0)))"
#'     )
#'   )
#' )
#' ggplot(islands) +
#'   geom_sf() +
#'   geom_cnt_text(aes(label = name), as_group = TRUE) +
#'   theme_void()
#' }
#'
geom_cnt_text <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  stat = "sf",
  position = "identity",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  keep = if (as_group) 2 else 0.5,
  simplify = TRUE,
  as_group = FALSE,
  ...
) {
  check_package("geomtextpath")

  data_centerline <- centerline_layer_data(data, keep, simplify, as_group)

  # Call geomtextpath::geom_textsf() with the transformed data
  geomtextpath::geom_textsf(
    mapping = mapping,
    data = data_centerline,
    stat = stat,
    position = position,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    ...
  )
}


#' @export
#' @rdname geom_cnt_text
geom_cnt_label <- function(
  mapping = ggplot2::aes(),
  data = NULL,
  stat = "sf",
  position = "identity",
  na.rm = FALSE,
  show.legend = NA,
  inherit.aes = TRUE,
  keep = if (as_group) 2 else 0.5,
  simplify = TRUE,
  as_group = FALSE,
  ...
) {
  check_package("geomtextpath")

  data_centerline <- centerline_layer_data(data, keep, simplify, as_group)

  # Call geomtextpath::geom_textsf() with the transformed data
  geomtextpath::geom_labelsf(
    mapping = mapping,
    data = data_centerline,
    stat = stat,
    position = position,
    na.rm = na.rm,
    show.legend = show.legend,
    inherit.aes = inherit.aes,
    ...
  )
}
