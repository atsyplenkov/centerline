lake <- sf::st_read(
  system.file("extdata/example.gpkg", package = "centerline"),
  layer = "lake",
  quiet = TRUE
)

shapes <- sf::st_read(
  system.file("extdata/example.gpkg", package = "centerline"),
  layer = "shapes",
  quiet = TRUE
)

test_that("The geom_cnt_*() creates ggproto objects", {
  skip_if_not_installed("geomtextpath")
  skip_if_not_installed("ggplot2")

  skip_if_not(packageVersion("ggplot2") > "3.5.2")

  ln <- geom_cnt(data = lake)
  txt <- geom_cnt_text(data = lake, label = "label")
  lbl <- geom_cnt_label(data = lake, label = "label")

  expect_s3_class(ln[[1]], "LayerInstance")
  expect_s3_class(ln[[2]], "CoordSf")
  expect_s3_class(txt[[1]], "LayerInstance")
  expect_s3_class(txt[[2]], "CoordSf")
  expect_s3_class(lbl[[1]], "LayerInstance")
  expect_s3_class(lbl[[2]], "CoordSf")
})

test_that("geom_cnt_*() create correct types", {
  skip_if_not_installed("geomtextpath")
  skip_if_not_installed("ggplot2")

  skip_if_not(packageVersion("ggplot2") > "3.5.2")

  ln <- ggplot2::ggplot(lake) + geom_cnt(data = lake)
  txt <- ggplot2::ggplot(lake) + geom_cnt_text(data = lake, label = "label")
  lbl <- ggplot2::ggplot(lake) + geom_cnt_label(data = lake, label = "label")

  # Suppress plot output during testing
  pdf(file = NULL)
  ln_grobs <- ggplot2::layer_grob(ln)[[1]]
  txt_grobs <- ggplot2::layer_grob(txt)[[1]]
  lbl_grobs <- ggplot2::layer_grob(lbl)[[1]]
  dev.off()

  expect_s3_class(ln$layers[[1]], "LayerSf")
  expect_s3_class(txt$layers[[1]], "LayerSf")
  expect_s3_class(lbl$layers[[1]], "LayerSf")
  expect_s3_class(ln$coordinates, "CoordSf")
  expect_s3_class(txt$coordinates, "CoordSf")
  expect_s3_class(lbl$coordinates, "CoordSf")
  expect_s3_class(ln_grobs, "polyline")
  expect_s3_class(txt_grobs, "gTree")
  expect_s3_class(lbl_grobs, "gTree")
})

test_that("geom_cnt_*() smiplification works", {
  skip_if_not_installed("geomtextpath")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("smoothr")

  skip_if_not(packageVersion("ggplot2") > "3.5.2")

  ln <- ggplot2::ggplot(lake) + geom_cnt(data = lake, simplify = TRUE)
  txt <- ggplot2::ggplot(lake) +
    geom_cnt_text(data = lake, label = "label", simplify = TRUE)
  lbl <- ggplot2::ggplot(lake) +
    geom_cnt_label(data = lake, label = "label", simplify = TRUE)

  # Suppress plot output during testing
  pdf(file = NULL)
  ln_grobs <- ggplot2::layer_grob(ln)[[1]]
  txt_grobs <- ggplot2::layer_grob(txt)[[1]]
  lbl_grobs <- ggplot2::layer_grob(lbl)[[1]]
  dev.off()

  expect_s3_class(ln$layers[[1]], "LayerSf")
  expect_s3_class(txt$layers[[1]], "LayerSf")
  expect_s3_class(lbl$layers[[1]], "LayerSf")
  expect_s3_class(ln$coordinates, "CoordSf")
  expect_s3_class(txt$coordinates, "CoordSf")
  expect_s3_class(lbl$coordinates, "CoordSf")
  expect_s3_class(ln_grobs, "polyline")
  expect_s3_class(txt_grobs, "gTree")
  expect_s3_class(lbl_grobs, "gTree")
})

test_that("geom_cnt_*() smiplification works with mutiple geometries", {
  skip_if_not_installed("geomtextpath")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("smoothr")

  skip_if_not(packageVersion("ggplot2") > "3.5.2")

  ln <- ggplot2::ggplot(shapes) + geom_cnt(data = shapes, simplify = TRUE)
  txt <- ggplot2::ggplot(shapes) +
    geom_cnt_text(data = shapes, label = "label", simplify = TRUE)
  lbl <- ggplot2::ggplot(shapes) +
    geom_cnt_label(data = shapes, label = "label", simplify = TRUE)

  # Suppress plot output during testing
  pdf(file = NULL)
  ln_grobs <- ggplot2::layer_grob(ln)[[1]]
  txt_grobs <- ggplot2::layer_grob(txt)[[1]]
  lbl_grobs <- ggplot2::layer_grob(lbl)[[1]]
  dev.off()

  expect_s3_class(ln$layers[[1]], "LayerSf")
  expect_s3_class(txt$layers[[1]], "LayerSf")
  expect_s3_class(lbl$layers[[1]], "LayerSf")
  expect_s3_class(ln$coordinates, "CoordSf")
  expect_s3_class(txt$coordinates, "CoordSf")
  expect_s3_class(lbl$coordinates, "CoordSf")
  expect_s3_class(ln_grobs, "polyline")
  expect_s3_class(txt_grobs, "gTree")
  expect_s3_class(lbl_grobs, "gTree")
})

test_that("geom_cnt() inherits plot data unless the layer supplies its own", {
  skip_if_not_installed("ggplot2")

  inherited <- ggplot2::ggplot(lake) + geom_cnt(simplify = FALSE)
  override <- ggplot2::ggplot(shapes) + geom_cnt(data = lake, simplify = FALSE)
  geometry <- ggplot2::layer_data(inherited)[["geometry"]]
  expect_s3_class(geometry, "sfc_LINESTRING")
  expect_identical(ggplot2::layer_data(override)[["geometry"]], geometry)
})

test_that("centerline labels inherit plot data and aesthetics", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("geomtextpath")

  plot <- ggplot2::ggplot(lake, ggplot2::aes(label = name, colour = fclass))
  for (layer in list(geom_cnt_text, geom_cnt_label)) {
    inherited <- ggplot2::layer_data(plot + layer(simplify = FALSE))
    explicit <- ggplot2::layer_data(plot + layer(data = lake, simplify = FALSE))
    expect_identical(inherited[["label"]], lake[["name"]])
    expect_identical(inherited[["colour"]], explicit[["colour"]])
    expect_identical(inherited[["geometry"]], explicit[["geometry"]])
  }
})
