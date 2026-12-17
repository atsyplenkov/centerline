# Manual use only. See vignettes/articles/benchmarks.Rmd for the run order.
args <- commandArgs(trailingOnly = TRUE)
version <- args[[1]]
round_id <- args[[2]]
lib <- normalizePath(version, mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
library(centerline)
library(sf)
library(geos)
print(find.package("centerline"))
print(packageVersion("centerline"))
stopifnot(
  dirname(find.package("centerline")) == lib,
  packageVersion("centerline") == version
)

# 1) Prepare identical inputs before timing --------------------------------
read_layer <- function(layer) {
  st_read("0.2.5/centerline/extdata/example.gpkg", layer, quiet = TRUE)
}
points <- read_layer("polygon_points")
points[["id"]] <- 1:3
batch <- read_layer("shapes")
batch[["id"]] <- 1:91
inputs <- list(
  small = batch[89, ],
  polygon = read_layer("polygon"),
  lake = read_layer("lake"),
  multi = read_layer("lake_island"),
  batch = batch
)

if (round_id == "prepare") {
  stopifnot(version == "0.2.5")
  fixtures <- lapply(inputs, function(x) {
    g <- st_geometry(cnt_skeleton(x, keep = 1))
    list(wkb = st_as_binary(g), crs = st_crs(g))
  })
  saveRDS(fixtures, "fixtures.rds")
  quit(save = "no")
}
fixtures <- lapply(readRDS("fixtures.rds"), function(x) {
  st_sf(geometry = st_as_sfc(x$wkb, crs = x$crs))
})

# 2) Save the warm-up geometry separately from the timed calls -------------
measure <- function(label, f, n) {
  if (length(args) > 2 && !grepl(args[[3]], label)) {
    return(invisible(NULL))
  }
  value <- f()
  g <- if (inherits(value, "geos_geometry")) {
    st_as_sfc(value)
  } else {
    st_geometry(value)
  }
  data <- if (inherits(value, "sf")) st_drop_geometry(value)
  prefix <- paste(version, round_id, label, sep = "-")
  saveRDS(list(g = g, data = data, type = class(value)), paste0(prefix, ".rds"))
  gc()
  b <- bench::mark(f(), iterations = n, check = FALSE, filter_gc = FALSE)
  timings <- data.frame(
    version,
    round_id,
    label,
    ms = as.numeric(b[["time"]][[1]]) * 1000,
    kib = as.numeric(b[["mem_alloc"]]) / 1024,
    gc = rowSums(b[["gc"]][[1]])
  )
  write.csv(timings, paste0(prefix, ".csv"), row.names = FALSE)
}

# 3) Run one version and round per process ---------------------------------
containers <- list(sf = identity, geos = as_geos_geometry, sfc = st_geometry)
for (kind in names(containers)) {
  convert <- containers[[kind]]
  starts <- convert(points[2:3, ])
  start <- convert(points[2, ])
  end <- convert(points[1, ])
  for (id in names(inputs)) {
    if (kind == "sfc" && id != "polygon") {
      next
    }
    x <- convert(inputs[[id]])
    sk <- convert(fixtures[[id]])
    key <- paste(kind, id, sep = "_")
    keeps <- if (id == "polygon") c(0.5, 1, 2) else 1
    for (k in keeps) {
      measure(paste0(key, "_sk", k), function() cnt_skeleton(x, keep = k), 8)
    }
    if (id == "polygon") {
      measure(paste0(key, "_one"), function() cnt_path(sk, start, end), 8)
      measure(paste0(key, "_two"), function() cnt_path(sk, starts, end), 8)
    }
    n <- switch(id, batch = 2, multi = 3, 6)
    measure(paste0(key, "_guess"), function() cnt_path_guess(x, sk), n)
    measure(paste0(key, "_full"), function() cnt_path_guess(x, keep = 1), n)
  }
}
print(sessionInfo())
