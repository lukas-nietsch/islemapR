# ------------------------------------------------------------------
# Build the package datasets from the prepared World Geographic
# Regions GeoPackage (already in ESRI:54099, see
# prepare_dataset_world_geographic_regions.R).
#
#   world_regions : 18 continents and oceans (labels: data-raw/world_labels.R)
#   world_land    : all land regions dissolved into one feature
#                   (its outline is the coastline)
#   world_ocean   : all ocean regions dissolved into one feature
#   world_borders : all region borders as three MULTILINESTRING
#                   features by type:
#                     land  - land on both sides (e.g. Europe / Asia)
#                     ocean - ocean on both sides (e.g. Indian Ocean /
#                             Southern Ocean)
#                     coast - land on one side, ocean on the other
#
# Original data: World Geographic Regions, Zenodo,
#   https://doi.org/10.5281/zenodo.10778079
#
# Run from the package root:  source("data-raw/world_regions.R")
# ------------------------------------------------------------------

library(sf)

in_file <- file.path(
  "..", "data_input", "Guilherme_World_Geographic_Regions",
  "World_Geographic_Regions_srcRes_0.01_CRS_54099_res10000_focal3.gpkg"
)

x <- st_read(in_file, quiet = TRUE)
stopifnot(all(st_is_valid(x)))

# Use the official CRS code if this PROJ knows it (PROJ >= 9.6.2). The
# GeoPackage stores an equivalent WKT ("WGS_1984_Spilhaus_Ocean_Map_in_Square").
if (!is.na(suppressWarnings(st_crs("ESRI:54099")))) {
  x <- st_set_crs(x, st_crs("ESRI:54099"))
}
st_geometry(x) <- "geometry"

names(x)[names(x) == "Region"] <- "region"
x$id <- as.integer(x$id)
x <- x[order(x$id), ]

# ---- close the gap at the border of the square ----------------------
# The source raster has 10 km cells, so the polygons stop at +-16 680 km,
# 12 km before the border of the Spilhaus square (+-16 692 km). The copies
# made by spilhaus_extend() would leave an empty strip along every edge.
# 1. Move the vertices of the outer row exactly onto the border.
h <- 16692000
snap <- function(m) {
  out <- abs(m[, 1:2]) >= 16679000
  m[, 1:2][out] <- sign(m[, 1:2][out]) * h
  m
}
st_geometry(x) <- st_sfc(lapply(st_geometry(x), function(g) {
  structure(rapply(unclass(g), snap, classes = "matrix", how = "replace"),
            class = class(g))
}), crs = st_crs(x))
x <- st_make_valid(x)

# 2. Add the remaining small holes along the border (cells the source raster
#    left empty) to the neighbouring region with the longest shared border.
#    The large undefined areas in the corners of the square stay empty.
square <- st_as_sfc(st_bbox(c(xmin = -h, ymin = -h, xmax = h, ymax = h)))
st_crs(square) <- st_crs(x)
holes <- st_cast(st_difference(square, st_union(x)), "POLYGON")
holes <- holes[as.numeric(st_area(holes)) < 1e10]  # < 10 000 km2
for (i in seq_along(holes)) {
  shared <- vapply(seq_len(nrow(x)), function(j) {
    s <- st_intersection(st_boundary(holes[i]), st_boundary(st_geometry(x)[j]))
    if (length(s) == 0) 0 else sum(as.numeric(st_length(s)))
  }, numeric(1))
  if (max(shared) == 0) next
  j <- which.max(shared)
  st_geometry(x)[j] <- st_union(st_geometry(x)[j], holes[i])
}
x <- st_make_valid(x)
st_geometry(x) <- st_cast(st_geometry(x), "MULTIPOLYGON")

# ---- land / ocean -------------------------------------------------
is_ocean <- grepl("\\bOcean\\b|\\bSeas?\\b|Mediterranean", x$region)
x$type <- ifelse(is_ocean, "ocean", "land")

world_regions <- x[, c("id", "region", "type")]
rownames(world_regions) <- NULL

# ---- dissolved land and ocean -------------------------------------
dissolve <- function(type) {
  st_sf(type = type,
        geometry = st_cast(st_union(x[x$type == type, ]), "MULTIPOLYGON"))
}
world_land  <- dissolve("land")
world_ocean <- dissolve("ocean")

# ---- borders --------------------------------------------------------
# Shared edges of neighbouring polygons. The rasterised source gives
# identical vertices on both sides, so the intersections are exact.
# Edges on the outline of the Spilhaus square are no borders and are
# never shared, so they drop out automatically.
as_lines <- function(s) {
  types <- st_geometry_type(s)
  if (any(types == "GEOMETRYCOLLECTION")) {
    s <- st_collection_extract(s, "LINESTRING", warn = FALSE)
  } else {
    s <- s[types %in% c("LINESTRING", "MULTILINESTRING")]
  }
  st_cast(st_line_merge(st_union(s)), "MULTILINESTRING")
}

# land / land and ocean / ocean: edges shared by two regions of one type
same_type_borders <- function(type) {
  y <- st_geometry(x[x$type == type, ])
  parts <- list()
  for (i in seq_len(length(y) - 1)) {
    for (j in seq(i + 1, length(y))) {
      s <- st_intersection(st_boundary(y[i]), st_boundary(y[j]))
      if (length(s) > 0 && !all(st_is_empty(s))) parts[[length(parts) + 1]] <- s
    }
  }
  as_lines(do.call(c, parts))
}

# coast: edges shared by the dissolved land and the dissolved ocean
coast <- as_lines(st_intersection(st_boundary(st_geometry(world_land)),
                                  st_boundary(st_geometry(world_ocean))))

world_borders <- st_sf(
  type = c("land", "ocean", "coast"),
  geometry = c(same_type_borders("land"), same_type_borders("ocean"), coast)
)

# ---- save ---------------------------------------------------------
usethis::use_data(world_regions, world_land, world_ocean, world_borders,
                  overwrite = TRUE, compress = "xz", version = 2)
