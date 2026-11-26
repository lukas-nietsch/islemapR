# ------------------------------------------------------------------
# Build the package dataset `world_labels`: label points for the
# continents and oceans of `world_regions`, placed by hand so that the
# labels do not overlap (e.g. Baltic Sea / Europe, Southern Ocean /
# Antarctica) and sit in the visual centre of each region.
#
# Positions are Spilhaus coordinates (ESRI:54099) in km. Every point
# must lie inside its region (checked below and in the package tests).
#
# Run from the package root after data-raw/world_regions.R:
#   source("data-raw/world_labels.R")
# ------------------------------------------------------------------

library(sf)
load("data/world_regions.rda")

labels <- read.csv(text = "
region,label,rank,x_km,y_km
Africa,Africa,1,-3600,2800
Antarctica,Antarctica,1,-200,-3300
Arctic Ocean,Arctic Ocean,1,-6300,12300
Asia,Asia,1,6800,9800
Australia,Australia,1,4800,-800
Baltic Sea,Baltic Sea,2,-5400,8700
Europe,Europe,1,-3300,9300
Indian Ocean,Indian Ocean,1,1800,2000
Mediterranean Region,Mediterranean Sea,2,-4000,6600
North America,North America,1,-13000,12000
North Atlantic Ocean,North Atlantic\\nOcean,1,-10000,6500
North Pacific Ocean,North Pacific\\nOcean,1,12000,-5300
Oceania,Oceania,2,3700,-3700
South America,South America,1,-12500,-6200
South Atlantic Ocean,South Atlantic\\nOcean,1,-6300,-2500
South China and Easter Archipelagic Seas,South China and Eastern\\nArchipelagic Seas,2,6300,3800
South Pacific Ocean,South Pacific\\nOcean,1,2000,-7800
Southern Ocean,Southern Ocean,1,-500,-5900
", strip.white = TRUE)
labels$label <- gsub("\\\\n", "\n", labels$label)

stopifnot(setequal(labels$region, world_regions$region))
labels$type <- world_regions$type[match(labels$region, world_regions$region)]
labels$x <- labels$x_km * 1000
labels$y <- labels$y_km * 1000

world_labels <- st_as_sf(
  labels[, c("label", "region", "type", "rank", "x", "y")],
  coords = c("x", "y"), remove = FALSE, crs = st_crs(world_regions)
)
world_labels <- world_labels[order(world_labels$type, world_labels$rank,
                                   world_labels$region), ]
rownames(world_labels) <- NULL

# every label point lies inside its region
inside <- mapply(function(i) {
  r <- world_regions[world_regions$region == world_labels$region[i], ]
  lengths(st_intersects(world_labels[i, ], r)) > 0
}, seq_len(nrow(world_labels)))
if (!all(inside)) {
  stop("Label points outside their region: ",
       paste(world_labels$region[!inside], collapse = ", "))
}

usethis::use_data(world_labels, overwrite = TRUE, compress = "xz", version = 2)
