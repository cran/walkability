## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 6,
  fig.height = 4.5,
  fig.align = "center"
)

## -----------------------------------------------------------------------------
library(walkability)
library(sf)

data(streets_cusco)
diag <- walk_diagnose_network(streets_cusco, snap_search_radius_m = 5.0)
print(diag)

## -----------------------------------------------------------------------------
net <- walk_build_network(
  data = streets_cusco,
  walk_speed_kmh = 4.5,
  repair = TRUE,
  snap_tolerance_m = 5.0,
  planarize = TRUE,
  keep_components = "largest",
  verbose = FALSE
)
print(net)

## -----------------------------------------------------------------------------
reach <- walk_compute_reach(net, time_min = 10.0, verbose = FALSE)
print(reach)
plot(reach)

## -----------------------------------------------------------------------------
coords <- st_coordinates(net$nodes)
origin_xy <- coords[1, 1:2]
dest_xy   <- coords[50, 1:2]

route <- walk_shortest_path(net, from = origin_xy, to = dest_xy)
print(route)

iso <- walk_isochrone(net, origin = origin_xy, time_min = c(5, 10), rings = TRUE)
plot(iso)

## -----------------------------------------------------------------------------
sample_pois <- net$nodes[seq(1, min(100, nrow(net$nodes)), by = 20), ]
sample_pois$category <- rep(c("food", "health", "parks", "transit", "education"), length.out = nrow(sample_pois))

ws <- walk_score(
  network = net,
  pois = sample_pois,
  category_col = "category",
  time_min = 10.0,
  decay = "exponential",
  verbose = FALSE
)
print(ws)

hex_grid <- walk_aggregate_grid(ws, cellsize_m = 250, hex = TRUE)
plot(hex_grid)

## -----------------------------------------------------------------------------
bw <- walk_betweenness(net, radius_m = 800)
print(bw)
plot(bw)

