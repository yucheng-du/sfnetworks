# Run with sfnetworks at fe6edf8 (main) or e878695 (PR #296).
# An optional command-line argument supplies a local copy of the GeoPackage.
library(sf)
library(sfnetworks)
library(tidygraph)

url <- paste0("https://raw.githubusercontent.com/luukvdmeer/sfnetworks-workshop/",
              "b5c4442f27289f67e09f9e6460c9bc325bb4a573/",
              "data/south-africa/cape-town/cape_town_osm_roads.gpkg")
args <- commandArgs(trailingOnly = TRUE)
roads <- read_sf(if (length(args)) args[1] else url)

# Undirected graph edges can match either orientation of their linestrings.
count_mismatches <- function(net) {
  nodes <- st_coordinates(st_as_sf(net, "nodes"))[, 1:2, drop = FALSE]
  edges <- st_as_sf(net, "edges")
  lines <- st_geometry(edges)
  start <- do.call(rbind, lapply(lines, function(x) x[1, 1:2]))
  end <- do.call(rbind, lapply(lines, function(x) x[nrow(x), 1:2]))
  from <- nodes[edges$from, , drop = FALSE]
  to <- nodes[edges$to, , drop = FALSE]
  same_xy <- function(a, b) rowSums(abs(a - b)) < 1e-10
  match <- same_xy(start, from) & same_xy(end, to)
  if (!igraph::is_directed(net)) {
    match <- match | (same_xy(start, to) & same_xy(end, from))
  }
  c(edges = length(lines), mismatches = sum(!match))
}

for (directed in c(TRUE, FALSE)) {
  net <- as_sfnetwork(roads, directed = directed)
  sub <- subdivide_edges(net)
  smoothed <- convert(sub, to_spatial_smooth)
  cat(if (directed) "Directed\n" else "Undirected\n")
  print(rbind(original = count_mismatches(net), subdivided = count_mismatches(sub),
              smoothed = count_mismatches(smoothed)))
  if (!directed) print(st_as_sf(sub, "edges")[2943, c("name", "from", "to")])
}
