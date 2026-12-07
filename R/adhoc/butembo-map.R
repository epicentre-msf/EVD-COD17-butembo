# ! Butembo in its regional setting, for the seminar deck (deck/)
# Ad hoc: the Bunia - Beni - Butembo - Goma corridor, with this project's
# admin levels (geobase adm1 / adm2) and the main roads from OpenStreetMap.
# Output: deck/img/map-butembo-region.png (slide "Butembo situation").

source(here::here("R", "0_global.R")) # adm1, adm2 (latest geobase), paths
source(here::here("R", "adhoc", "deck-style.R")) # deck_cols, deck_font, deck_img_dir

sf::sf_use_s2(FALSE) # planar crops on lon/lat

# map extent, lon/lat: Bunia (north) to Goma (south)
map_bbox <- c(xmin = 28.55, ymin = -2.10, xmax = 30.95, ymax = 2.05)

#* OSM main roads ---------------------------------------------------------
# Overpass API: trunk / primary / secondary roads in a slightly larger box.
# Cached on SharePoint (spatiale/osm); delete the file to refresh.
osm_dir <- fs::path(butembo_project_data_path, "spatiale", "osm")
osm_roads_path <- fs::path(osm_dir, "osm_main_roads_bunia_goma.rds")

fetch_osm_roads <- function(bbox) {
  # Overpass wants (south, west, north, east)
  box <- paste(bbox[["ymin"]], bbox[["xmin"]], bbox[["ymax"]], bbox[["xmax"]], sep = ",")
  q <- glue::glue(
    '[out:json][timeout:180];',
    'way["highway"~"^(trunk|primary|secondary)$"]({box});',
    'out geom;'
  )

  endpoints <- c(
    "https://overpass-api.de/api/interpreter",
    "https://overpass.kumi.systems/api/interpreter"
  )
  resp <- NULL
  for (u in endpoints) {
    resp <- tryCatch(
      httr2::request(u) |>
        httr2::req_user_agent("R-httr2 deck-map") |>
        httr2::req_body_form(data = q) |>
        httr2::req_timeout(240) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform(),
      error = function(e) {
        cli::cli_alert_warning("{u}: {conditionMessage(e)}")
        NULL
      }
    )
    if (!is.null(resp)) break
  }
  if (is.null(resp)) cli::cli_abort("Overpass API unavailable, try again later")

  ways <- httr2::resp_body_json(resp)$elements

  geoms <- lapply(ways, function(w) {
    xy <- vapply(w$geometry, function(p) c(p$lon, p$lat), numeric(2))
    sf::st_linestring(t(xy))
  })

  sf::st_sf(
    osm_id = vapply(ways, function(w) w$id, numeric(1)),
    highway = vapply(ways, function(w) w$tags$highway, character(1)),
    ref = vapply(ways, function(w) w$tags$ref %||% NA_character_, character(1)),
    geometry = sf::st_sfc(geoms, crs = 4326)
  )
}

if (!fs::file_exists(osm_roads_path)) {
  osm_bbox <- map_bbox + c(-0.1, -0.1, 0.1, 0.1)
  roads_raw <- fetch_osm_roads(osm_bbox)
  fs::dir_create(osm_dir)
  saveRDS(roads_raw, osm_roads_path)
}
roads_raw <- readRDS(osm_roads_path)

cli::cli_alert_info("{nrow(roads_raw)} OSM road segments ({fs::path_file(osm_roads_path)})")

#* OSM lakes ---------------------------------------------------------------
# The DRC - Uganda / Rwanda border runs through Lakes Albert, Edward and Kivu:
# draw them so the border reads as a shore. Lake relations by OSM id; their
# outer member ways are merged and polygonised. Cached next to the roads.
osm_lakes_path <- fs::path(osm_dir, "osm_lakes_bunia_goma.rds")

osm_lake_ids <- c(
  "Lake Albert" = 1110965,
  "Lake Edward" = 940893,
  "Lake George" = 940900,
  "Lake Kivu" = 9072
)

fetch_osm_lakes <- function(ids) {
  q <- glue::glue(
    "[out:json][timeout:180];relation(id:{paste(ids, collapse = ',')});out geom;"
  )
  resp <- NULL
  for (u in c("https://overpass-api.de/api/interpreter",
              "https://overpass.kumi.systems/api/interpreter")) {
    resp <- tryCatch(
      httr2::request(u) |>
        httr2::req_user_agent("R-httr2 deck-map") |>
        httr2::req_body_form(data = q) |>
        httr2::req_timeout(240) |>
        httr2::req_retry(max_tries = 3) |>
        httr2::req_perform(),
      error = function(e) {
        cli::cli_alert_warning("{u}: {conditionMessage(e)}")
        NULL
      }
    )
    if (!is.null(resp)) break
  }
  if (is.null(resp)) cli::cli_abort("Overpass API unavailable, try again later")

  rels <- httr2::resp_body_json(resp)$elements

  polys <- lapply(rels, function(r) {
    outer <- Filter(
      function(m) m$type == "way" && m$role %in% c("outer", "") && length(m$geometry) > 1,
      r$members
    )
    lines <- lapply(outer, function(m) {
      xy <- vapply(m$geometry, function(p) c(p$lon, p$lat), numeric(2))
      sf::st_linestring(t(xy))
    })
    sf::st_sfc(lines, crs = 4326) |>
      sf::st_union() |>
      sf::st_line_merge() |>
      sf::st_polygonize() |>
      sf::st_collection_extract("POLYGON") |>
      sf::st_union()
  })

  sf::st_sf(
    osm_id = vapply(rels, function(r) r$id, numeric(1)),
    name = names(ids)[match(vapply(rels, function(r) r$id, numeric(1)), ids)],
    geometry = do.call(c, polys)
  )
}

if (!fs::file_exists(osm_lakes_path)) {
  lakes_raw <- fetch_osm_lakes(osm_lake_ids)
  fs::dir_create(osm_dir)
  saveRDS(lakes_raw, osm_lakes_path)
}
lakes_raw <- readRDS(osm_lakes_path)

#* Layers -----------------------------------------------------------------
# DRC land in the extent (full-detail outline, so the border is clean)
crop_box <- sf::st_bbox(map_bbox, crs = 4326)

drc <- adm1 |>
  sf::st_make_valid() |>
  sf::st_union() |>
  sf::st_crop(crop_box)

prov <- adm1 |>
  sf::st_make_valid() |>
  sf::st_crop(crop_box) |>
  sf::st_set_agr("constant")

hz <- adm2 |>
  filter(adm1_name %in% c("Ituri", "Nord-Kivu", "Sud-Kivu")) |>
  sf::st_make_valid() |>
  simplify_geo(keep = 0.3) |> # rmapshaper, see utils.R
  sf::st_crop(crop_box)

lakes <- lakes_raw |>
  sf::st_make_valid() |>
  sf::st_set_agr("constant") |>
  sf::st_crop(crop_box)

lake_fill <- "#DCEBF7" # between tint and sky: water reads as water, stays quiet

lake_labels <- tibble::tribble(
  ~name,          ~lon,  ~lat,
  "Lake\nEdward", 29.62, -0.33,
  "Lake\nAlbert", 30.70, 1.22,
  "Lake\nKivu",  29.23, -1.97
)

# roads: DRC side only, minor class first so main roads draw on top
roads <- roads_raw |>
  sf::st_set_agr("constant") |>
  sf::st_intersection(drc) |>
  sf::st_difference(sf::st_union(lakes)) |> # no roads across the water
  mutate(highway = factor(highway, levels = c("secondary", "primary", "trunk"))) |>
  arrange(highway)

# cities: the four hubs of the response (OSM place nodes)
cities <- tibble::tribble(
  ~name,     ~lon,    ~lat,    ~focus, ~hjust, ~nudge_x,
  "Bunia",   30.2524, 1.5594,  FALSE,  1,      -0.07,
  "Beni",    29.4734, 0.4911,  FALSE,  0,      0.07,
  "Butembo", 29.2891, 0.1415,  TRUE,   1,      -0.08,
  "Goma",    29.2218, -1.6792, FALSE,  0,      0.07
) |>
  sf::st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)

prov_labels <- tibble::tribble(
  ~name,       ~lon,  ~lat,
  "ITURI",     29.75, 1.75,
  "NORD-KIVU", 28.92, -1.02
)

country_labels <- tibble::tribble(
  ~name,    ~lon,  ~lat,
  "UGANDA", 30.55, 0.30,
  "RWANDA", 29.75, -1.95
)

#* Areas under M23 administration ------------------------------------------
# Health zones listed by hand (pcodes, see adm2), from the team's operational
# knowledge: no public boundary exists. Leave empty to draw no hatching.
# Give the date of the list in the slide caption.
m23_hz <- c(
  "CD6109", # Goma       } city of Goma
  "CD6106", # Karisimbi  }
  "CD6103", # Kayna      } reported by MSF (October 2026) as under AFC/M23
  "CD6127", # Alimbongo  } control during the Ebola response
  "CD6112", # Nyiragongo
  "CD6133", # Kirotshe
  "CD6110", # Masisi
  "CD6119", # Rutshuru
  "CD6120"  # Walikale
)
m23_label <- "Under AFC/M23\ncontrol,\napproximated"

# hatching as plain sf lines (45 degrees, clipped to the zones): vector, no
# pattern support needed from the graphics device
hatch_lines <- function(x, spacing = 0.04) {
  bb <- sf::st_bbox(x)
  span <- (bb[["xmax"]] - bb[["xmin"]]) + (bb[["ymax"]] - bb[["ymin"]])
  offsets <- seq(bb[["ymin"]] - (bb[["xmax"]] - bb[["xmin"]]), bb[["ymax"]], by = spacing)
  lines <- lapply(offsets, function(c0) {
    # y = x - xmin + c0, across the bbox
    sf::st_linestring(rbind(
      c(bb[["xmin"]], c0),
      c(bb[["xmin"]] + span, c0 + span)
    ))
  })
  sf::st_sfc(lines, crs = sf::st_crs(x)) |>
    sf::st_intersection(sf::st_union(x)) |>
    sf::st_collection_extract("LINESTRING")
}

m23_zones <- hz |> filter(adm2_pcode %in% m23_hz)
unknown_pcodes <- setdiff(m23_hz, hz$adm2_pcode)
if (length(unknown_pcodes)) {
  cli::cli_warn("Not in the map extent / adm2: {unknown_pcodes}")
}
has_m23 <- nrow(m23_zones) > 0
m23_hatch <- if (has_m23) hatch_lines(m23_zones) else NULL

# legend key for the hatching, right-hand blank side, between scale bar and roads
# all keys share one left edge (legend_x, map units) with the roads legend:
# key box = legend key width, text after the legend's key-text spacing
legend_x <- 30.12
pt_deg <- diff(map_bbox[c("xmin", "xmax")]) / (2.9 * 72) # 1 pt in degrees (map 2.9 in wide)
key_w <- 12 * pt_deg # = legend.key.width
key_text_x <- legend_x + key_w + 6.5 * pt_deg # = legend.key.spacing.x
key_x <- legend_x
key_y <- -1.30
key_box <- sf::st_sfc(
  sf::st_polygon(list(rbind(
    c(key_x, key_y - 0.06), c(key_x + key_w, key_y - 0.06),
    c(key_x + key_w, key_y + 0.06), c(key_x, key_y + 0.06), c(key_x, key_y - 0.06)
  ))),
  crs = 4326
)
key_hatch <- hatch_lines(key_box, spacing = 0.035)

# 50 km scale bar, in the blank (Uganda) side above the legend (1 deg longitude ~ 111.3 km near the equator)
sb_km <- 50
sb_x0 <- legend_x
sb_y <- -0.95
sb_x1 <- sb_x0 + sb_km / (111.32 * cos(sb_y * pi / 180))

#* Map ------------------------------------------------------------------
map_butembo <- ggplot() +
  geom_sf(data = drc, fill = deck_cols$land, colour = NA) +
  geom_sf(data = lakes, fill = lake_fill, colour = deck_cols$sky, linewidth = 0.2) +
  geom_sf(data = hz, fill = NA, colour = deck_cols$rule, linewidth = 0.15) +
  {
    if (has_m23) {
      list(
        geom_sf(data = m23_hatch, colour = deck_cols$muted, linewidth = 0.2),
        geom_sf(data = m23_zones, fill = NA, colour = deck_cols$muted, linewidth = 0.25),
        geom_sf(data = key_box, fill = "white", colour = deck_cols$muted, linewidth = 0.25),
        geom_sf(data = key_hatch, colour = deck_cols$muted, linewidth = 0.2),
        annotate(
          "text", x = key_text_x, y = key_y, label = glue::glue(m23_label),
          hjust = 0, vjust = 0.5, lineheight = 0.95,
          family = deck_font, size = 6 / .pt, colour = deck_cols$ink
        )
      )
    }
  } +
  geom_sf(data = prov, fill = NA, colour = deck_cols$muted, linewidth = 0.3) +
  geom_sf(data = drc, fill = NA, colour = deck_cols$ink, linewidth = 0.35) +
  geom_sf(
    data = roads,
    aes(linewidth = highway, colour = highway),
    lineend = "round"
  ) +
  scale_linewidth_manual(
    values = c(secondary = 0.15, primary = 0.35, trunk = 0.6),
    labels = c(secondary = "Secondary", primary = "Primary", trunk = "National"),
    breaks = c("trunk", "primary", "secondary"),
    name = "Roads"
  ) +
  scale_colour_manual(
    values = c(secondary = deck_cols$blue, primary = deck_cols$blue, trunk = deck_cols$blue_ink),
    labels = c(secondary = "Secondary", primary = "Primary", trunk = "National"),
    breaks = c("trunk", "primary", "secondary"),
    name = "Roads"
  ) +
  # labels: provinces, neighbours, cities
  geom_text(
    data = prov_labels,
    aes(lon, lat, label = name),
    family = deck_font, size = 2.4, colour = deck_cols$muted, fontface = "bold"
  ) +
  geom_text(
    data = lake_labels,
    aes(lon, lat, label = name),
    family = deck_font, size = 2, colour = deck_cols$blue_ink,
    fontface = "italic", lineheight = 0.9
  ) +
  geom_text(
    data = country_labels,
    aes(lon, lat, label = name),
    family = deck_font, size = 2, colour = deck_cols$muted
  ) +
  geom_sf(
    data = cities,
    aes(size = focus),
    shape = 21, fill = "white", colour = deck_cols$ink, stroke = 0.6
  ) +
  scale_size_manual(values = c(`TRUE` = 3, `FALSE` = 1.9), guide = "none") +
  geom_text(
    data = cities,
    aes(lon + nudge_x, lat, label = name, hjust = hjust, fontface = ifelse(focus, "bold", "plain")),
    family = deck_font, size = 3.4, colour = deck_cols$ink
  ) +
  # scale bar
  annotate("segment", x = sb_x0, xend = sb_x1, y = sb_y, yend = sb_y,
           colour = deck_cols$ink, linewidth = 0.4) +
  annotate("segment", x = c(sb_x0, sb_x1), xend = c(sb_x0, sb_x1),
           y = sb_y - 0.02, yend = sb_y + 0.02, colour = deck_cols$ink, linewidth = 0.4) +
  annotate("text", x = sb_x0, y = sb_y + 0.06, label = paste(sb_km, "km"), hjust = 0,
           family = deck_font, size = 1.9, colour = deck_cols$ink) +
  coord_sf(
    xlim = map_bbox[c("xmin", "xmax")],
    ylim = map_bbox[c("ymin", "ymax")],
    expand = FALSE
  ) +
  theme_void(base_family = deck_font) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(
      (legend_x - map_bbox[["xmin"]]) / diff(map_bbox[c("xmin", "xmax")]),
      0.02
    ),
    legend.justification = c(0, 0),
    legend.margin = margin(0, 0, 0, 0),
    legend.key.spacing.x = unit(5.5, "pt"),
    legend.title = element_text(size = 6, colour = deck_cols$muted),
    legend.text = element_text(size = 6, colour = deck_cols$ink),
    legend.key.width = unit(12, "pt"),
    legend.key.height = unit(8, "pt"),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

#* Inset: DRC, top right ---------------------------------------------------
cod_adm1 <- adm1 |>
  simplify_geo(keep = 0.05) |> # rmapshaper, see utils.R
  mutate(shown = adm1_name %in% c("Ituri", "Nord-Kivu"))

cod_adm0 <- adm1 |>
  sf::st_make_valid() |>
  sf::st_union() |>
  simplify_geo(keep = 0.05)

extent_rect <- sf::st_as_sfc(crop_box)

map_inset <- ggplot() +
  geom_sf(data = cod_adm1, aes(fill = shown), colour = "white", linewidth = 0.1) +
  geom_sf(data = cod_adm0, fill = NA, colour = deck_cols$muted, linewidth = 0.2) +
  geom_sf(data = extent_rect, fill = NA, colour = deck_cols$blue_ink, linewidth = 0.4) +
  scale_fill_manual(
    values = c(`TRUE` = deck_cols$sky, `FALSE` = deck_cols$land),
    guide = "none"
  ) +
  coord_sf(datum = NA, expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", colour = deck_cols$rule, linewidth = 0.3)
  )

# inset outside the map, top right: its own column, next to the panel
cod_bb <- sf::st_bbox(cod_adm0)
cod_ratio <- (cod_bb[["ymax"]] - cod_bb[["ymin"]]) / (cod_bb[["xmax"]] - cod_bb[["xmin"]])

map_w <- 2.9 # inches, map panel
map_h <- 5.0
inset_w <- 0.95 # inches
gap_w <- 0.08
inset_h <- inset_w * cod_ratio

# room for the inset in the right margin, then place it relative to the map
# panel (align_to = "panel", x beyond 1 = right of the panel): bottom edges
# aligned, lower right
fig_w <- map_w + gap_w + inset_w
map_h <- map_w * diff(map_bbox[c("ymin", "ymax")]) / diff(map_bbox[c("xmin", "xmax")])

map_butembo <- (map_butembo +
  theme(plot.margin = margin(0, gap_w + inset_w, 0, 0, unit = "in"))) +
  patchwork::inset_element(
    map_inset,
    left = 1 + gap_w / map_w,
    bottom = 0,
    right = 1 + (gap_w + inset_w) / map_w,
    top = inset_h / map_h,
    align_to = "panel",
    clip = FALSE
  )

if (interactive()) map_butembo

map_butembo_path <- fs::path(deck_img_dir, "map-butembo-region.png")

ggsave(
  map_butembo_path,
  map_butembo,
  width = fig_w,
  height = map_h,
  dpi = 600,
  device = ragg::agg_png,
  bg = "white"
)

# trim the white margin the fixed-aspect panel leaves around the figure, so
# the image edges are the map edges (aligns with photos on the slide)
img <- png::readPNG(map_butembo_path)
ink <- apply(img[, , 1:3, drop = FALSE] < 0.97, c(1, 2), any)
rows <- range(which(rowSums(ink) > 0))
cols <- range(which(colSums(ink) > 0))
png::writePNG(img[rows[1]:rows[2], cols[1]:cols[2], ], map_butembo_path, dpi = 600)

cli::cli_alert_success("Saved {.file {map_butembo_path}}")
