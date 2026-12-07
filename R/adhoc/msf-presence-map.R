# ! MSF presence in the affected provinces, for the seminar deck (deck/)
# Ad hoc: sites where MSF works (list hand-supplied, December 2026) on this
# project's admin levels (geobase adm1).
# Output: deck/img/map-msf-presence.png (slide "MSF: heavily engaged across
# the response").
#
# Site coordinates: OpenStreetMap place nodes (towns, cities, villages) where
# the name is unambiguous, otherwise the centroid of the health area (geobase
# adm3) or health zone (adm2) of that name. Fixed here so the map does not
# depend on Overpass / the geobase version.

source(here::here("R", "0_global.R")) # adm1, paths
source(here::here("R", "adhoc", "deck-style.R")) # deck_cols, deck_font, deck_img_dir

sf::sf_use_s2(FALSE) # planar crops on lon/lat

#* Sites --------------------------------------------------------------------
# hub = labelled on the map (provincial capitals and main cities); other
# sites are shown as dots only
sites <- tibble::tribble(
  ~site,       ~lon,    ~lat,    ~hub,  ~src,
  # Nord-Kivu
  "Goma",      29.226, -1.667,   TRUE,  "OSM city",
  "Masisi",    28.817, -1.397,   FALSE, "OSM town",
  "Walikale",  28.076, -1.430,   FALSE, "OSM town",
  "Katsiru",   29.108, -1.121,   FALSE, "OSM village",
  "Mweso",     29.017, -1.108,   FALSE, "OSM town",
  "Bambu",     29.227, -1.083,   FALSE, "OSM town (Rutshuru territory)",
  "Rutshuru",  29.446, -1.187,   FALSE, "OSM town",
  "Kibirizi",  29.203, -0.908,   FALSE, "OSM town",
  "Kayna",     29.173, -0.609,   FALSE, "OSM village",
  "Musienene", 29.064,  0.021,   FALSE, "health zone centroid",
  "Butembo",   29.292,  0.125,   TRUE,  "OSM city",
  "Beni",      29.465,  0.494,   TRUE,  "OSM city",
  "Oicha",     29.517,  0.697,   FALSE, "OSM town",
  # Sud-Kivu
  "Bukavu",    28.860, -2.506,   TRUE,  "OSM city",
  # Ituri
  "Bunia",     30.248,  1.562,   TRUE,  "OSM city",
  "Gety",      30.167,  1.222,   FALSE, "health area centroid (Gethy)",
  "Mongbwalu", 30.046,  1.937,   FALSE, "OSM town",
  "Drodro",    30.556,  1.758,   FALSE, "OSM village",
  "Fataki",    30.583,  1.988,   FALSE, "OSM village",
  "Dala",      30.192,  1.980,   FALSE, "OSM village",
  "Lalo",      30.277,  1.934,   FALSE, "OSM village (Bambu health zone)",
  "Zengo",     30.211,  1.956,   FALSE, "OSM village",
  "Nia-Nia",   27.607,  1.407,   FALSE, "OSM town",
  # Tshopo
  "Kisangani", 25.206,  0.518,   TRUE,  "OSM city",
  # Haut-Uele
  "Isiro",     27.621,  2.774,   TRUE,  "OSM city",
  "Pawa",      27.727,  2.512,   FALSE, "health area centroid",
  "Babonde",   27.587,  2.260,   FALSE, "OSM town",
  "Bolebole",  27.203,  2.070,   FALSE, "health area centroid",
  # Nord-Ubangi
  "Yakoma",    22.445,  4.106,   FALSE, "OSM city",
  "Wapinda",   22.803,  3.678,   FALSE, "OSM village",
  "Ngama",     22.628,  3.479,   FALSE, "health area centroid"
)
# not placed: "Bafwabaye" (no match in OSM or the geobase)

sites_sf <- sf::st_as_sf(sites, coords = c("lon", "lat"), crs = 4326, remove = FALSE)

#* Provinces ----------------------------------------------------------------
map_bbox <- c(xmin = 21.4, ymin = -3.0, xmax = 31.3, ymax = 5.2)

# union of the provinces, slivers between them closed (small out / in buffer)
drc <- adm1 |>
  sf::st_make_valid() |>
  sf::st_union() |>
  sf::st_buffer(0.01) |>
  sf::st_buffer(-0.01) |>
  sf::st_sf(geometry = _)

# provinces with at least one MSF site
prov <- adm1 |>
  sf::st_make_valid() |>
  dplyr::mutate(msf = lengths(sf::st_intersects(geometry, sites_sf)) > 0)

cli::cli_alert_info(
  "Provinces with MSF sites: {.val {sort(prov$adm1_name[prov$msf])}}"
)

prov_labels <- prov |>
  dplyr::filter(msf) |>
  dplyr::mutate(label = toupper(adm1_name)) |>
  sf::st_drop_geometry() |>
  dplyr::select(adm1_name, label) |>
  dplyr::left_join(
    tibble::tribble(
      ~adm1_name,    ~x,    ~y,
      "Nord-Ubangi", 21.5,  3.85,
      "Haut-Uele",   27.9,  3.85,
      "Tshopo",      24.6,  1.45,
      "Ituri",       28.55, 1.20,
      "Nord-Kivu",   28.05, -0.62,
      "Sud-Kivu",    27.25, -2.8
    ),
    by = "adm1_name"
  )

# lakes along the eastern border (cache written by butembo-map.R)
osm_lakes_path <- fs::path(
  butembo_project_data_path, "spatiale", "osm", "osm_lakes_bunia_goma.rds"
)
lakes <- if (fs::file_exists(osm_lakes_path)) readRDS(osm_lakes_path) else NULL

#* Map ----------------------------------------------------------------------
# hub label offsets (degrees) and side: right (hjust 0), left (1), centred (0.5)
hub_labels <- sites |>
  dplyr::filter(hub) |>
  dplyr::left_join(
    tibble::tribble(
      ~site,       ~dx,   ~dy,   ~hjust,
      "Isiro",      0.12,  0.08, 0,
      "Kisangani",  0,     0.28, 0.5,
      "Bunia",     -0.14,  0,    1,
      "Beni",      -0.14,  0,    1,
      "Butembo",    0.14,  0,    0,
      "Goma",      -0.14, -0.05, 1,
      "Bukavu",    -0.14,  0,    1
    ),
    by = "site"
  )

map_msf <- ggplot() +
  geom_sf(data = drc, fill = deck_cols$land, colour = NA) +
  geom_sf(
    data = dplyr::filter(prov, msf),
    fill = deck_cols$tint,
    colour = NA
  ) +
  geom_sf(data = prov, fill = NA, colour = deck_cols$rule, linewidth = 0.3) +
  geom_sf(
    data = dplyr::filter(prov, msf),
    fill = NA,
    colour = deck_cols$blue,
    linewidth = 0.35
  ) +
  {
    if (!is.null(lakes)) {
      geom_sf(data = lakes, fill = deck_cols$sky, colour = NA, alpha = 0.6)
    }
  } +
  geom_sf(data = drc, fill = NA, colour = deck_cols$ink, linewidth = 0.35) +
  geom_text(
    data = prov_labels,
    aes(x, y, label = label),
    family = deck_font,
    size = 2.4 - 1 / .pt, # 1 pt smaller than before
    colour = deck_cols$muted,
    fontface = "bold",
    hjust = 0
  ) +
  geom_point(
    data = sites,
    aes(lon, lat),
    shape = 21,
    size = 2.3,
    stroke = 0.4,
    fill = deck_cols$red,
    colour = "white"
  ) +
  # labels placed by hand next to their own dot (repel would drift them onto
  # unlabelled sites); ggrepel only for the white halo, with no repulsion
  ggrepel::geom_text_repel(
    data = hub_labels,
    aes(lon + dx, lat + dy, label = site, hjust = hjust),
    family = deck_font,
    fontface = "bold",
    size = 2.6,
    colour = deck_cols$ink,
    force = 0,
    force_pull = 0,
    min.segment.length = Inf,
    seed = 17,
    bg.colour = "white",
    bg.r = 0.12
  ) +
  coord_sf(
    xlim = map_bbox[c("xmin", "xmax")],
    ylim = map_bbox[c("ymin", "ymax")],
    expand = FALSE
  ) +
  theme_void(base_family = deck_font) +
  theme(
    panel.border = element_rect(fill = NA, colour = deck_cols$rule, linewidth = 0.4),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(0, 0, 0, 0)
  )

if (interactive()) map_msf

map_path <- fs::path(deck_img_dir, "map-msf-presence.png")

map_h <- 4.0
map_w <- map_h * diff(map_bbox[c("xmin", "xmax")]) / diff(map_bbox[c("ymin", "ymax")])

ggsave(
  map_path,
  map_msf,
  width = map_w,
  height = map_h,
  dpi = 600,
  device = ragg::agg_png,
  bg = "white"
)

cli::cli_alert_success("Saved {.file {map_path}}")
