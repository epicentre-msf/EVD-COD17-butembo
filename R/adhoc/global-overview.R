# ! Global overview figures for the B-IDDE seminar deck (deck/)
# Ad hoc: national context of the outbreak, from the latest aggregated MoH
# data compiled by the evd-2026-app pipeline (evd-2026-app/data-raw/data.R),
# which drops a dated copy of the dashboard data on SharePoint:
#   Data and Tools/Data/data/dashboard/bvd-dashboard-data-<timestamp>.rds
#   = list(cumulative = df_cases, new = df_daily, stats = summary_stats)
#
# Figures are styled to match the deck theme (deck/theme.scss): IBM Plex Sans,
# navy ink, pastel blues. Saved to deck/img/.

source(here::here("R", "0_global.R")) # adm1 (latest geobase), paths, packages

#* Deck style -----------------------------------------------------------
source(here::here("R", "adhoc", "deck-style.R")) # deck_cols, deck_font, deck_img_dir

#* Latest aggregated data -------------------------------------------------
dashboard_dir <- fs::path(
  onedrive,
  "Epi Platform-BVD – Data and Tools - Documents",
  "Data",
  "data",
  "dashboard"
)

# file names carry a yyyymmdd_hhmmss stamp, so the max is the latest
agg_path <- fs::dir_ls(dashboard_dir, glob = "*bvd-dashboard-data-*.rds") |>
  max()

agg <- readRDS(agg_path)

agg_asof <- max(agg$cumulative$count_cumul_asof, na.rm = TRUE)

cli::cli_alert_info(
  "Aggregated data: {.file {fs::path_file(agg_path)}} (counts as of {agg_asof})"
)

#* Affected provinces (DRC) -----------------------------------------------
# one row per health zone (latest cumulative count); a province is affected
# if it has at least one confirmed case
prov_counts <- agg$cumulative |>
  filter(country == "COD", !is.na(adm1_pcode)) |>
  summarise(
    cases_confirmed = sum(cases_confirmed, na.rm = TRUE),
    deaths_confirmed = sum(deaths_confirmed, na.rm = TRUE),
    n_hz = n_distinct(adm2_pcode, na.rm = TRUE),
    .by = c(adm1_pcode, admin1)
  ) |>
  filter(cases_confirmed > 0) |>
  arrange(desc(cases_confirmed))

prov_counts

cli::cli_alert_info(
  "{nrow(prov_counts)} affected provinces, {sum(prov_counts$n_hz)} health zones"
)

#* Map: DRC and affected provinces ----------------------------------------
cod_adm1 <- adm1 |>
  simplify_geo(keep = 0.05) |> # rmapshaper, see utils.R
  left_join(prov_counts, by = "adm1_pcode") |>
  mutate(affected = !is.na(cases_confirmed))

# affected health zones: one dot per zone, area ~ confirmed cases
hz_cases <- agg$cumulative |>
  filter(country == "COD", !is.na(adm2_pcode)) |>
  summarise(cases_confirmed = sum(cases_confirmed, na.rm = TRUE), .by = adm2_pcode) |>
  filter(cases_confirmed > 0)

hz_dots <- adm2 |>
  inner_join(hz_cases, by = "adm2_pcode") |>
  st_make_valid() |>
  st_set_agr("constant") |>
  st_transform(32735) |> # planar, for st_point_on_surface()
  st_point_on_surface() |>
  st_transform(4326) |>
  arrange(desc(cases_confirmed)) # large dots first, small ones drawn on top

# every affected zone should match the geobase
hz_unmatched <- setdiff(hz_cases$adm2_pcode, hz_dots$adm2_pcode)
if (length(hz_unmatched) > 0) {
  cli::cli_alert_warning("Health zones not in geobase: {hz_unmatched}")
}

# national outline from the full-detail provinces: dissolving the simplified
# ones leaves slivers along internal borders
cod_adm0 <- adm1 |>
  st_make_valid() |>
  st_union() |>
  st_sf() |>
  simplify_geo(keep = 0.05)

# labels anchored inside each affected province
prov_labels <- cod_adm1 |>
  filter(affected) |>
  st_set_agr("constant") |>
  st_transform(32735) |> # UTM 35S: planar, for st_point_on_surface()
  st_point_on_surface() |>
  st_transform(4326)

# hand nudges (degrees lon, lat) where neighbouring labels collide
label_nudge <- tribble(
  ~adm1_name, ~dx, ~dy,
  "Sud-Ubangi", -0.3, -1.1,
  "Nord-Kivu", -0.2, -1.0 # below the cluster of dots
)

prov_labels <- prov_labels |>
  left_join(label_nudge, by = "adm1_name") |>
  mutate(
    geometry = st_geometry(prov_labels) +
      cbind(coalesce(dx, 0), coalesce(dy, 0)) |>
        split(seq_len(n())) |>
        lapply(st_point) |>
        st_sfc()
  ) |>
  st_set_crs(4326)

map_provinces <- ggplot() +
  # provinces: affected ones lightly tinted, limits visible
  geom_sf(
    data = cod_adm1,
    aes(fill = affected),
    colour = deck_cols$rule,
    linewidth = 0.3
  ) +
  geom_sf(
    data = cod_adm0,
    fill = NA,
    colour = deck_cols$muted,
    linewidth = 0.3
  ) +
  # health-zone dots, area proportional to confirmed cases
  geom_sf(
    data = hz_dots,
    aes(size = cases_confirmed),
    shape = 21,
    fill = deck_cols$blue,
    colour = deck_cols$blue_ink,
    alpha = 0.85,
    stroke = 0.2
  ) +
  geom_sf_text(
    data = prov_labels,
    aes(label = adm1_name),
    fun.geometry = identity, # already points
    family = deck_font,
    fontface = "bold",
    size = 2.6,
    colour = deck_cols$ink
  ) +
  scale_fill_manual(
    values = c(`TRUE` = deck_cols$tint, `FALSE` = deck_cols$land),
    guide = "none"
  ) +
  scale_size_area(
    name = "Confirmed cases\nby health zone",
    max_size = 9,
    breaks = c(10, 100, 1000),
    labels = scales::label_comma()
  ) +
  coord_sf(datum = NA, expand = FALSE) +
  theme_void(base_family = deck_font) +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    # legend in the empty west of the country
    legend.position = "inside",
    legend.position.inside = c(0.02, 0.06),
    legend.justification = c(0, 0),
    legend.title = element_text(size = 6, colour = deck_cols$muted, lineheight = 1),
    legend.text = element_text(size = 6, colour = deck_cols$ink),
    legend.key.spacing.y = unit(0, "pt"),
    legend.key.size = unit(10, "pt")
  ) +
  guides(size = guide_legend(
    override.aes = list(fill = deck_cols$blue, colour = deck_cols$blue_ink)
  ))

if (interactive()) {
  map_provinces
}

map_provinces_path <- fs::path(deck_img_dir, "map-drc-provinces.png")

ggsave(
  map_provinces_path,
  map_provinces,
  device = ragg::agg_png,
  # sized for the slide's figure box (~700x400 px) so text renders at slide
  # scale; dpi high for a crisp projection
  width = 3.6,
  height = 3.4,
  dpi = 600,
  bg = "white"
)

cli::cli_alert_success("Map saved to {.path {map_provinces_path}}")

#* Map: zoom on the east (Ituri, Nord-Kivu, Sud-Kivu) + DRC inset ----------
# extent in lon/lat; the east margin (Uganda, left blank) holds the inset
# top-right and the legend bottom-right
zoom_bbox <- c(xmin = 25.2, ymin = -5.1, xmax = 34.0, ymax = 3.9)

zoom_rect <- st_bbox(zoom_bbox, crs = 4326) |>
  st_as_sfc()

# province labels placed inside the visible part of each affected province
suppressMessages(sf_use_s2(FALSE)) # planar crop on lon/lat is fine at this scale
zoom_labels <- cod_adm1 |>
  filter(affected) |>
  st_make_valid() |>
  st_set_agr("constant") |>
  st_crop(zoom_rect) |>
  st_set_agr("constant") |>
  st_transform(32735) |>
  st_point_on_surface() |>
  st_transform(4326)
suppressMessages(sf_use_s2(TRUE))

# hand nudges (degrees lon, lat) to keep names clear of the dot clusters
zoom_nudge <- tribble(
  ~adm1_name, ~dx, ~dy,
  "Ituri", -1.2, -0.35,
  "Nord-Kivu", 0, 0
)

zoom_labels <- zoom_labels |>
  left_join(zoom_nudge, by = "adm1_name") |>
  mutate(
    geometry = st_geometry(zoom_labels) +
      cbind(coalesce(dx, 0), coalesce(dy, 0)) |>
        split(seq_len(n())) |>
        lapply(st_point) |>
        st_sfc()
  ) |>
  st_set_crs(4326)

# health-zone limits of the affected provinces, drawn faintly
zoom_hz <- adm2 |>
  filter(adm1_pcode %in% prov_counts$adm1_pcode) |>
  simplify_geo(keep = 0.1)

map_zoom <- ggplot() +
  geom_sf(
    data = cod_adm1,
    aes(fill = affected),
    colour = NA
  ) +
  geom_sf(
    data = zoom_hz,
    fill = NA,
    colour = deck_cols$rule,
    linewidth = 0.12
  ) +
  geom_sf(
    data = cod_adm1,
    fill = NA,
    colour = "#AFC4D6",
    linewidth = 0.35
  ) +
  geom_sf(
    data = cod_adm0,
    fill = NA,
    colour = deck_cols$muted,
    linewidth = 0.4
  ) +
  geom_sf(
    data = hz_dots,
    aes(size = cases_confirmed),
    shape = 21,
    fill = deck_cols$blue,
    colour = deck_cols$blue_ink,
    alpha = 0.85,
    stroke = 0.25
  ) +
  geom_sf_text(
    data = zoom_labels,
    aes(label = adm1_name),
    fun.geometry = identity,
    family = deck_font,
    fontface = "bold",
    size = 2.6,
    colour = deck_cols$ink
  ) +
  scale_fill_manual(
    values = c(`TRUE` = deck_cols$tint, `FALSE` = deck_cols$land),
    guide = "none"
  ) +
  scale_size_area(
    name = "Confirmed cases\nby health zone",
    max_size = 11,
    breaks = c(10, 100, 1000),
    labels = scales::label_comma()
  ) +
  coord_sf(
    xlim = zoom_bbox[c("xmin", "xmax")],
    ylim = zoom_bbox[c("ymin", "ymax")],
    datum = NA,
    expand = FALSE
  ) +
  theme_void(base_family = deck_font) +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    # legend bottom-right, outside DRC (Lake Tanganyika / Tanzania side)
    legend.position = "inside",
    legend.position.inside = c(0.99, 0.01),
    legend.justification = c(1, 0),
    legend.title = element_text(size = 6, colour = deck_cols$muted, lineheight = 1),
    legend.text = element_text(size = 6, colour = deck_cols$ink),
    legend.key.spacing.y = unit(0, "pt"),
    legend.key.size = unit(10, "pt")
  ) +
  guides(size = guide_legend(
    override.aes = list(fill = deck_cols$blue, colour = deck_cols$blue_ink)
  ))

# inset: all of DRC, affected provinces tinted, zoom extent outlined
map_inset <- ggplot() +
  geom_sf(
    data = cod_adm1,
    aes(fill = affected),
    colour = "white",
    linewidth = 0.1
  ) +
  geom_sf(data = cod_adm0, fill = NA, colour = deck_cols$muted, linewidth = 0.2) +
  geom_sf(data = zoom_rect, fill = NA, colour = deck_cols$blue_ink, linewidth = 0.4) +
  scale_fill_manual(
    values = c(`TRUE` = deck_cols$sky, `FALSE` = deck_cols$land),
    guide = "none"
  ) +
  coord_sf(datum = NA, expand = FALSE) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "white", colour = deck_cols$rule, linewidth = 0.3)
  )

map_zoom_inset <- map_zoom +
  patchwork::inset_element(
    map_inset,
    left = 0.73,
    bottom = 0.72,
    right = 0.995,
    top = 0.995,
    align_to = "panel"
  )

if (interactive()) {
  map_zoom_inset
}

map_zoom_path <- fs::path(deck_img_dir, "map-east-zoom.png")

ggsave(
  map_zoom_path,
  map_zoom_inset,
  device = ragg::agg_png,
  # aspect of the zoom extent (8.8° x 9°); shown 500 px tall on the slide,
  # so text sizes render at slide scale
  width = 3.4,
  height = 3.5,
  dpi = 600,
  bg = "white"
)

cli::cli_alert_success("Zoom map saved to {.path {map_zoom_path}}")

#* Interactive weekly map: data for the deck ---------------------------------
# New confirmed cases per health zone and ISO week (Monday start), exported
# with pre-projected SVG geometry as deck/data/hz-weekly.js. The slide's
# component (deck/js/hz-weekly-map.js) draws it with a week slider + play.
# A .js file (window.HZ_WEEKLY = {...}) rather than .json so the deck also
# works opened from disk (file://), where fetch() is blocked.

hz_daily <- agg$new |>
  filter(country == "COD", type == "confirmed", indicator == "cases")

# cases reported without a health zone can't be mapped; they still count in
# the weekly national totals
hz_daily_unmapped <- sum(hz_daily$value[is.na(hz_daily$adm2_pcode)])
cli::cli_alert_info(
  "{hz_daily_unmapped} new confirmed case{?s} without a health zone (totals only)"
)

hz_weekly <- hz_daily |>
  mutate(week_start = lubridate::floor_date(date, "week", week_start = 1)) |>
  summarise(cases = sum(value, na.rm = TRUE), .by = c(adm2_pcode, week_start))

weeks <- tibble(
  week_start = seq(min(hz_weekly$week_start), max(hz_weekly$week_start), by = "week")
) |>
  left_join(
    hz_weekly |> summarise(total = sum(cases), .by = week_start),
    by = "week_start"
  ) |>
  mutate(
    total = coalesce(total, 0),
    week_end = week_start + 6,
    # weeks not fully covered by the data (first/last)
    partial = week_start < min(hz_daily$date) | week_end > max(hz_daily$date),
    iso = paste0("W", lubridate::isoweek(week_start)),
    label = format(week_start, "%d %b") |> sub("^0", "", x = _)
  )

# one row per mapped health zone with any case, counts as a vector over weeks
hz_series <- hz_weekly |>
  filter(!is.na(adm2_pcode)) |>
  tidyr::complete(adm2_pcode, week_start = weeks$week_start, fill = list(cases = 0)) |>
  arrange(adm2_pcode, week_start) |>
  summarise(cases = list(cases), .by = adm2_pcode) |>
  filter(map_lgl(cases, \(x) sum(x) > 0))

# -- projection: lon/lat -> SVG units (plate carrée; DRC straddles the
#    equator so distortion is negligible), y flipped, width 1000
svg_bbox <- st_bbox(cod_adm0)
svg_k <- 1000 / (svg_bbox[["xmax"]] - svg_bbox[["xmin"]])
svg_w <- 1000
svg_h <- round((svg_bbox[["ymax"]] - svg_bbox[["ymin"]]) * svg_k)

svg_xy <- function(lon, lat) {
  list(
    x = round((lon - svg_bbox[["xmin"]]) * svg_k, 1),
    y = round((svg_bbox[["ymax"]] - lat) * svg_k, 1)
  )
}

# sf polygons -> one SVG path string per feature ("M x y L ... Z" per ring)
svg_paths <- function(x) {
  map_chr(st_geometry(st_cast(x, "MULTIPOLYGON")), function(g) {
    xy <- st_coordinates(g)
    rings <- split(as.data.frame(xy), interaction(xy[, "L1"], xy[, "L2"], drop = TRUE))
    paste(
      map_chr(rings, function(r) {
        p <- svg_xy(r$X, r$Y)
        paste0("M", paste(p$x, p$y, collapse = "L"), "Z")
      }),
      collapse = ""
    )
  })
}

hz_points <- hz_dots |>
  filter(adm2_pcode %in% hz_series$adm2_pcode) |>
  mutate(
    lon = st_coordinates(geometry)[, 1],
    lat = st_coordinates(geometry)[, 2]
  ) |>
  st_drop_geometry() |>
  select(adm2_pcode, adm2_name, adm1_name, lon, lat) |>
  inner_join(hz_series, by = "adm2_pcode")

hz_xy <- svg_xy(hz_points$lon, hz_points$lat)
# labels of the provinces visible in the eastern zoom (zoom map section)
lab_xy <- svg_xy(
  st_coordinates(zoom_labels)[, 1],
  st_coordinates(zoom_labels)[, 2]
)

# the map shows the eastern zoom: same coordinates, narrower viewBox
# (x, y, width, height); the epicentre's southward shift is clearer there
zoom_svg <- svg_xy(
  zoom_bbox[c("xmin", "xmax")],
  zoom_bbox[c("ymax", "ymin")]
)
zoom_viewbox <- c(
  zoom_svg$x[1],
  zoom_svg$y[1],
  diff(zoom_svg$x),
  diff(zoom_svg$y)
)

hz_weekly_data <- list(
  asof = format(agg_asof),
  source = "Ministry of Health aggregated data (evd-2026-app)",
  unmapped = hz_daily_unmapped,
  viewBox = zoom_viewbox,
  outline = svg_paths(cod_adm0),
  # coarser than the static map: thin context lines, keeps the file small
  hzlines = svg_paths(simplify_geo(zoom_hz, keep = 0.15)),
  provinces = tibble(
    name = cod_adm1$adm1_name,
    affected = cod_adm1$affected,
    d = svg_paths(cod_adm1)
  ),
  labels = tibble(name = zoom_labels$adm1_name, x = lab_xy$x, y = lab_xy$y),
  weeks = weeks |>
    transmute(start = format(week_start), label, iso, partial, total),
  hz = tibble(
    pcode = hz_points$adm2_pcode,
    name = hz_points$adm2_name,
    prov = hz_points$adm1_name,
    x = hz_xy$x,
    y = hz_xy$y,
    cases = hz_points$cases
  )
)

hz_weekly_js <- here::here("deck", "data", "hz-weekly.js")
fs::dir_create(fs::path_dir(hz_weekly_js))

writeLines(
  c(
    "// generated by R/adhoc/global-overview.R, do not edit",
    paste0(
      "window.HZ_WEEKLY = ",
      jsonlite::toJSON(hz_weekly_data, dataframe = "rows", auto_unbox = TRUE, digits = NA),
      ";"
    )
  ),
  hz_weekly_js
)

cli::cli_alert_success(
  "Weekly map data ({nrow(weeks)} weeks, {nrow(hz_points)} health zones) saved to {.path {hz_weekly_js}}"
)
