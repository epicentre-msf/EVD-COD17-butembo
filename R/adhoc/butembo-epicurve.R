# ! Butembo epicurve for the seminar deck (deck/)
# Ad hoc: weekly confirmed cases by date of lab confirmation, urban (city)
# versus rural health zones, from the cleaned ensemble linelist
# (ensemble_LL.xlsx, cleaned by 1_prep_data.R; run it first, --no-export
# --no-send is enough for a local copy).
# Output: deck/img/epicurve-butembo.png (slide "Butembo situation", strip
# under the transmission patterns).

source(here::here("R", "0_global.R")) # paths, packages
source(here::here("R", "adhoc", "deck-style.R")) # deck_cols, deck_font, deck_img_dir

#* Data -------------------------------------------------------------------
ll_path <- fs::dir_ls(local_ll_dir, regex = "BUT-EVD") |> max()
ll <- readRDS(ll_path)

cli::cli_alert_info(
  "Linelist: {.file {fs::path_file(ll_path)}} ({nrow(ll)} patients)"
)

# date of lab confirmation = earliest positive result over the six lab slots
# (a first test can be negative; slot 4's date column is date_lab_result_32)
lab_slots <- tibble::tibble(
  result = paste0("lab_result_", 1:6),
  date = c(paste0("date_lab_result_", 1:3), "date_lab_result_32", paste0("date_lab_result_", 5:6))
)

lab_long <- purrr::pmap(lab_slots, function(result, date) {
  ll |>
    select(unique_id, result = all_of(result), date = all_of(date)) |>
    mutate(date = as.Date(date))
}) |>
  bind_rows()

date_confirmation <- lab_long |>
  filter(result == "Positif", !is.na(date)) |>
  summarise(date_confirmation = min(date), .by = unique_id)

# urban = the city health zones (urban_area, set in 1_prep_data.R from
# adm2_comptabilisation_lab: Beni, Butembo, Katwa)
cases <- ll |>
  filter(EVD_status == "Confirmed") |>
  left_join(date_confirmation, by = "unique_id") |>
  mutate(
    area = case_when(
      urban_area == "Yes" ~ "Urban health zones",
      urban_area == "No" ~ "Rural health zones",
      .default = "Unknown health zone"
    ),
    area = factor(area, levels = c("Unknown health zone", "Urban health zones", "Rural health zones")) # last level = bottom of the stack
  )

n_no_date <- sum(is.na(cases$date_confirmation))
cases <- cases |>
  filter(!is.na(date_confirmation)) |>
  mutate(week = lubridate::floor_date(date_confirmation, "week", week_start = 1))

weekly <- cases |>
  count(week, area, name = "n") |>
  tidyr::complete(
    week = seq(min(week), max(week), by = "week"),
    area,
    fill = list(n = 0)
  )

# the last week is partial when the data stop before its Sunday: drawn faded
last_date <- max(cases$date_confirmation)
last_week <- max(weekly$week)
partial_week <- if (last_date < last_week + 6) last_week else as.Date(NA)
weekly <- weekly |> mutate(partial = week %in% partial_week)

cli::cli_alert_info(
  "{nrow(cases)} confirmed cases, confirmed {format(min(cases$date_confirmation), '%d %b')} to {format(max(cases$date_confirmation), '%d %b %Y')} ({n_no_date} without a positive lab date, not shown)"
)
print(count(cases, area))

#* Plot -------------------------------------------------------------------
area_cols <- c(
  "Rural health zones" = deck_cols$sky,
  "Urban health zones" = deck_cols$blue_ink,
  "Unknown health zone" = deck_cols$rule
)
# keep the unknown group out of the legend when empty
area_cols <- area_cols[names(area_cols) %in% unique(cases$area)]

epicurve_butembo <- ggplot(weekly, aes(week, n, fill = area, alpha = partial)) +
  geom_col(
    colour = "white",
    linewidth = 0.25,
    width = 7,
    just = 0 # bar spans the week, Monday to Sunday
  ) +
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%b",
    expand = expansion(mult = c(0.005, 0.01))
  ) +
  scale_fill_manual(values = area_cols, breaks = names(area_cols), name = NULL) +
  scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.4), guide = "none") +
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 4),
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    x = NULL,
    y = "Cases per week"
  ) +
  {
    if (!is.na(partial_week)) {
      annotate(
        "text",
        x = partial_week + 3.5,
        y = sum(weekly$n[weekly$week == partial_week]),
        label = "partial\nweek",
        vjust = -0.3,
        lineheight = 0.9,
        size = 2.6,
        family = deck_font,
        colour = deck_cols$muted
      )
    }
  } +
  theme_minimal(base_family = deck_font, base_size = 10) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(colour = deck_cols$rule, linewidth = 0.25),
    axis.line.x = element_line(colour = deck_cols$muted, linewidth = 0.3),
    axis.ticks.x = element_line(colour = deck_cols$muted, linewidth = 0.3),
    axis.ticks.length.x = unit(2, "pt"),
    axis.text = element_text(colour = deck_cols$muted),
    axis.text.x = element_text(hjust = 0), # month label at its first day
    axis.title.y = element_text(colour = deck_cols$muted, size = 9),
    legend.position = "inside", # empty top-left corner (early weeks are low)
    legend.position.inside = c(0.01, 1),
    legend.justification = c(0, 1),
    legend.direction = "horizontal",
    legend.key.size = unit(8, "pt"),
    legend.key.spacing.x = unit(10, "pt"),
    legend.margin = margin(0, 0, 2, 0),
    legend.box.spacing = unit(2, "pt"),
    legend.text = element_text(colour = deck_cols$ink, size = 9),
    plot.margin = margin(4, 2, 0, 0),
    plot.background = element_rect(fill = "white", colour = NA)
  )

if (interactive()) epicurve_butembo

epicurve_path <- fs::path(deck_img_dir, "epicurve-butembo.png")

ggsave(
  epicurve_path,
  epicurve_butembo,
  width = 10,
  height = 3.0,
  dpi = 600,
  device = ragg::agg_png,
  bg = "white"
)

cli::cli_alert_success("Saved {.file {epicurve_path}}")
