# ! Butembo age pyramid for the seminar deck (deck/)
# Ad hoc: confirmed and probable cases by 5-year age band and sex, coloured by
# outcome (outcome from 1_prep_data.R: Died / Recovered / Missing), children
# (<15 y) marked by a dashed line, from the cleaned ensemble linelist (ensemble_LL.xlsx,
# cleaned by 1_prep_data.R; run it first, --no-export --no-send is enough for
# a local copy). Age is already in years (age_years() in 1_prep_data.R).
# Output: deck/img/age-pyramid-butembo.png (slide "Children: a large share of
# cases").

source(here::here("R", "0_global.R")) # paths, packages
source(here::here("R", "adhoc", "deck-style.R")) # deck_cols, deck_font, deck_img_dir

#* Data -------------------------------------------------------------------
ll_path <- fs::dir_ls(local_ll_dir, regex = "BUT-EVD") |> max()
ll <- readRDS(ll_path)

cli::cli_alert_info(
  "Linelist: {.file {fs::path_file(ll_path)}} ({nrow(ll)} patients)"
)

band_width <- 5
top_band <- 75 # last band is open: 75+
band_lower <- seq(0, top_band, by = band_width)
band_labels <- c(
  paste0(head(band_lower, -1), "–", head(band_lower, -1) + band_width - 1),
  paste0(top_band, "+")
)

cases <- ll |>
  filter(EVD_status %in% c("Confirmed", "Probable"))

n_all <- nrow(cases)
n_excluded <- sum(is.na(cases$age) | !cases$sex %in% c("Male", "Female"))

outcome_labels <- c(
  "Missing" = "Unknown outcome",
  "Recovered" = "Recovered",
  "Died" = "Died"
)

pyramid <- cases |>
  filter(!is.na(age), sex %in% c("Male", "Female")) |>
  mutate(
    band = cut(
      pmin(age, top_band),
      breaks = c(band_lower, Inf),
      labels = band_labels,
      right = FALSE
    ),
    # first level stacks outermost, last level next to the axis
    outcome = factor(outcome_labels[as.character(outcome)], levels = outcome_labels)
  ) |>
  count(band, sex, outcome, name = "n") |>
  tidyr::complete(band, sex, outcome, fill = list(n = 0)) |>
  mutate(n_signed = if_else(sex == "Male", -n, n))

# deaths by age band, for the notes (among cases with a known outcome)
cfr_band <- pyramid |>
  summarise(
    died = sum(n[outcome == "Died"]),
    known = sum(n[outcome != "Unknown outcome"]),
    unknown = sum(n[outcome == "Unknown outcome"]),
    .by = band
  ) |>
  mutate(cfr_known = scales::percent(died / known, 1))
print(cfr_band, n = Inf)

# shares quoted on the slide (of cases with a known age)
known_age <- filter(cases, !is.na(age))
cli::cli_h2("Age shares (cases with known age, n = {nrow(known_age)})")
cli::cli_bullets(c(
  "*" = "<15 y: {scales::percent(mean(known_age$age < 15), 0.1)}",
  "*" = "<5 y: {scales::percent(mean(known_age$age < 5), 0.1)}",
  "*" = "<1 y: {scales::percent(mean(known_age$age < 1), 0.1)}"
))
cli::cli_alert_info(
  "{n_all - n_excluded} of {n_all} cases plotted ({n_excluded} with unknown age or sex)"
)

#* Plot -------------------------------------------------------------------
x_max <- pyramid |>
  summarise(n = sum(n), .by = c(band, sex)) |>
  pull(n) |>
  max()
x_lim <- ceiling(x_max / 50) * 50
x_breaks <- scales::breaks_pretty(n = 4)(c(0, x_lim))
x_breaks <- sort(unique(c(-x_breaks, x_breaks)))

fill_cols <- c(
  "Died" = deck_cols$navy,
  "Recovered" = deck_cols$sky,
  "Unknown outcome" = deck_cols$rule
)
child_cut <- sum(band_lower < 15) + 0.5 # between 10–14 and 15–19

age_pyramid <- ggplot(pyramid, aes(n_signed, band, fill = outcome)) +
  geom_col(width = 0.85, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, colour = deck_cols$muted, linewidth = 0.3) +
  geom_hline(yintercept = child_cut, colour = deck_cols$muted, linewidth = 0.35, linetype = "22") +
  annotate(
    "text",
    x = x_lim, y = child_cut - 0.25, label = "Children <15 y",
    hjust = 1, vjust = 1, family = deck_font, size = 3.2, colour = deck_cols$muted
  ) +
  annotate(
    "text",
    x = c(-1, 1) * x_lim * 0.96, y = length(band_labels) + 0.9, # inset from the outer grid lines
    label = c("Male", "Female"), hjust = c(0, 1),
    family = deck_font, fontface = "bold", size = 3.6, colour = deck_cols$ink
  ) +
  scale_x_continuous(
    limits = c(-x_lim, x_lim),
    breaks = x_breaks,
    labels = abs,
    expand = expansion(mult = 0.01)
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 1.4))) +
  scale_fill_manual(values = fill_cols, breaks = names(fill_cols), name = NULL) +
  labs(x = "Cases", y = "Age (years)") +
  theme_minimal(base_family = deck_font, base_size = 11) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(colour = deck_cols$rule, linewidth = 0.25),
    axis.text = element_text(colour = deck_cols$muted),
    axis.title = element_text(colour = deck_cols$muted, size = 10),
    legend.position = "bottom",
    legend.key.size = unit(9, "pt"),
    legend.key.spacing.x = unit(12, "pt"),
    legend.text = element_text(colour = deck_cols$ink, size = 10),
    legend.margin = margin(0, 0, 0, 0),
    plot.margin = margin(2, 6, 2, 2),
    plot.background = element_rect(fill = "white", colour = NA)
  )

if (interactive()) age_pyramid

pyramid_path <- fs::path(deck_img_dir, "age-pyramid-butembo.png")

ggsave(
  pyramid_path,
  age_pyramid,
  width = 7.3,
  height = 5.0, # slide box is ~820 x 560 px
  dpi = 600,
  device = ragg::agg_png,
  bg = "white"
)

cli::cli_alert_success("Saved {.file {pyramid_path}}")
