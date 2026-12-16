# ! Numbers quoted in the seminar deck text (deck/), from the ensemble linelist
# Ad hoc: computes the figures and writes them to deck/_butembo-stats.yml,
# loaded by the deck (metadata-files) and shown with shortcodes, e.g.
#   {{< meta butembo.nosocomial_pct >}}
# The deck itself runs no R: re-run this script to refresh the numbers
# (after 1_prep_data.R, --no-export --no-send is enough for a local copy).

source(here::here("R", "0_global.R")) # paths, packages

ll_path <- fs::dir_ls(local_ll_dir, regex = "BUT-EVD") |> max()
ll <- readRDS(ll_path)

cli::cli_alert_info(
  "Linelist: {.file {fs::path_file(ll_path)}} ({nrow(ll)} patients)"
)

fmt_pct <- \(n, d) scales::percent(n / d, accuracy = 1)

#* Transmission: share nosocomial among identified infections --------------
# as in the dashboard (mod_chains_summary.R): all patients, transmission type
# known = not missing and not "Inconnu"/"Unknown"
unknown_labels <- c("Inconnu", "Unknown")

tt <- ll |>
  filter(!is.na(transmission_type_1), !transmission_type_1 %in% unknown_labels)

n_mode_known <- nrow(tt)
n_nosocomial <- sum(tt$transmission_type_1 == "Nosocomiale")

#* Age: share of children among cases with a known age --------------------
# confirmed and probable (all linelist patients); age already in years
known_age <- ll |> filter(!is.na(age))

#* Write ------------------------------------------------------------------
stats <- list(
  butembo = list(
    asof = format(max(ll$date_lab_result_1, na.rm = TRUE), "%d %B %Y"),
    n_patients = scales::number(nrow(ll), big.mark = ","),
    n_mode_known = scales::number(n_mode_known, big.mark = ","),
    n_nosocomial = scales::number(n_nosocomial, big.mark = ","),
    nosocomial_pct = fmt_pct(n_nosocomial, n_mode_known),
    under15_pct = fmt_pct(sum(known_age$age < 15), nrow(known_age)),
    under5_pct = fmt_pct(sum(known_age$age < 5), nrow(known_age)),
    under1_pct = fmt_pct(sum(known_age$age < 1), nrow(known_age))
  )
)

stats_path <- here::here("deck", "_butembo-stats.yml")
yaml::write_yaml(stats, stats_path)

cli::cli_alert_success("Saved {.file {stats_path}}")
str(stats)
