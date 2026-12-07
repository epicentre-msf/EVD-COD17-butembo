# ! Shared style for the seminar deck figures (deck/theme.scss)
# Sourced by the ad hoc figure scripts in R/adhoc/.

deck_cols <- list(
  ink = "#0F2A3D", # navy text
  muted = "#5D7285", # slate
  rule = "#D3E1EC", # hairlines
  tint = "#E8EEF4", # very pale blue-grey panels, matches $tint in theme.scss
  sky = "#9DB4CC", # muted blue-grey: area fills, lakes, light series
  blue = "#5C7FA3", # mid blue-grey: outlines, darker series (= $blue in theme.scss)
  navy = "#003049", # primary accent, matches $sky in theme.scss
  blue_ink = "#3F6E9C", # dusty blue for strokes / small text
  land = "#F2F4F6", # unaffected land
  red = "#C1121F" # accent: highlights (MSF sites), matches $red in theme.scss
)

# IBM Plex Sans ships with the deck (deck/fonts/) so figures and slides share
# one typeface without a system install
plex_dir <- here::here("deck", "fonts")
systemfonts::register_font(
  name = "IBM Plex Sans",
  plain = fs::path(plex_dir, "IBMPlexSans-Regular.ttf"),
  bold = fs::path(plex_dir, "IBMPlexSans-SemiBold.ttf")
)
deck_font <- "IBM Plex Sans"

deck_img_dir <- here::here("deck", "img")
