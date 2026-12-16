# Clean the linelist, health-facility visits, alert and contact data.
# The only script that reads SharePoint. Exports to Donnees/propre and
# rsyncs app_data.rds to the evd-2026-app dashboard on episerv.

#* TODO ------------------------------------

#* CONFIG ------------------------------------

# Sets EXPORT_TO_SHAREPOINT, SEND_TO_SERVER, PREP_LAB_DATA, UPDATE_GEOBASE
source(here::here("R", "cli_args.R"))

#* Load packages ---------------------------
source(here::here("R", "0_global.R"))
source(here::here("R", "fn_quality.R"))

#* Path ------------------------------------
time_write <- time_stamp()
app_data_path <- fs::path("R", "butembo_dashboard", "data", "app_data.rds")
fs::dir_create(fs::path_dir(app_data_path))

#* Geobase -----------------------------
# adm1/adm2/adm3 are read from the SharePoint geobase in 0_global.R

# --update-geobase: a new geobase version also gets a new reference map
if (UPDATE_GEOBASE && isTRUE(geobase_update$updated)) {
  system2(
    file.path(R.home("bin"), "Rscript"),
    args = c(
      shQuote(here::here("R", "reference-map.R")),
      if (!SEND_TO_SERVER) "--no-send"
    )
  )
}

# drop geometry
adm1_nosf <- adm1 |> st_drop_geometry() |> select(adm1_name, adm1_pcode)
adm2_nosf <- adm2 |>
  st_drop_geometry() |>
  select(adm1_name, adm2_name, adm2_pcode)
adm3_nosf <- adm3 |>
  st_drop_geometry() |>
  select(adm1_name, adm2_name, adm3_name, adm3_pcode, adm2_pcode)

#* Import data -----------------------------
ll_narr <- rio::import(latest_narr_ll, sheet = "data", skip = 2) |>
  as_tibble() |>
  # rows only: dropping empty columns would remove a field nobody filled
  janitor::remove_empty(which = c("rows", "cols"))

#* I. LINELIST --------------------------
ll_narr_clean <- ll_narr |>
  mutate(
    # squish first, so a whitespace-only cell counts as empty
    across(where(is.character), ~ na_if(str_squish(.x), "")),
    across(contains("date_"), harmonize_dates),
    # a missing notification date falls back to the first lab result
    date_notification = coalesce(date_notification, date_lab_result_1),
    # every yes/no field in the export is French. Recoded here, before any
    # comparison below reads one, so nothing downstream tests "Oui"
    across(
      where(is.character),
      \(x) recode_values(x, "Oui" ~ "Yes", "Non" ~ "No", default = x)
    ),
    # French in the raw export, English from here on
    EVD_status = recode_values(
      EVD_status,
      "Confirmé" ~ "Confirmed",
      default = EVD_status
    ),
    type_of_exit = forcats::fct_recode(
      type_of_exit,
      Recovered = "Guéri",
      Abandoned = "Abandon",
      Died = "Décédé"
    ),
    type_of_exit = forcats::fct_relevel(
      type_of_exit,
      "Recovered",
      "Abandoned",
      "Died"
    ),
    # Abandoned and an unfilled exit are unsettled, not survivors
    outcome = recode_values(
      as.character(type_of_exit),
      "Died" ~ "Died",
      "Recovered" ~ "Recovered",
      default = "Missing"
    ),
    outcome = factor(outcome, levels = c("Missing", "Recovered", "Died")),
    # onset -> notification (all cases), admission, death or cure (split by
    # outcome). type_of_exit is English by this point, unlike the raw export
    delay_ons_not = as.numeric(date_notification - date_symptom_onset),
    delay_adm = as.numeric(date_admission_eff - date_symptom_onset),
    delay_ons_death = if_else(
      type_of_exit == "Died",
      as.numeric(date_exit_eff - date_symptom_onset),
      NA_real_
    ),
    delay_ons_cure = if_else(
      type_of_exit == "Recovered",
      as.numeric(date_exit_eff - date_symptom_onset),
      NA_real_
    ),
    # unfilled and inconclusive both read as Unknown
    infection_butembo_1 = case_when(
      infection_butembo_1 %in% c("Yes", "Musienene") ~ "Local",
      infection_butembo_1 == "No" ~ "Imported",
      .default = "Unknown"
    ),
    infection_butembo_1 = factor(
      infection_butembo_1,
      levels = c("Unknown", "Imported", "Local")
    ),
    # source casing is mixed (katwa, MANDIMA) and "0" marks an unfilled zone
    adm2_comptabilisation_lab = na_if(
      str_to_sentence(adm2_comptabilisation_lab),
      "0"
    ),
    # urban = the three city health zones
    urban_area = case_when(
      is.na(adm2_comptabilisation_lab) ~ NA_character_,
      adm2_comptabilisation_lab %in% c("Beni", "Butembo", "Katwa") ~ "Yes",
      .default = "No"
    ),
    urban_area = factor(urban_area, levels = c("Yes", "No")),
    sex = recode_values(sex, c("H", "M") ~ "Male", "F" ~ "Female"),
    sex = factor(sex, levels = c("Male", "Female")),
    # grepl(NA) reads FALSE, not NA, so an unfilled job would misread as not hcw
    hcw = if_else(is.na(job), NA, grepl("Personnel de sant", job)),
    # a 9-month-old is age 9 until the unit is applied
    age_raw = age, # the pair age_unit describes, kept for the share export
    age = age_years(age, age_unit),
    # after age_years(), which matches on the French tokens
    age_unit = recode_values(
      age_unit,
      "Ans" ~ "Years",
      "Mois" ~ "Months",
      "Jour" ~ "Days",
      default = age_unit
    ),
    age_group = cut(
      age,
      breaks = CONFIG$age_breaks,
      right = FALSE,
      labels = CONFIG$age_labs
    ),
    # paediatric groups need months: `age` is floored years, so a newborn and
    # an 11-month-old both read 0. Rebuilt from age_raw and the English unit
    ped_group = cut(
      as.numeric(str_replace(as.character(age_raw), fixed(","), ".")) *
        case_when(
          age_unit == "Months" ~ 1,
          age_unit == "Days" ~ 12 / 365.25,
          .default = 12
        ),
      breaks = c(0, 1, 12, 60, 120, Inf),
      right = FALSE,
      labels = c("<1m", "1m-<1", "1-4", "5-9", "10+")
    ),
    # split "site | aire de santé | zone de santé" into 3 columns
    adm3_isolation = str_squish(str_split_i(isolation_site_id, fixed("|"), 2)),
    adm2_isolation = str_squish(str_split_i(isolation_site_id, fixed("|"), -1)),
    # isolation_site_id keeps the full string: it is the key into the HF matching table
    isolation_site_name = str_squish(str_split_i(
      isolation_site_id,
      fixed("|"),
      1
    )),

    #! Place of residence / onset
    adm1_name__onset = case_when(
      res_equal_onset == "Yes" ~ adm1_name__res,
      .default = adm1_name__onset
    ),
    adm2_name__onset = case_when(
      res_equal_onset == "Yes" ~ adm2_name__res,
      .default = adm2_name__onset
    ),
    adm3_name__onset = case_when(
      res_equal_onset == "Yes" ~ adm3_name__res,
      .default = adm3_name__onset
    ),

    #! Place of Notification
    adm2_name__notif = case_when(
      is.na(adm2_name__notif) ~ adm2_comptabilisation,
      .default = adm2_name__notif
    ),

    across(contains("adm1"), ~ str_remove(.x, "COD ")),

    # source mixes KATWA / katwa, which splits groups and breaks the zone joins
    across(
      c(adm2_comptabilisation, adm2_name__onset, adm2_name__notif),
      str_to_sentence
    ),

    # inferred only from a complete admission-exit pair: same day means the
    # patient never spent a night in care, so was dead at notification
    dead_upon_notif = case_when(
      !is.na(dead_upon_arrival) ~ dead_upon_arrival == "Yes",
      outcome == "Recovered" ~ FALSE,
      # still admitted, or no dates at all: nothing to infer from
      is.na(date_admission_eff) | is.na(date_exit_eff) ~ NA,
      date_exit_eff == date_admission_eff ~ TRUE,
      .default = FALSE
    ),

    # ! Isolated in an ETC ?
    # taken from the export field; a blank counts as not isolated
    isolated_etc = isolated %in% "Yes",

    # ! Which ETC ?
    # isolation_site_name is the part of isolation_site_id before the first "|"
    etc_site = if_else(isolated_etc, isolation_site_name, NA_character_),

    # ! Where was death ?
    death_place = case_when(
      outcome != "Died" ~ NA_character_,
      community_death == "CTE/CT" ~ "CTE/CT",
      community_death %in% c("ESS", "Communauté") ~ "Community",
      .default = NA_character_
    ),
    death_place = factor(death_place, levels = c("CTE/CT", "Community")),

    # ! Dead outside isolation ?
    # a recorded CTE/CT death stays inside isolation, even if flagged dead on arrival
    dead_out_isolation = case_when(
      # NA is kept for deaths with no data
      outcome != "Died" ~ "Not applicable",
      community_death == "CTE/CT" ~ "No",
      dead_upon_arrival %in% "Yes" ~ "Yes",
      community_death %in% c("ESS", "Communauté") ~ "Yes",
      # last, so it only fills deaths with no place recorded
      isolated %in% "No" ~ "Yes",
      .default = NA_character_
    ),
    dead_out_isolation = factor(
      dead_out_isolation,
      levels = c("Yes", "No", "Not applicable")
    )
  ) |>

  # Admin level code
  # ! # Standardise the admin levels - this makes file super large and laggy
  # ! ONSET
  left_join(
    select(adm1_nosf, adm1_name, adm1_pcode__onset = adm1_pcode),
    join_by(adm1_name__onset == adm1_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(adm2_nosf, adm2_name, adm2_pcode__onset = adm2_pcode),
    join_by(adm2_name__onset == adm2_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(adm3_nosf, adm3_name, adm3_pcode__onset = adm3_pcode, adm2_pcode),
    join_by(adm2_pcode__onset == adm2_pcode, adm3_name__onset == adm3_name),
    relationship = "many-to-one"
  ) |>

  # ! NOTIFICATION
  left_join(
    select(adm1_nosf, adm1_name, adm1_pcode__notif = adm1_pcode),
    join_by(adm1_name__notif == adm1_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(adm2_nosf, adm2_name, adm2_pcode__notif = adm2_pcode),
    join_by(adm2_name__notif == adm2_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(adm3_nosf, adm3_name, adm3_pcode__notif = adm3_pcode, adm2_pcode),
    join_by(adm3_name__notif == adm3_name, adm2_pcode__notif == adm2_pcode),
    relationship = "many-to-one"
  ) |>

  # ! RESIDENCE
  left_join(
    select(adm1_nosf, adm1_name, adm1_pcode__res = adm1_pcode),
    join_by(adm1_name__res == adm1_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(adm2_nosf, adm2_name, adm2_pcode__res = adm2_pcode),
    join_by(adm2_name__res == adm2_name),
    relationship = "many-to-one"
  ) |>
  left_join(
    select(adm3_nosf, adm3_name, adm3_pcode__res = adm3_pcode, adm2_pcode),
    join_by(adm3_name__res == adm3_name, adm2_pcode__res == adm2_pcode),
    relationship = "many-to-one"
  ) |>
  # ! COMPTABILISATION
  left_join(
    select(adm2_nosf, adm2_name, adm2_pcode__comptabilisation = adm2_pcode),
    join_by(adm2_comptabilisation == adm2_name),
    relationship = "many-to-one"
  ) |>

  # after the joins, whose keys must keep their NA. Every grouping column
  # reads "Unknown" when empty, which the dashboard draws in light grey
  mutate(
    across(c(adm2_comptabilisation, isolated), \(x) replace_na(x, "Unknown")),
    across(
      c(age_group, sex, type_of_exit, dead_out_isolation),
      \(x) forcats::fct_na_value_to_level(x, "Unknown")
    ),
    # labelled copy for grouping; mod_vb needs dead_upon_notif to stay logical
    dead_upon_notif_grp = factor(
      recode_values(
        dead_upon_notif,
        TRUE ~ "Dead on notification",
        FALSE ~ "Alive on notification",
        default = "Unknown"
      ),
      levels = c("Dead on notification", "Alive on notification", "Unknown")
    ),
    # factor, not logical, so the dashboard can group by it
    infector_identified = factor(
      if_else(is.na(infector_name_1), "No", "Yes"),
      levels = c("Yes", "No")
    ),

    # accent-stripped so "Pré-Traité" and "Pre-Traite" both match
    narrative_status = chartr("éè", "ee", tolower(str_squish(narratif))),
    narrative_status = factor(
      case_when(
        is.na(narrative_status) |
          narrative_status %in% c("pas dispo", "missing") ~
          "Narratif non disponible",
        narrative_status == "pas lu" ~ "Narratifs disponibles (non entrés)",
        # "lu - peu détaillé" with whatever dash the export uses
        narrative_status == "pre-traite" |
          str_detect(narrative_status, "^lu($|\\s*[-–—]\\s*peu detaill)") ~
          "Narratifs entrés",
        # unmatched spellings are counted below, not hidden in a level
        .default = NA_character_
      ),
      levels = c(
        "Narratifs entrés",
        "Narratifs disponibles (non entrés)",
        "Narratif non disponible"
      )
    ),

    transmission_type_1 = factor(
      recode_values(
        transmission_type_1,
        c(NA, "Inconnu") ~ "Inconnu",
        default = transmission_type_1
      ),
      levels = c(
        "Familiale",
        "Funérailles",
        "Nosocomiale",
        "Sanguin directe",
        "Soins au malade",
        "Visite occasionnelle",
        "Autre",
        "Inconnu"
      )
    )
  ) |>

  rename(pid = patient_site_id) |>
  select(-c(community_death, dead_upon_arrival)) |>
  mutate(id_key = str_squish(paste(pid, nom))) |>
  mutate(unique_id = sprintf("BUT-%04d", cur_group_id()), .by = id_key) |>
  select(-id_key) |>
  relocate(unique_id)

#! Export the linelist: Donnees/ in sharepoint
if (EXPORT_TO_SHAREPOINT) {
  saveRDS(
    ll_narr_clean,
    fs::path(
      narr_ll_clean_dir,
      glue::glue("{CONFIG$export_prefix}_linelist__{time_write}.rds")
    )
  )
}
# export local version
saveRDS(
  ll_narr_clean,
  fs::path(
    local_ll_dir,
    glue::glue("{CONFIG$export_prefix}_linelist__{time_write}.rds")
  )
)

#* II. DUPLICATES ---------------------------
dupes_id <- ll_narr_clean |>
  filter(!is.na(pid)) |>
  janitor::get_dupes(pid) |>
  select(
    pid,
    unique_id,
    adm2_comptabilisation,
    nom,
    age,
    age_unit,
    sex,
    date_notification,
    date_lab_result_1,
    lab_id_1,
    dupe_count
  )

#! export duplicates pid for removal
dupes_path <- fs::path(
  local_dupes_dir,
  glue::glue("{CONFIG$export_prefix}_pid_duplicates__{time_write}.xlsx")
)
# dupes_id |>
#   arrange(pid) |>
#   qxl::qxl(
#     file = dupes_path,
#     group = "pid",
#     filter = TRUE
#   )

#* III. TRANSMISSION ---------------------------------------------
transmission_events <- ll_narr_clean |>
  select(
    unique_id,
    pid,
    nom,
    matches(paste0(
      "^(transmission_type|transmission_place|HF_name_transmission|",
      "infector_ID|infector_name|start_exposure_date|end_exposure_date|",
      "chain_name|adm[1-4]_name__transmission|source_confidence)_[12]$"
    ))
  ) |>
  # ids must share a type across sets before pivoting
  mutate(across(starts_with("infector_ID_"), as.character)) |>
  tidyr::pivot_longer(
    cols = -c(unique_id, pid, nom),
    names_to = c(".value", "transmission_set"),
    names_pattern = "(.*)_([12])$"
  )

transmission_events <- transmission_events |>
  filter(!is.na(infector_ID) | !is.na(infector_name))

# pid is the id we trust for linking cases
transmission_events <- transmission_events |>
  select(
    from_pid = infector_ID,
    from_name = infector_name,
    to_pid = pid,
    to_name = nom,
    to_unique_id = unique_id,
    everything()
  )

# export local version
saveRDS(
  transmission_events,
  fs::path(
    local_transmission_dir,
    glue::glue("{CONFIG$export_prefix}_transmission_events__{time_write}.rds")
  )
)

#* IV. HEALTH FACILITY VISITS ------------------

# list of facilities
but_hf <- rio::import(latest_narr_ll, sheet = "facilities", skip = 2) |>
  as_tibble() |>
  # rows only: dropping empty columns would remove a field nobody filled
  janitor::remove_empty(which = c("rows", "cols"))

# facilities from the latest geobase (whole country), restricted in VII
hf_gis <- readRDS(fs::path(sf_data_path, "COD_hf.rds"))

#* Notification structure
hf_notification <- ll_narr_clean |>
  filter(!is.na(facility_notification)) |>
  transmute(
    unique_id,
    hf_name = str_squish(str_split_i(facility_notification, fixed("|"), 1)),
    notification = TRUE
  ) |>
  distinct()

#* Isolation structure
hf_isolation <- ll_narr_clean |>
  filter(!is.na(isolation_site_id)) |>
  transmute(
    unique_id,
    pid,
    # after the five HF_name_visited slots
    visit = 6L,
    HF_name_visited = str_squish(isolation_site_id),
    date_start_HF_visited = as.character(date_admission_eff),
    date_end_HF_visited = as.character(date_exit_eff),
    visit_type = "isolation"
  )

#* Visited structures
hf_visits <- ll_narr_clean |>
  select(
    unique_id,
    pid,
    contains("HF_name_visited"),
    contains("date_start_HF_visited"),
    contains("date_end_HF_visited")
  ) |>
  # character so all visit columns stack
  mutate(across(-c(unique_id, pid), as.character)) |>
  pivot_longer(
    cols = -c(unique_id, pid),
    names_to = c(".value", "visit"),
    names_pattern = "(.*?)(\\d+)$",
    names_transform = list(visit = as.integer),
    values_drop_na = TRUE,
  ) |>
  rename_with(\(x) str_remove(x, "_$")) |>
  mutate(
    across(where(is.character), \(x) na_if(str_squish(x), "")),
    visit_type = "visited"
  ) |>
  bind_rows(hf_isolation) |>
  arrange(unique_id, visit) |>
  rename(hf_name = HF_name_visited) |>
  mutate(
    hf_name = if_else(
      str_detect(hf_name, regex("non connu|inconnu", ignore_case = TRUE)),
      NA_character_,
      hf_name
    )
  ) |>
  mutate(
    raw_name = hf_name,
    # "site | aire de santé | zone de santé | pcode"
    hf_as = if_else(
      str_detect(hf_name, fixed("|")),
      str_squish(str_split_i(hf_name, fixed("|"), 2)),
      NA_character_
    ),
    hf_zs = if_else(
      str_detect(hf_name, fixed("|")),
      str_squish(str_split_i(hf_name, fixed("|"), 3)),
      NA_character_
    ),
    hf_pcode = if_else(
      str_detect(hf_name, fixed("|")),
      str_squish(str_split_i(hf_name, fixed("|"), 4)),
      NA_character_
    ),
    hf_pcode = na_if(hf_pcode, "Non trouvé"),
    hf_name = str_squish(str_split_i(hf_name, fixed("|"), 1)),
    # initials for the dashboard timeline, e.g. "CH La Guerison" -> "CLG"
    hf_abbr = purrr::map_chr(
      str_split(hf_name, "\\s+"),
      \(w) paste(str_to_upper(str_sub(w, 1, 1)), collapse = "")
    ),
    across(c(date_start_HF_visited, date_end_HF_visited), as.Date),

    los = as.numeric(date_end_HF_visited - date_start_HF_visited),
    # negative stay = data-entry error; same-day visit counts as 1 day
    los = if_else(los < 0, NA_real_, los + 1)
  ) |>
  left_join(
    hf_notification,
    by = join_by(unique_id, hf_name),
    na_matches = "never",
    relationship = "many-to-one"
  ) |>
  mutate(notification = coalesce(notification, FALSE)) |>
  # unique_id is the key app_data joins on; pid stays internal to prep
  select(-pid)

# isolation already recorded as a visit would count the case twice
hf_visits <- hf_visits |>
  mutate(
    .by = c(unique_id, hf_name),
    isolated_here = any(visit_type == "isolation"),
    keep = is.na(hf_name) |
      visit_type == "visited" |
      !any(visit_type == "visited")
  ) |>
  filter(keep) |>
  select(-keep)

saveRDS(
  hf_visits,
  fs::path(
    local_hf_dir,
    glue::glue("{CONFIG$export_prefix}_hf_visits__{time_write}.rds")
  )
)

#* V. LAB DATA --------------------------------
# Separate lab database, not the linelist lab_*_1:2 slots. Path and layout TBC.
if (PREP_LAB_DATA) {
  # load
  lab_inrb <- rio::import(
    latest_inrb_lab_path,
    skip = 7
  ) |>
    as_tibble() |>
    clean_names() |>
    remove_empty(c("rows", "cols")) |>
    select(1:20)

  lab_inrb_clean <- lab_inrb |>
    transmute(
      lab_id = id_labo_numero_de_l_echantillon,
      first_sample = nouveau_prelevement_ou_reprelevement ==
        "Nouveau Prélèvement",
      date_notification = ymd(date_de_notification_dd_mm_yyy),
      patient_status = statut_du_patient_au_moment_collecte_echantillon_dcd_vivant,
      #province,
      zone_de_sante,
      aire_de_sante,
      origin = provenance,
      sample_type = recode_values(
        type_d_echantillon,
        "Ecouvillon Bucal(Oral,Salive)" ~ "Ecouvillon oral",
        c("sang total", "Sang total") ~ "Sang total",
        c("Lait Matérnel") ~ "Lait Maternel",
        NA ~ NA_character_
      ),
      date_sampling = ymd(date_de_prelevement_dd_mm_yyy),
      date_lab_result = ymd(date_d_analyse_dd_mm_yyy),
      lab_result = recode_values(
        resultat_final,
        "NEGATIF" ~ "Négatif",
        "POSITIF" ~ "Positif",
        NA ~ NA_character_
      ),
      source = "INRB Béni"
    ) |>
    distinct(lab_id, lab_result, .keep_all = TRUE)

  lab_mobile <- rio::import(latest_mobile_lab) |>
    as_tibble() |>
    janitor::clean_names() |>
    janitor::remove_empty()

  lab_mobile_clean <- lab_mobile |>
    transmute(
      lab_id = id_labo_numero_de_l_echantillon,
      first_sample = nouveau_prelevement_ou_reprelevement ==
        "Nouveau Prélèvement",
      patient_status = recode_values(
        statut_du_patient_au_moment_collecte_echantillon_dcd_vivant,
        c("Décédé") ~ "Décédé",
        "Vivant" ~ "Vivant",
        NA ~ NA_character_
      ),
      date_notification = harmonize_dates(date_de_notification_dd_mm_yyy),
      province,
      zone_de_sante,
      aire_de_sante,
      origin = provenance,
      sample_type = recode_values(
        type_d_echantillon,
        "Ecouvillon Oral" ~ "Ecouvillon oral",
        c("sang total", "Sang total", "Sérum", "Sang") ~ "Sang total",
        c("Lait Matérnel") ~ "Lait Maternel",
        NA ~ NA_character_
      ),
      date_sampling = harmonize_dates(date_de_prelevement_mm_dd_yyy),
      date_lab_result = harmonize_dates(date_danalyse),
      lab_result = case_when(
        kit_danalyse_altona_filoscreen_1_0_resultats_pos_neg %in%
          c(
            "NÉGATIF",
            "Negatif",
            "Negatit",
            "Négatif",
            "negatif",
            "Negatif MVE mais positif Rickettsia Salmonella",
            "Negatif MVE mais positif goutte epaisse"
          ) ~ "Négatif",
        kit_danalyse_altona_filoscreen_1_0_resultats_pos_neg %in%
          c("Positf", "Positif", "POSITIF") ~ "Positif",
        .default = NA_character_
      ),
      source = "Laboratoire Mobile"
    ) |>
    distinct(lab_id, lab_result, .keep_all = TRUE)

  lab_data <- bind_rows(lab_mobile_clean, lab_inrb_clean)

  # a future result date is a typo and would anchor the dashboard's latest-result and period filters
  lab_data$date_lab_result[
    lab_data$date_lab_result > Sys.Date() & !is.na(lab_data$date_lab_result)
  ] <- NA

  lab_data <- lab_data |>
    mutate(
      # "Unknown" stays out of positivity, which tests %in% Positif/Négatif
      lab_result = factor(
        replace_na(lab_result, "Unknown"),
        levels = c("Négatif", "Positif", "Unknown")
      ),
      sample_type = replace_na(sample_type, "Unknown"),
      source = replace_na(source, "Unknown"),
      first_sample = factor(
        recode_values(
          first_sample,
          TRUE ~ "Oui",
          FALSE ~ "Non",
          NA ~ "Unknown"
        ),
        levels = c("Oui", "Non", "Unknown")
      ),
      delay_sampling_result_days = as.numeric(date_lab_result - date_sampling),
      delay_notif_result_days = as.numeric(date_lab_result - date_notification)
    )

  # negative delays are entry errors; over 15 days is implausible for a lab turnaround
  max_lab_delay <- 15
  for (col in c("delay_sampling_result_days", "delay_notif_result_days")) {
    invalid <- !is.na(lab_data[[col]]) &
      (lab_data[[col]] < 0 | lab_data[[col]] > max_lab_delay)
    lab_data[[col]][invalid] <- NA_real_
  }

  saveRDS(
    lab_data,
    fs::path(
      local_lab_dir,
      glue::glue("{CONFIG$export_prefix}_lab_data__{time_write}.rds")
    )
  )
} else {
  # reuse the latest saved lab_data, so the Lab tab keeps its data
  lab_files <- fs::dir_ls(
    local_lab_dir,
    regexp = paste0(CONFIG$export_prefix, "_lab_data__")
  )
  stopifnot("no saved lab_data rds to reuse" = length(lab_files) > 0)
  lab_latest <- lab_files[which.max(fs::file_info(lab_files)$modification_time)]
  lab_data <- readRDS(lab_latest)
}

#* VI. DATA QUALITY -------------------------------------------
quality <- build_quality(ll_narr_clean)

# dates the delay module pairs up, chronological so delays come out positive
delay_dates <- c(
  "date_symptom_onset",
  "date_notification",
  "date_admission_eff",
  "date_lab_result_1",
  "date_exit_eff"
)

saveRDS(
  quality,
  fs::path(
    local_quality_dir,
    glue::glue("{CONFIG$export_prefix}_quality__{time_write}.rds")
  )
)

#* VII. APP GEOBASE -------------------------------------------
# provinces and health zones with cases, all health areas inside those zones;
# saved to <geobase version>/sf_sub/ unless --no-export
adm_sub <- restrict_geobase(
  ll_narr_clean,
  adm1,
  adm2,
  adm3,
  hf = hf_gis,
  hf_pcodes = hf_visits$hf_pcode,
  save = EXPORT_TO_SHAREPOINT
)
hf_gis <- adm_sub$hf

# the app draws on a web basemap, so it needs lon/lat; done once here
adm1 <- prep_app_layer(adm_sub$adm1)
adm2 <- prep_app_layer(adm_sub$adm2)
adm3 <- prep_app_layer(adm_sub$adm3)

#* VIII. DASHBOARD BUNDLE ------------------------------------------------
# alerts are cleaned in 02_prep_alerts.R; read its latest export
alert_files <- fs::dir_ls(local_alert_dir, regexp = "alerts_clean__")
stopifnot(
  "run 02_prep_alerts.R first: no alerts_clean rds" = length(alert_files) > 0
)
alert_latest <- alert_files[which.max(
  fs::file_info(alert_files)$modification_time
)]
alerts_clean <- readRDS(alert_latest)

# app_data.rds feeds the evd-2026-app dashboard on episerv; overwritten each run
app_data <- list(
  linelist = add_delay_pairs(ll_narr_clean, delay_dates),
  transmission_events = transmission_events,
  quality = quality,
  hf_visits = hf_visits,
  hf_gis = sf::st_transform(hf_gis, 4326),
  lab_data = lab_data,
  alerts = alerts_clean,
  admin_data = list(adm1 = adm1, adm2 = adm2, adm3 = adm3)
)

saveRDS(app_data, app_data_path)

if (SEND_TO_SERVER) {
  #* Send data to the server (exit status reported in the summary)
  rsync_status <- system2(
    "rsync",
    args = c(
      "-zah",
      fs::path_expand(app_data_path),
      "episerv:/home/epicentre/EVD-COD17-butembo/R/butembo_dashboard/data/"
    )
  )
}

#* Summary ---------------------------------------------------------------
# one line per prep step (what came out, how much), then where it went
fmt_n <- function(x) format(x, big.mark = " ", trim = TRUE)
fmt_d <- function(x) format(x, "%d/%m/%Y")

n_status <- table(ll_narr_clean$EVD_status)
status_txt <- paste(
  fmt_n(as.integer(n_status)),
  tolower(names(n_status)),
  collapse = ", "
)
n_dupes <- dplyr::n_distinct(dupes_id$pid)
# results and latest result date per lab (INRB Béni, Laboratoire Mobile)
lab_txt <- lab_data |>
  summarise(
    .by = source,
    n = n(),
    last = max(date_lab_result, na.rm = TRUE)
  ) |>
  arrange(source) |>
  mutate(txt = paste0(source, " ", fmt_n(n), " (latest ", fmt_d(last), ")")) |>
  pull(txt) |>
  paste(collapse = ", ")

cli::cli_h1(
  "Data prep {CONFIG$export_prefix} \u00b7 {format(Sys.time(), '%d/%m/%Y %H:%M')}"
)
cli::cli_text(
  "Linelist source: {.file {fs::path_file(latest_narr_ll)}} ",
  "(modified {format(fs::file_info(latest_narr_ll)$modification_time, '%d/%m/%Y %H:%M')})"
)

cli::cli_h2("Steps")
cli::cli_dl(c(
  "I. Linelist" = paste0(
    fmt_n(nrow(ll_narr_clean)),
    " patients (",
    status_txt,
    "), ",
    "last lab confirmation ",
    fmt_d(max(ll_narr_clean$date_lab_result_1, na.rm = TRUE))
  ),
  "II. Duplicates" = if (n_dupes > 0) {
    paste0(
      "{.strong ",
      n_dupes,
      " pid} in duplicate, see {.file ",
      fs::path_file(dupes_path),
      "}"
    )
  } else {
    "none"
  },
  "III. Transmission" = paste0(fmt_n(nrow(transmission_events)), " links"),
  "IV. HF visits" = paste0(
    fmt_n(nrow(hf_visits)),
    " visits for ",
    fmt_n(dplyr::n_distinct(hf_visits$unique_id)),
    " patients"
  ),
  "V. Lab" = paste0(fmt_n(nrow(lab_data)), " results: ", lab_txt),
  "VI. Quality" = paste0(
    length(quality),
    " tables (",
    toString(names(quality)),
    ")"
  ),
  "VII. Geobase" = fs::path_file(geobase_version),
  "VIII. Alerts" = paste0(
    fmt_n(nrow(alerts_clean)),
    " rows, latest alert ",
    fmt_d(max(alerts_clean$date, na.rm = TRUE))
  )
))

cli::cli_h2("Outputs")
cli::cli_bullets(c(
  if (EXPORT_TO_SHAREPOINT) {
    c("v" = "Linelist + geobase subset exported to SharePoint")
  } else {
    c("!" = "SharePoint export skipped (--no-export)")
  },
  "v" = "{.file {app_data_path}} written ({fs::file_size(app_data_path)})",
  if (!SEND_TO_SERVER) {
    c("!" = "Not sent to episerv (--no-send)")
  } else if (identical(rsync_status, 0L)) {
    c("v" = "Sent to episerv")
  } else {
    c("x" = "Sending to episerv failed (rsync exit {rsync_status})")
  }
))
