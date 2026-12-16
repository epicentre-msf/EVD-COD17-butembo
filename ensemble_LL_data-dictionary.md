# Data dictionary — ensemble linelist (`ensemble_LL.xlsx`, sheet `data`)

Ebola virus disease (EVD) outbreak, Butembo area, North Kivu / Ituri, DRC (COD17, 2026).
One row per case. Read with `skip = 2` (row 1 = section headers, row 2 = variable names).
Snapshot profiled: 2026-12-09 — 5,246 rows, 183 variables. `NA%` below refers to that snapshot.

## Conventions

- Language: values are in **French**.
- **YNDK** variables (yes/no/don't know) use: `Oui` | `Non` | `Inc.` (inconnu). For symptom and
  some contact variables, usually only `Oui` is entered and blank means "not reported".
- **Facility strings** (`facility_notification`, `isolation_site_id`, `HF_name_*`) are
  pipe-delimited: `Facility name | Aire de Santé | Zone de Santé | pcode` (pcode may be `Non trouvé`).
- **Sources** (best guess, to be confirmed):
  - `Local linelist` — official surveillance linelist fields.
  - `Narratif` — extracted by the epi team from the written case narratives.
  - `Lab` — laboratory result exports.
  - `Other` — derived/computed by the team, MSF facility registers, contact-tracing data, or internal workflow.

### Known data-quality caveats (important for automated use)

- Inconsistent capitalisation of coded values: `oui/Oui/OUI`, `lu/Lu`, `katwa/Katwa`, `MANDIMA/Mandima`, `Dédédé` (typo for `Décédé`).
- Some date columns contain **Excel serial numbers** instead of dates (e.g. `date_lab_sample_1`,
  `date_start_HF_visited_2`, `date_start_HF_visited_4`, most dates in lab blocks 4–6).
- Two misnamed columns in lab block 4: `date_lab_result_32` (= date_lab_result_4) and
  `lab_provenance_33` (= lab_provenance_4).
- Stray values from neighbouring columns appear in a few fields (e.g. `Musienene` in
  `infection_butembo_1`, `Wayene` in `source_confidence_2`, a serial number in `lab_provenance_2`).
- `age` is stored as text, not numeric.

---

## 1. Essentials & demographics

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `nom` | Patient full name | Free text | 63 | Local linelist |
| `narratif` | Processing status of the written case narrative by the epi team | `Pas Dispo` \| `Pas Lu` \| `Pre-Traité` \| `Lu - Peu Detaillé` \| `Lu` | 63 | Other (workflow) |
| `adm2_comptabilisation` | Health zone (ZS) to which the case is attributed for counting | Beni, Biena, Butembo, Kalunguta, Katwa, Komanda, Kyondo, Lubero, Mandima, Manguredjipa, Masereka, Musienene, Vuhovi | 65 | Local linelist |
| `adm2_comptabilisation_lab` | Health zone of attribution as recorded in the lab data | Same list as above | 64 | Lab |
| `sex` | Sex | `M` \| `F` | 63 | Local linelist |
| `age` | Age (number, interpret with `age_unit`) | Text-stored number, 0–97 observed | 64 | Local linelist |
| `age_unit` | Unit of `age` | `Ans` \| `Mois` \| `Jour` | 64 | Local linelist |
| `pregnant` | Pregnant at onset (women) | `Oui` \| `Non` \| `Inc.` | 99 | Narratif |
| `breastfeeding` | Breastfeeding at onset (women) | `Oui` \| `Non` \| `Inc.` | 100 | Narratif |
| `patient_site_id` | Official outbreak case ID | e.g. `RDC-NKV-BUT-26-0003`, `RDC-NKV-KAT-26-000021-MVE` | 74 | Local linelist |
| `id_msf` | MSF admission ID at CT/CTE | e.g. `CTE-KIT-0001`, `CT-UCG-0006` | 96 | Other (MSF registers) |
| `id_msf_2` | Second MSF admission ID (re-admission) | Same format | 99 | Other (MSF registers) |
| `job` | Occupation (coded list, ~70 categories) | e.g. `Personnel de santé: Infirmier/ière`, `Mineur - Orpailleur/euse`, `Ménagère`, `Ecolier/ière-Elève`, `Tradipraticien/ne - Médecin traditionnel`, `Inconnu` (full list in `options` sheet, col `JOB`) | 79 | Local linelist / Narratif |
| `HF_name_job` | Facility where the patient works (healthcare workers) | Pipe-delimited facility string | 99 | Narratif |

## 2. Isolation & notification

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `isolated` | Was the patient isolated | `Oui` \| `Non` \| `Inc.` (case varies) | 77 | Local linelist |
| `isolation_site_id` | Isolation facility | `CT Matanda`, `CTE Katwa`, `CTE Kitatumba`, `CT UCG`, `CTE Matanda`, `CT Musienene`, `CTE ITAV` (pipe-delimited strings) | 91 | Local linelist |
| `date_admission_eff` | Effective date of admission to isolation | Date (2026-05-06 .. ) | 91 | Local linelist |
| `dead_upon_arrival` | Dead on arrival at the facility | `Oui` \| `Non` \| `Inc.` | 64 | Narratif |
| `date_notification` | Date the case was notified to surveillance | Date | 68 | Local linelist |
| `week_notification` | ISO week of notification | Numeric, 19–49 | 67 | Other (derived) |
| `type_notification` | Detection route | `Recherche Active` \| `RECOs` \| `Recherche Passive` \| `ESS` | 98 | Local linelist |
| `facility_notification` | Notifying facility | Pipe-delimited facility string | 80 | Local linelist |
| `adm1_name__notif` | Province of notification | `COD Nord-Kivu` \| `COD Ituri` | 64 | Local linelist |
| `adm2_name__notif` | Health zone of notification | ZS names (see caveats on case) | 64 | Local linelist |
| `adm3_name__notif` | Health area (aire de santé) of notification | Free text AS names | 66 | Local linelist |

## 3. Residence & place of onset

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `adm1_name__res` | Province of residence | `COD Nord-Kivu` \| `COD Ituri` | 88 | Local linelist |
| `adm2_name__res` | Health zone of residence | ZS names | 86 | Local linelist |
| `adm3_name__res` | Health area of residence | AS names | 87 | Local linelist |
| `adm4_name__res` | Village/quartier of residence | Free text | 96 | Local linelist |
| `res_equal_onset` | Residence same as place at symptom onset | `Oui` \| `Non` \| `Inc.` | 91 | Narratif |
| `adm1_name__onset` | Province where symptoms began | Province names | 96 | Narratif |
| `adm2_name__onset` | Health zone where symptoms began | ZS names | 96 | Narratif |
| `adm3_name__onset` | Health area where symptoms began | AS names | 96 | Narratif |

## 4. Dates, status & outcome

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `date_symptom_onset` | Date of symptom onset | Date (2026-05-04 .. ) | 79 | Local linelist |
| `delay_admission` | Days from onset to admission | Numeric (−21 .. 28; negatives = data errors) | 92 | Other (derived) |
| `delai_notification` | Days from onset to notification | Numeric (−43 .. 45; negatives = data errors) | 82 | Other (derived) |
| `type_of_exit` | Outcome / exit type | `Décédé` \| `Guéri` \| `Abandon` \| `Transféré` \| `Actif` | 74 | Local linelist |
| `type_of_exit_simple` | Simplified outcome | `Décédé` \| `Guéri` \| `Inconnu` (typo `Dédédé` present) | 63 | Other (derived) |
| `EVD_status` | Case classification | `Confirmé` \| `Probable` (options list also allows `Suspect`, `Non cas`) | 63 | Local linelist |
| `date_exit_eff` | Effective date of exit (death/discharge) | Date | 87 | Local linelist |
| `community_death` | Place type of death | `Communauté` \| `ESS` \| `CTE/CT` (variant `CTE`) | 92 | Local linelist |
| `death_place` | Facility or place of death | Free text | 95 | Narratif |

## 5. Symptoms (all from case narrative; usually only `Oui` entered, blank = not reported)

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `fever` | Fever | `Oui` \| `Non` \| `Inc.` | 88 | Narratif |
| `temp` | Temperature (°C) | Numeric 37.5–40 | 100 | Narratif |
| `nausea` | Nausea / vomiting | `Oui` | 92 | Narratif |
| `diarrhoea` | Diarrhoea | `Oui` \| `Non` | 94 | Narratif |
| `asthenia_weakness` | Asthenia / weakness | `Oui` \| `Non` | 88 | Narratif |
| `loss_of_appetite` | Loss of appetite / anorexia | `Oui` | 93 | Narratif |
| `abdominal_pain` | Abdominal pain | `Oui` | 94 | Narratif |
| `chest_pain` | Chest pain | `Oui` | 98 | Narratif |
| `bone_muscle_pain` | Bone / muscle pain | `Oui` | 97 | Narratif |
| `joint_pain` | Joint pain | `Oui` | 96 | Narratif |
| `headache` | Headache | `Oui` | 92 | Narratif |
| `cough` | Cough | `Oui` | 97 | Narratif |
| `breathlessness` | Difficulty breathing | `Oui` | 97 | Narratif |
| `swallowing_problem` | Difficulty swallowing | `Oui` | 99 | Narratif |
| `sorethroat` | Sore throat | `Oui` | 100 | Narratif |
| `jaundice` | Jaundice | `Oui` | 100 | Narratif |
| `conjunctivitis` | Conjunctivitis / red eyes | `Oui` | 100 | Narratif |
| `skin_rash` | Skin rash | `Oui` | 100 | Narratif |
| `hichups` | Hiccups | `Oui` | 100 | Narratif |
| `pain_eyes_sensitivity_light` | Eye pain / photophobia | `Oui` | 100 | Narratif |
| `coma` | Coma / unconsciousness | `Oui` | 99 | Narratif |
| `confused_disoriented` | Confusion / disorientation | `Oui` | 100 | Narratif |
| `bleeding` | Any haemorrhagic sign | `Oui` \| `Non` \| `Inc.` | 96 | Narratif |
| `bleeding_gum` | Bleeding gums | `Oui` | 100 | Narratif |
| `bleeding_injection_site` | Bleeding at injection site | `Oui` | 100 | Narratif |
| `bleeding_epistaxis` | Nosebleed (epistaxis) | `Oui` | 100 | Narratif |
| `bleeding_melenas` | Melena (black stools) | `Oui` | 100 | Narratif |
| `bleeding_vomit` | Blood in vomit | `Oui` | 100 | Narratif |
| `bleeding_vomito_negro` | Black vomit (vomito negro) | `Oui` | 100 | Narratif |
| `bleeding_hemoptisis` | Haemoptysis | (empty so far) | 100 | Narratif |
| `bleeding_vagina` | Vaginal bleeding | `Oui` | 100 | Narratif |
| `hematomes_petechies_purpura` | Haematomas / petechiae / purpura | `Oui` | 100 | Narratif |
| `bleeding_urine` | Blood in urine (haematuria) | (empty so far) | 100 | Narratif |
| `bleeding_other` | Other bleeding | `Oui` | 100 | Narratif |
| `other_symptoms` | Other symptoms | `Oui` | 100 | Narratif |

## 6. Health facilities visited before isolation (blocks 1–6)

For `N` = 1 to 6, visits in chronological order:

| Variable | Description | Values / format | Source |
|---|---|---|---|
| `HF_name_visited_N` | Nth facility visited before isolation | Pipe-delimited facility string | Narratif |
| `date_start_HF_visited_N` | Start date of that visit/stay | Date (**blocks 2 and 4 contain Excel serials**) | Narratif |
| `date_end_HF_visited_N` | End date of that visit/stay | Date | Narratif |

NA%: block 1 ≈ 90, block 2 ≈ 94, block 3 ≈ 97, blocks 4–6 ≈ 99–100 (block 6 empty so far).

## 7. Laboratory (blocks 1–6, successive samples)

For `N` = 1 to 6:

| Variable | Description | Values / format | Source |
|---|---|---|---|
| `lab_result_N` | Result of the Nth sample | `Positif` \| `Négatif` \| `Inconclusif` | Lab |
| `sample_type_N` | Sample type | `Sang` \| `Swab` \| `Lait Matérnel` | Lab |
| `date_lab_sample_N` | Date the sample was taken | Date (**blocks 1, 4, 5, 6 contain Excel serials**) | Lab |
| `date_lab_result_N` | Date the result was issued | Date (**misnamed `date_lab_result_32` for block 4; serials in blocks 4–6**) | Lab |
| `lab_provenance_N` | Facility the sample came from | Free text (**misnamed `lab_provenance_33` for block 4**) | Lab |
| `lab_id_N` | Laboratory sample ID | e.g. `FHV-NK-BTB-26-002`, `BUT-023` | Lab |

Block 1 also has `week_lab_result_1`: Monday of the ISO week of the first result (date; Source: Other, derived).
NA%: block 1 ≈ 64, block 2 ≈ 94, block 3 ≈ 97, blocks 4–6 ≈ 99–100.

## 8. Exposures & contacts (from case narrative)

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `contact_EVD_case` | Contact with a known/suspected EVD case | `Oui` \| `Non` \| `Inc.` | 91 | Narratif |
| `contact_EVD_body_fluids` | Contact with body fluids of a case | `Oui` \| `Inc.` | 98 | Narratif |
| `contact_EVD_physical` | Direct physical contact with a case | `Oui` \| `Non` \| `Inc.` | 98 | Narratif |
| `contact_EVD_objects` | Contact with objects/linen of a case | `Oui` \| `Non` \| `Inc.` | 98 | Narratif |
| `contact_EVD_house` | Shared household with a case | `Oui` \| `Non` \| `Inc.` | 97 | Narratif |
| `contact_EVD_comment` | Details on the case contact | Free text | 95 | Narratif |
| `contact_funeral` | Attended a funeral | `Oui` \| `Non` \| `Inc.` | 91 | Narratif |
| `contact_funeral_body` | Touched the body at the funeral | `Oui` \| `Non` \| `Inc.` | 99 | Narratif |
| `contact_funeral_comment` | Details on the funeral | Free text | 98 | Narratif |
| `contact_travel` | Travel in the 21 days before onset | `Oui` \| `Non` \| `Inc.` | 93 | Narratif |
| `contact_travel_comment` | Details on travel (place, dates) | Free text | 98 | Narratif |
| `contact_HF` | Visited a health facility before onset | `Oui` \| `Non` \| `Inc.` | 92 | Narratif |
| `contact_HF_comment` | Details on facility visits | Free text | 95 | Narratif |
| `contact_tradi` | Consulted a traditional healer | `Oui` \| `Non` \| `Inc.` | 95 | Narratif |
| `comment_tradi_comment` | Details on traditional healer contact | Free text | 98 | Narratif |
| `contact_non_human` | Contact with animals / bushmeat | `Oui` \| `Non` \| `Inc.` | 95 | Narratif |
| `contact_non_human_comment` | Details on animal contact | Free text | 100 | Narratif |
| `family_in_ETC` | Family member admitted to the ETC | `Oui` \| `Non` \| `Inc.` | 99 | Other (MSF) |
| `family_id` | Family/household grouping ID | Numeric ID | 100 | Other (MSF) |

## 9. Vaccination & contact tracing

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `vaccination_rvsv_yn` | Prior rVSV-ZEBOV vaccination | `Non` \| `Oui - Verbal` \| `Oui - Carte de vaccination` \| `Inconnu` | 92 | Narratif |
| `date_vaccination_rvsv` | Date of rVSV vaccination | Date (empty so far) | 100 | Narratif |
| `year_vaccination_rvsv` | Year of rVSV vaccination (2018–20 outbreak) | 2018, 2019 | 100 | Narratif |
| `contact_tracing_known_yn` | Case was a known/listed contact before onset | `Oui` \| `Non` \| `Inc.` | 92 | Other (contact tracing) |
| `contact_tracing_followed_yn` | Case was being actively followed as a contact | `Oui` \| `Non` \| `Inc.` | 94 | Other (contact tracing) |

## 10. Source of infection (blocks 1–2: most likely and alternative source)

For `N` = 1 (most likely source) and 2 (second/alternative source):

| Variable | Description | Values / format | Source |
|---|---|---|---|
| `transmission_type_N` | Type of transmission event | `Soins au malade` \| `Familiale` \| `Funérailles` \| `Visite occasionnelle` \| `Nosocomiale` \| `Sanguin directe` \| `Animale` \| `Autre` \| `Inconnu` | Narratif |
| `transmission_place_N` | Place type of transmission | `Maison` \| `ESS` \| `Tradipraticien/ne - Médecin traditionnel` | Narratif |
| `HF_name_transmission_N` | Facility where transmission occurred (if nosocomial) | Pipe-delimited facility string | Narratif |
| `infector_ID_N` | Case ID of the presumed infector | `patient_site_id` format | Narratif |
| `infector_name_N` | Name or relationship of the presumed infector | Free text | Narratif |
| `start_exposure_date_N` | Start of the exposure window | Date | Narratif |
| `end_exposure_date_N` | End of the exposure window | Date | Narratif |
| `chain_name_N` | Transmission chain label assigned by the epi team | Short slug, e.g. `init`, `mt_lubwe`, `ucg`, `kalunguta` | Other (epi team) |
| `adm1_name__transmission_N` | Province of transmission | Province names | Narratif |
| `adm2_name__transmission_N` | Health zone of transmission | ZS names | Narratif |
| `adm3_name__transmission_N` | Health area of transmission | AS names | Narratif |
| `infection_butembo_N` | Infection acquired in the Butembo area | `Oui` \| `Non` | Narratif |
| `source_confidence_N` | Confidence in the identified source | `Contact connu` \| `hypothèse` \| `peu probable` | Narratif |

NA%: block 1 ≈ 70–96 depending on field; block 2 ≈ 99–100.

## 11. Comments

| Variable | Description | Values / format | NA% | Source |
|---|---|---|---|---|
| `comments` | Free notes by the epi team (data issues, interpretation) | Free text | 92 | Other (epi team) |
