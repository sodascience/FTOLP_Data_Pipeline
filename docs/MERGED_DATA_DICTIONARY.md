# Merged dataset dictionary

Describes the two output datasets written to `DIR_MERGED` by `src/pipeline/03_merge.R`: **`merged_dataset`** (one row per participant) and **`lps_goals`** (one row per participant with at least one goal, joinable back to `merged_dataset` via `id`). Each is written as `.sav` (SPSS, with full value labels), `.csv`, and `.xlsx` (plain values — see [CSV/XLSX vs. SPSS](#csvxlsx-vs-spss) below).

Generated from the pipeline run of 2026-12-21 (code as on `main` after PRs #8–#10): **13,151 participants, 26 datasets, 18 country codes, 957 columns**. Derived variables (marked *derived*) follow rules that were assumed while the PI was away; the rules and evidence are in the repository's `docs/relevant_variables_decisions.md`. Column names and value labels below are exact. Row counts, value ranges and coverage are a snapshot and will shift on the next pipeline run.

The maintained copy of this file is `docs/MERGED_DATA_DICTIONARY.md` in the code repository; a copy sits next to the data in `DIR_MERGED`.

Which variables are merged is defined in two registries in the code repository, not in this document:
- `config/variables.R` lists every non-scale variable, with its type, English labels and dataset scope.
- `config/scales.R` (`SCALE_PATTERNS`) lists every scale.

Variables the PI asked for that still need a derivation rule or PI input are listed under [Not yet included](#not-yet-included).

## Conventions used throughout

### Dataset groups

"First-stage" below means the pilot plus the first-stage surveys: `BR_PILOT`, `BRPT_277273`, `CN_277273`, `IT_277273`, `SI_277273`, `US_216254`, `US_868141`. Every other dataset is second-stage or "AUTO" (an independently collected dataset). See CLAUDE.md in the repository for the full list.

### Missing-value codes

Every numeric column uses the same three SPSS user-missing codes (see `src/utils/merge_functions.R`, `reason_codes`):

| Code | Meaning | When it's used |
|---|---|---|
| `990` | By design | The source dataset never collected this variable (e.g. `Education_NL` is `990` for every non-Dutch participant) |
| `991` | Technical error | A known data-collection issue. Currently only `LPS_v2_6` for Netherlands (`NL_AUTO`) participants 1–97 (25 rows), a documented instrument bug |
| `999` | Missing | The participant was asked but didn't answer |

Character columns use the same three codes as literal strings (`"990"`, `"991"`, `"999"`), since SPSS string variables can't declare user-missing values the normal way.

In the `.sav` files, read with `haven::read_sav(..., user_na = TRUE)` in R (the default turns all three codes into `NA`), or open them directly in SPSS, to see these as proper missing values labelled `by_design` / `technical_error` / `missing`.

**Caveat (990 vs 999):** `990` is assigned when a column is absent from a source dataset's export. When a survey export contains a question's column but the question was never actually shown, the empty answers come out as `999` instead. Known cases:
- the race items in `TR_999625` (5 of 917 answered)

Scales whose items are *completely* empty in a dataset are coded `990`. Examples: the `Ep_X*_Y*` grid outside MX/TR, and PANAS/SWLS/EASY in `US_868141`, which were in that export but answered by only 2 of 1,466 raw participants, neither of whom survived cleaning. Treat a dataset where a variable is almost entirely `999` with suspicion.

### Substantive codes that look like missing values

Codes `666` ("Prefer not to answer" / "Don't know") and `666666` ("Other") are **real answer options**, not missing-value codes, and are labelled as such. They appear in `SexOrientation`, `EducationAdult1/2`, `FinancialDependency`, `HealthProblem`, `PsychiatricDiagnosis`, `ChildrenAge_under`, and in the source coding of the gender questions.

### Value labels

Numeric coded variables carry one canonical **English** label set in the `.sav` file, plus the 990/991/999 labels. The numeric codes are the same in every dataset; only the source label language differed, mostly Portuguese, which was the base language of the first-stage LimeSurvey template. The label sets are defined in the repository's `config/variables.R` and `config/translations.R`.

### Checkbox (0/1) columns

Multiple-answer questions (occupation, race, religion, adults who raised the participant, life-project domains, CN industry/position) are one column per option:
- `1` = selected, `0` = not selected
- `999` = the participant skipped the whole question (where that can be told apart)
- `990` = not collected

The options are not mutually exclusive, so don't expect them to sum to the group total.

### English translation + `_original` columns

`Sex`, `Gender_v1`, `Gender_v2`, `Nationality`, `Origin`, `ImmigrationCountry` and `Occupation_SK` are stored as text in whatever language the dataset's survey used, translated to English. The untranslated value is kept in a parallel `<column>_original` column (e.g. `Sex_original` holds `"Mulher"` where `Sex` holds `"Female"`). See `config/translations.R` for the lookup tables. A few free-text `Origin` answers that aren't a single country name are left untranslated in both columns.

### Free-text columns

These are open-ended answers kept verbatim and **not translated**:
- `Gender_other`
- `Education_RS`
- `Condition`, `ConditionCH` (raw routing codes)
- `SexOrientation_other`
- `ReligionChristOther`
- `Residence_city`, `Residence_state`
- `Adults_other`
- `HealthProblemWhich`, `PsyDiagnosisWhich`
- `LPSdomains1_other`, `LPSdomains2_other`

Blank answers are `"999"`.

### `id` format

`COUNTRY[_LANGUAGE]_SURVEYID_originalID`, e.g. `CN_277273_123`, `IL_AR_999625_45`, `BRPT_277273_7`. The Brazil pilot (`source_dataset == "BR_PILOT_clean"`) uses its raw survey number instead, e.g. `BR_569687_11100001`; `source_country` still resolves to `BR`. Ids are unique per row in `merged_dataset` and join 1:1 to `lps_goals`, not necessarily in the same row order.

### Column order

Identifiers first, then the variables in the sections below (each translated column followed by its `_original`), then all scale items.

---

## `merged_dataset`

### Identifiers

| Column | Type | Description |
|---|---|---|
| `id` | string | Unique participant identifier, see [id format](#id-format) |
| `source_dataset` | string | Which cleaned source file this row came from, e.g. `"CN_277273_clean"` |
| `source_country` | string | Country code derived from `source_dataset` (token before the first underscore): `BR`, `BRPT`, `CN`, `ES`, `ID`, `IL`, `IN`, `IT`, `MX`, `MZ`, `NL`, `RS`, `RU`, `SI`, `SK`, `TR`, `US`, `ZA`. `BRPT` is a pooled Brazil + Portugal sample that can't be separated; language-suffixed datasets (`IL_AR`, `IN_HI`, `IN_EN`) collapse to the bare country code |

### Study design

| Column | Type | Description |
|---|---|---|
| `Condition` | string | The group a participant was routed to (which additional measures they answered). `BRPT_277273` and `CN_277273` only. Raw codes: `Cond1`, `Cond2` (labelled BCO / JMV in the source), plus BRPT-only codes `30<`, `30<(2)`, `???`, `New`, `New2`, `NoFTO` whose meaning is still to be confirmed with the PI |
| `ConditionCH` | string | China only: for participants who were both a worker and a student, which role was most salient (`Cond1`/`Cond2`); routed them to different measures. Filled for 9 CN participants |

### Nationality, citizenship and migration

| Column | Type | Description |
|---|---|---|
| `Nationality` / `Nationality_original` | string | First-stage only. Country picked from a ~177-country list, translated to English. In the first-stage survey, this is the country where the participant **grew up** (stored with Portuguese country names). `990` for all other datasets, where the nationality question was a yes/no citizenship question (see `Citizen`) |
| `Citizen` | numeric 0/1 | `1` = from / a citizen of the country of data collection, `0` = not. Derived from `Nationality` for first-stage datasets, and from the yes/no question for second-stage datasets. Set to `1` for `IT_AUTO` (local participants only). `990` for `RS_AUTO`, `RU_AUTO_2`, `SK_AUTO` (not asked) |
| `Origin` / `Origin_original` | string | Second-stage, free text: for participants who are not nationals, the country where they grew up. Translated where a single country name was given |
| `Immigration` | numeric 1/2 | First-stage: "Do you currently live in the country where you grew up?" `1` Yes, `2` No |
| `ImmigrationCountry` / `ImmigrationCountry_original` | string | First-stage: country where the participant lives now (if not where they grew up), translated to English |
| `ImmigrationTime_years` / `ImmigrationTime_months` | numeric | First-stage: how long they have lived abroad (years 0–45, months 0–11) |
| `ImmigrationTime` | numeric | Total time abroad in years = `years + months/12`, all first-stage datasets (reproduces the PI team's own values) |
| `National` | numeric (labelled) | *Derived.* `1` Not a foreigner, `2` Foreigner who grew up in the country, `3` Foreigner who did not grow up in the country. Citizens → 1. First-stage non-citizens: moved to the country before age 12 → 2, otherwise 3. Second-stage non-citizens: grew up (`Origin`) in the data-collection country → 2, otherwise 3. `990` for `RS_AUTO`, `RU_AUTO_2`, `SK_AUTO` (not asked) |

### Sex, gender and age

| Column | Type | Description |
|---|---|---|
| `Sex` / `Sex_original` | string | First-stage only: `Female` / `Male` |
| `Gender_v1` / `Gender_v1_original` | string | First-stage gender question: `Female`, `Male`, `Transgender woman`, `Transgender man`, `Queer/Non-binary`, `Prefer not to answer`, `Other` |
| `Gender_v2` / `Gender_v2_original` | string | Second-stage / AUTO gender question: `Female`, `Male`, `Prefer not to answer`, `Other` |
| `Gender_other` | string, free text | "Please specify" text for gender, not translated |
| `Gender_final` | numeric (labelled) | The PI team's own resolved gender, from their files: `1` Woman, `2` Man, `3` TGNC. `BR_PILOT`, `BRPT_277273`, `US` ×2 only. Cases they judged dubious are blank (`999`) |
| `Gender` | numeric (labelled) | *Derived*, the PI's final gender variable, all datasets: `1` Female (women and trans women), `2` Male (men and trans men), `3` Other (queer/non-binary, "other"), `4` Dubious answer (Sex and gender answers contradict, first stage), `666` Prefer not to answer. For BR/PT/US the PI team's `Gender_final` resolves contradictions. **CN caveat:** in CN_277273 the Sex and Gender codes disagree for ~93% of participants (a coding swap in the Chinese survey translation, direction unconfirmed), so CN's `Gender` follows the gender question and no CN answer is flagged dubious. CN's `Sex` should not be used until the PI confirms |
| `Age` | numeric | Age in years. Participants over 65 are kept (no age filter). For `RS_AUTO`, the raw answer was free text: birth years were converted using the 2023 submission date, and unparseable text is `999`. Contains a few implausible values (min 2 in `SK_AUTO`; max 91–99 in `ID_999625`, `IN_HI_999625` and `IN_EN_824323`; 26 under-18s in `RS_AUTO`) |

### Education

`Education` is a closed 1–10 question with **the same numeric coding in every dataset except the Netherlands, Serbia and Slovakia**. The label text differed by language, but the scale was identical, so those datasets share one column.

| Column | Type | Description |
|---|---|---|
| `Education` | numeric 1–10 (labelled) | `1` Some primary school, `2` Complete primary school, `3` Some secondary school, `4` Complete secondary school, `5` Some bachelor's degree (or equivalent), `6` Complete bachelor's degree, `7` Some Master's degree, `8` Complete Master's degree, `9` Some Doctoral degree, `10` Complete Doctoral degree. `990` for NL/RS/SK |
| `Education_NL` | numeric 1–8 (labelled) | Netherlands (`NL_AUTO`) only, Dutch education system: `1` Primary school not completed, `2` Primary school completed, `3` Lower secondary/vocational (VMBO/MBO-1), `4` Upper secondary (HAVO/VWO/MBO-2 to MBO-4), `5` Bachelor's (HBO), `6` Bachelor's (WO), `7` Master's, `8` Doctorate |
| `Education_SK` | numeric 1–5 (labelled) | Slovakia (`SK_AUTO`) only: `1` Primary school, `2` Secondary without school-leaving exam, `3` Secondary with school-leaving exam, `4` Bachelor's, `5` Master's or higher |
| `Education_RS` | string, free text | Serbia (`RS_AUTO`) only. The question was open-ended; kept as-is in Serbian |
| `Education_general` | numeric (labelled) | *Derived*, comparable across all datasets: `1` Incomplete elementary, `2` Elementary, `3` High school, `4` Higher education, by highest level completed. From `Education` (1 → 1; 2–3 → 2; 4–5 → 3; 6–10 → 4), `Education_NL`, `Education_SK` and a lookup of the Serbian free-text answers |

### Occupation

Six checkbox flags with the same structure in every dataset except Serbia (not collected) and Slovakia (`Occupation_SK`, a single choice).

| Column | Type | Description |
|---|---|---|
| `Occupation_student` | 0/1 | Currently a student |
| `Occupation_grantholder` | 0/1 | Holds a research/study grant (not offered in `RU_AUTO_1`, `ZA_AUTO`) |
| `Occupation_worker` | 0/1 | Employed. In South Africa, full-time and part-time employment are combined into this flag |
| `Occupation_jobless` | 0/1 | Unemployed |
| `Occupation_retired` | 0/1 | Retired |
| `Occupation_other` | 0/1 | Selected "other" / wrote in another occupation (the free text isn't kept). Not offered in `ZA_AUTO` |
| `Occupation_SK` / `Occupation_SK_original` | string | Slovakia only, translated: `Employed / self-employed`, `Unemployed`, `Student`, `Disability pension`, `Old-age pension / retired` |

### Race / ethnicity

Checkbox flags, collected in the first-stage datasets and most of the second stage. **Not collected** in `IL_AR_999625`, `IL_AR_AUTO`, `RU_999625`, `RU_AUTO_2`, `NL_AUTO`, `RS_AUTO`, `SK_AUTO`, `IT_AUTO` (all `990`); `TR_999625` is almost entirely `999` (see the [990 vs 999 caveat](#missing-value-codes)).

| Column | Type | Description |
|---|---|---|
| `Race_asian` | 0/1 | Asian |
| `Race_caucasian` | 0/1 | White / Caucasian |
| `Race_latino` | 0/1 | Latino/a |
| `Race_indian` | 0/1 | Indian (South Asian) |
| `Race_american` | 0/1 | Indigenous (American) |
| `Race_black` | 0/1 | Black |
| `Race_pacific` | 0/1 | Pacific Islander |
| `Race_midleeastern` | 0/1 | Middle Eastern |
| `Race_brown` | 0/1 | Brazil only (`BR_PILOT`, `BRPT_277273`). Derived: `1` for participants who chose "other" and wrote "pardo/parda" (12 + 45 participants); those answers are then no longer counted in `Race_other`. Added after the fact by the PI's team because so many Brazilian participants wrote it in |
| `Race_coloured` | 0/1 | South Africa (`ZA_AUTO`) only: "Coloured" |
| `Race_noanswer` | 0/1 | Prefer not to answer |
| `Race_other` | 0/1 | Chose "other" / wrote in another race or ethnicity. Derived from the free text: `0` if the participant answered the question but left this blank, `999` if they skipped the whole question. The free text itself isn't kept |
| `Race_ZA` | numeric 1–6 (labelled) | South Africa's original single-choice answer, which is mapped onto the flags above: `1` African Black, `2` Coloured, `3` Indian, `4` White, `5` Other, `6` Prefer not to answer |

`RU_AUTO_1` only answered for 8 of its 132 participants. Its source recorded only ticked boxes, so unticked options were set to `0` for the participants who ticked at least one.

### Impact of COVID and of the war

| Column | Type | Description |
|---|---|---|
| `COVID1` | numeric 1–5 (labelled) | How concerned the participant is about the COVID-19 crisis: `1` Not concerned at all … `5` Extremely concerned. Not collected in `BR_PILOT`, `IT_855796`, `IT_AUTO`, `NL_AUTO`, `RS_AUTO`, `RU_AUTO_1`, `SK_AUTO`, `ZA_AUTO` |
| `COVID2` | numeric 1–5 (labelled) | How much the crisis influenced their answers in this survey: `1` Not at all … `5` Extremely. Same coverage as `COVID1` |
| `War1`, `War2` | numeric 1–5 | Russia only (`RU_999625`, `RU_AUTO_2`): impact of the war. **Unlabelled**: question text and value labels are empty in the source |

### Country-specific sociodemographics

| Column | Type | Description |
|---|---|---|
| `Caste` | numeric 1–3 (labelled) | India only (`IN_EN_824323`, `IN_HI_999625`): `1` General category, `2` SC/ST and other minorities, `3` OBC. Labels come from `IN_EN_824323`; `IN_HI_999625` uses the same codes with empty labels |
| `Marital` | numeric 1–4 | Indonesia (`ID_999625`) only: marital status. **Unlabelled** in the source |
| `finance` | numeric 1–3 (labelled) | South Africa only, perceived financial security: `1` No financial problems / more income than needed, `2` Some financial problems from time to time / just enough, `3` Serious financial problems / not enough |
| `Industry_SQ001` … `Industry_SQ014` | 0/1 | China (`CN_277273`) only: industry of work, one checkbox per option. Category names aren't in the export yet. A few participants ticked two (the PI wants this as a single variable later) |
| `Position_SQ001` … `Position_SQ005` | 0/1 | China only: job position, one checkbox per option; same caveats as Industry |
| `Industry` | numeric (labelled) | *Derived*, CN only: number of the ticked Industry box (1–14), `98` More than one selected, `999` none. **Labels are placeholders** ("Industry option 1 (name pending)") until the category names are known |
| `Position` | numeric (labelled) | *Derived*, CN only: number of the ticked Position box (1–5), `98` More than one selected, `999` none. Placeholder labels as above |
| `Marital_SK` | numeric (labelled) | Slovakia only: `1` Single, `2` In a relationship, `3` Married, `4` Divorced, `5` Widowed |
| `HouseholdSize_SK` | numeric | Slovakia only: number of people living with the participant (not counting themselves) |
| `Children_SK` | numeric (labelled) | Slovakia only: `1` No, `2` Yes all underage, `3` Yes some underage, `4` Yes all adult |
| `Residence_SK` / `ResidenceSize_SK` | numeric (labelled) | Slovakia only: village vs town; size of the municipality (7 bands from under 1,000 to over 100,000) |
| `Region_SK` | numeric (labelled) | Slovakia only: region of permanent residence (8 Slovak regions) |
| `Handedness_SK` | numeric (labelled) | Slovakia only: `1` Right-handed, `2` Left-handed |
| `Religiosity_SK` | numeric (labelled) | Slovakia only: "Are you religious?" `1` No … `5` Yes |
| `SurveyDifficulty_SK` | numeric (labelled) | Slovakia only: how demanding the preceding items were, `1` not at all … `7` very |

### First-stage sociodemographics

Collected in the first-stage datasets only (`990` everywhere else). Where noted, a few items weren't in every first-stage survey.

| Column | Type | Description |
|---|---|---|
| `SexOrientation` | numeric (labelled) | `1` Heterosexual, `2` Homosexual (gay), `3` Bisexual, `666` Prefer not to answer, `666666` Other. Not in `BR_PILOT` |
| `SexOrientation_other` | string, free text | Self-described orientation |
| `LGBT` | numeric (labelled) | *Derived*: `1` Not LGBT, `2` LGBT (homosexual, bisexual or "other" orientation, or a trans/queer gender identity), `666` Prefer not to answer. The PI team's own value is used for BR/PT/US where given. The pilot didn't ask orientation, so it's `999` there except for 3 participants |
| `Religion_agnostic`, `_atheist`, `_buddhist`, `_confucian`, `_catholic`, `_protestant`, `_kardecist`, `_lutheran`, `_anglican`, `_adventist`, `_jehovah`, `_mormon`, `_christianother`, `_hindu`, `_islamic`, `_jewish`, `_afrobrazilian`, `_taoism`, `_shinto`, `_noanswer` | 0/1 | Religion / spiritual belief (multiple answers allowed) |
| `Religion_other` | 0/1 | Chose "other" / wrote in another religion (derived from free text like `Race_other`; the text isn't kept) |
| `ReligionChristOther` | string, free text | Which other Christian religion |
| `ReligionImportance` | numeric 1–5 (labelled) | Importance of spiritual/religious belief: `1` Not at all important … `5` Extremely important |
| `Residence_city`, `Residence_state` | string, free text | City / state (or equivalent) where the participant currently lives |
| `Relationship` | numeric 1–6 (labelled) | `1` Single, `2` In a romantic relationship, `3` In a stable union / living together, `4` Married, `5` Separated / divorced, `6` Widowed |
| `RelationshipTime_years` / `_months` | numeric | Length of the current relationship |
| `RelationshipTime` | numeric | Total relationship length in years = `years + months/12` |
| `Children` | numeric (labelled) | Has children: `1` No, `2` Yes |
| `ChildrenQuantity` | numeric | Number of children (a couple of implausibly high values, max 31) |
| `ChildrenAgeOlder`, `ChildrenAgeYounger`, `ChildrenAgeOnly` | numeric | Age of the oldest / youngest / only child (`ChildrenAgeOnly` not in `US_216254`) |
| `ChildrenAge_under` | numeric (labelled) | `BR_PILOT` only: `1` No underage children, `2` Has underage children, `666` Prefer not to answer |
| `Adults_mom`, `_dad`, `_stepmom`, `_stepdad`, `_grandma`, `_grandpa`, `_aunt`, `_uncle`, `_sister`, `_brother` | 0/1 | The (up to two) adults most responsible for raising the participant |
| `Adults_other` | string, free text | Other adult who raised them |
| `EducationAdult1`, `EducationAdult2` | numeric 1–10 (labelled) | Education of the two adults who raised them, same 1–10 scale as `Education`, plus `666` Don't know / not sure |
| `FinancialDependency` | numeric (labelled) | Financially dependent on someone: `1` No, `2` Yes, `666` Prefer not to answer |
| `FamilyIncome` | numeric | Approximate monthly family income. **Asked in local currency** (the Portuguese question says Brazilian reais), so not comparable across countries as-is |
| `FamilyIncomePeople` | numeric | Number of people living on that income (including the participant) |
| `HealthProblem` | numeric (labelled) | Has a chronic health problem affecting quality of life and/or life expectancy: `1` No, `2` Yes, `666` Prefer not to answer |
| `HealthProblemWhich` | string, free text | Which health problem |
| `HealthProblemTime_years` / `_months` | numeric | How long they've known about it |
| `HealthProblemTime` | numeric | Total, in years = `years + months/12` |
| `PsychiatricDiagnosis` | numeric (labelled) | Ever received a psychiatric diagnosis: `1` No, `2` Yes, `666` Prefer not to answer |
| `PsyDiagnosisWhich` | string, free text | Which diagnosis |
| `PsyDiagnosisNow` | numeric (labelled) | Still has symptoms: `1` No, `2` Yes. Not in `BR_PILOT` |
| `PsyTreatment` | numeric (labelled) | Currently in psychiatric/psychotherapeutic treatment: `1` No, `2` Yes |
| `PsyTreatmentTime_years` / `_months`, `PsyTreatmentTime` | numeric | For how long (total = `years + months/12`). Not in `BR_PILOT` |
| `PsyTreatmentPast` | numeric (labelled) | Received treatment in the past: `1` No, `2` Yes. Not in `BR_PILOT`, `IT_277273` |
| `PsyTreatmentPastTime_years` / `_months`, `PsyTreatmentPastTime` | numeric | For how long (total = `years + months/12`). Not in `BR_PILOT`, `IT_277273` |

### Life-project domains (first stage)

Asked right after participants listed their life goals (see [`lps_goals`](#lps_goals)). Not in `BR_PILOT`.

| Column | Type | Description |
|---|---|---|
| `LPSdomains1_education`, `_work`, `_goods`, `_love`, `_parenting`, `_family`, `_friends`, `_community`, `_religion`, `_health`, `_personality`, `_appearance`, `_fame`, `_leisure` | 0/1 | "Based on the goals you listed, select the life domains these goals relate to" (one checkbox per domain) |
| `LPSdomains1_other` | string, free text | Other domain |
| `LPSdomains2_*` (same 14 domains) | 0/1 | A second pass over the same domains. The question text is truncated in the source; what distinguishes it from `LPSdomains1` is still to be confirmed with the PI. `US_216254` lacks `_religion`, `_personality`, `_appearance`, `_fame` |
| `LPSdomains2_other` | string, free text | Other domain |
| `LPSintegration` | numeric (labelled) | How the participant filled in the LPS: `1` Viewing the listed goals as a whole, `2` Could not see the goals as a whole, so answered thinking of the most important ones (the source label is truncated; "most important" is inferred) |

### Scales

All scale items are numeric responses; missing-value codes apply as everywhere else. A participant only saw the scales of their own survey, so `990` is expected and common. Item counts and observed ranges are from the current data.

#### Core scales

| Prefix | Scale | Items | Range | Datasets |
|---|---|---|---|---|
| `FTOS_v1_#` | Future Time Orientation Scale, first-stage form | 18 | 1–7 | First stage (not `BR_PILOT`) + `SK_AUTO`, which fielded the full 18-item form and is relabelled to v1 |
| `FTOS_v2_#` | Future Time Orientation Scale, second-stage form | 8 | 1–7 | All second-stage / AUTO except `SK_AUTO` |
| `FTOS_pilot_#` | Future Time Orientation Scale, pilot form | 15 | 1–5 | `BR_PILOT` |
| `LPS_v1_#` | Life Projects Scale, first-stage form | 22 | 1–7 | First stage (not `BR_PILOT`) |
| `LPS_v2_#` | Life Projects Scale, second-stage form | 8 | 1–7 | All second-stage / AUTO, including `SK_AUTO`. `LPS_v2_6` has 25 `991` rows (`NL_AUTO`) |
| `LPS_SK_9`, `LPS_SK_10` | Slovakia's two extra LPS items | 2 | 1–7 | `SK_AUTO` only. Slovakia fielded a 10-item LPS; items 1–8 are `LPS_v2`, these two are kept separately so they don't mix into `LPS_v2` |
| `LPS_pilot_#` | Life Projects Scale, pilot form | 21 | 1–5 | `BR_PILOT` |

#### Other psychological scales

| Prefix | Scale | Items | Range | Datasets |
|---|---|---|---|---|
| `Psy_DGI#` / `DGI_#` | Dispositional Goal Instrumentality (two column-name variants) | 7 | 1–5 | First stage, `IT_AUTO` |
| `Psy_LOT#` | Life Orientation Test | 6 | 1–5 | `BR_PILOT`, `BRPT_277273` |
| `IPIP_#` | IPIP personality items (International Personality Item Pool); item text is missing from the export, so which IPIP scale is unconfirmed | 25 | 1–5 | `ID_999625` |
| `MLQ_#` | Meaning in Life Questionnaire | 10 | 1–7 | `BR_PILOT`, `BRPT`, `CN`, `US` ×2, `ZA_AUTO` |
| `AS_#` | Authenticity Scale | 12 | 1–7 | `BR_PILOT`, `BRPT`, `CN`, `US` ×2 |
| `GRIT_#` | Grit Scale | 10 | 1–5 | `US` ×2 |
| `CAAS_#` | Career Adapt-Abilities Scale | 24 | 1–5 | First stage, `ID_999625`, `IT_AUTO` |
| `CAAS_S_#` | Career Adapt-Abilities Scale, South African variant | 12 | 1–5 | `ZA_AUTO` |
| `ES_#` | Existential Scale | 16 | 1–5 | `CN_277273` |
| `ESW_PS#` | Existential Scale – Work | 11 | 1–5 | `CN_277273` |
| `HS_#` | HS scale | 8 | 1–5 | `BRPT_277273` |
| `DASS_#` | Depression Anxiety Stress Scales | 21 | 1–4 | `SI_277273` |
| `IT_#` | Italian Time Perspective scale | 17 | 1–5 | `IT_277273` |
| `DMF_#` | Decision Making Fluency | 14 | 1–5 | `IT_277273` |
| `BRS_#` | Brief Resilience Scale | 6 | 1–5 | `CN_277273` |
| `FS_SES#` | Flourishing Scale | 8 | 1–7 | `CN_277273` |
| `Psy_CIPIP#` | IPIP Conscientiousness items (conscientiousness / self-control statements, e.g. "I complete tasks successfully", "I act without thinking"); instrument still to be confirmed with the PI. Previously mislabelled "Circumplex of Interpersonal Problems". Used in the BRPT quality checks (straightlining, zigzag, outliers) since 2026-12-21 | 24 | 1–5 | `BRPT_277273` |

#### Additional measures added by local teams

Kept under their raw names. Several acronyms are not yet confirmed (marked "?"). None of these were used by the cleaning filters, apart from their embedded attention checks where present.

| Prefix | Measure | Items | Range | Datasets |
|---|---|---|---|---|
| `PANAS_#` | Positive and Negative Affect Schedule | 20 (10 in `MZ`) | 1–5 | `BRPT`, `ES_999625`, `MZ`, `TR_999625` |
| `SWLS_#` | Satisfaction With Life Scale | 5 | 1–7 | `BRPT`, `ES_999625`, `IT_AUTO`, `MZ`, `NL_AUTO`, `SK_AUTO`, `TR_999625` |
| `EASY_<item>#0`, `EASY_<item>#1` | EASY goal ratings: 50 items × 2 ratings (scale 1, scale 2) | 100 | 1–5 | `BRPT`, `NL_AUTO` |
| `Ep_X#_Y#` | 15 × 2 grid in survey 999625, measure not yet identified | 30 | 1–2 | Values only in `MX_999625` (374 participants) and 2 in `TR_999625` |
| `ZTPI_#` | Zimbardo Time Perspective Inventory | 15 | 1–5 | `RU_999625`, `RU_AUTO_1`, `RU_AUTO_2` |
| `CFC_#` | Consideration of Future Consequences | 6 | 1–7 | `RU_999625`, `RU_AUTO_1`, `RU_AUTO_2` |
| `IPS_#` | IPS ? | 9 | 1–7 | `IL_AR_999625`, `IL_AR_AUTO` |
| `MH_#` | MH ? (mental health) | 14 | 1–6 | `IN_HI_999625` |
| `SH#` | SH ? | 6 | 1–4 | `IN_HI_999625` |
| `RFA_#` | RFA ? | 4 | 1–5 | `IN_HI_999625` |
| `FM_#` | FM ? | 4 | 1–5 | `IN_HI_999625` |
| `FSL` | FSL ? (single item) | 1 | 1–5 | `IN_HI_999625` |
| `PiL#_1` | PiL ? | 16 | 1–7 | `TR_999625` |
| `FTPtr_#` | FTPtr ? (future time perspective) | 10 | 1–7 | `TR_999625` |
| `Prospera_#` | Prospera ? | 7 | 1–5 | `IT_277273` |
| `JSS_#` | JSS ? | 3 | 1–5 | `CN_277273` |
| `CAMS_#` | CAMS ? | 12 | 1–4 | `IT_855796` |
| `BAT_#` | BAT ? | 13 | 1–4 | `IT_855796` |
| `Pol_#` | Political orientation (1 extremely liberal … 7 extremely conservative) | 3 | 1–7 | `IT_855796` |
| `MF#` | Mindfulness familiarity ("Do you know mindfulness?" …) | 4 | 1–7 | `IT_855796` |
| `Nat#` | Time spent outdoors in nature | 2 | 1–9 | `IT_855796` |
| `Bar` | Member of a pro-environmental movement (1 Yes, 2 No) | 1 | 1–2 | `IT_855796` |
| `bfi2_#` | Big Five Inventory-2 | 60 | 1–5 | `SK_AUTO` |
| `deference_#` | Deference items ? | 16 | 1–6 | `SK_AUTO` |
| `crt_#` | Cognitive Reflection Test (free numeric answers) | 3 | 0.05–96 | `SK_AUTO` |
| `verbal_crt_#` | Verbal CRT (free numeric answers) | 10 | 0–17600 | `SK_AUTO` |
| `cantril_#` | Cantril ladder | 3 | 0–10 | `SK_AUTO` |
| `SSS_1` | Subjective social status ladder | 1 | 1–9 | `SK_AUTO` |
| `DIDS_#` | DIDS ? | 25 | 1–5 | `ZA_AUTO` |
| `UMICS_#` | UMICS ? | 13 | 1–5 | `ZA_AUTO` |
| `SCCS_#` | SCCS ? | 12 | 1–5 | `ZA_AUTO` |
| `UPS_#` | UPS ? | 6 | 1–4 | `ZA_AUTO` |

Attention-check items embedded in the surveys (`FTOS_x`, `LPS_x`, `CAAS_x`, `SWLS_x`, `CFC_x`, `IPS_x`, `MH_x`, `FTPtr_x`, `DMF_x`, …) were used during cleaning (`02_clean.R`) to drop participants who failed them, and are **not** in this file.

---

## `lps_goals`

A separate file: 10,428 rows, one per participant with at least one goal recorded. It's separate because `LPSgoal#_content` / `LPSgoal#_age` are open-ended per-goal items rather than a fixed set of columns. Join back to `merged_dataset` on `id`.

| Column | Type | Description |
|---|---|---|
| `id` | string | Same participant identifier as `merged_dataset.id` |
| `source_dataset` | string | Same as `merged_dataset.source_dataset` |
| `source_country` | string | Same as `merged_dataset.source_country` |
| `LPSgoal1_content` … `LPSgoal15_content` | string | Free-text description of the participant's Nth life goal (up to 15; most participants have far fewer) |
| `LPSgoal1_age` … `LPSgoal15_age` | numeric | Target age for reaching that goal |

Unlike `merged_dataset`, unanswered goal slots here are plain `NA`, not `999`/`990`, because this file is extracted before the missing-value coding step.

---

## Not yet included

- **`HealthProblem_real`, `PsyDiagnosis_real`.** Empty in the PI team's files, and recreating them needs hand-coding of free text.
- **Labels** for `War1/2`, `Marital`, `IN_HI_999625`'s `Caste`, and the Industry/Position category names. Also identification of the `Ep_X*_Y*` grid and of the unconfirmed acronyms above.

The derived variables above (`Gender`, `National`, `Education_general`, `LGBT`, `Industry`, `Position`, the `*Time` totals) rest on assumptions still to be confirmed by the PI. See `docs/relevant_variables_decisions.md` in the repository, section C, for the open questions.

---

## CSV/XLSX vs. SPSS

The `.csv` and `.xlsx` versions contain the same values as `.sav`, but without SPSS value-label metadata. Coded columns show raw numbers (`1`–`10`, `990`/`991`/`999`, `666`, …) rather than labels. Use the `.sav` file (opened in SPSS, or read with `haven::read_sav(..., user_na = TRUE)` in R) to have labels attached, or use the tables above to interpret the raw values.
