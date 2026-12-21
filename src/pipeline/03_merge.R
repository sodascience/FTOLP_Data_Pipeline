# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# 03_merge.R - COMBINE ALL CLEANED DATASETS INTO SINGLE FILE
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PURPOSE: Merge all cleaned country/language-specific datasets into one
#          comprehensive dataset for analysis. Handles type mismatches,
#          missing value codes, and data structure inconsistencies.
#
# INPUTS:  Cleaned .sav files from DIR_CLEAN (output of 02_clean.R)
#          - ~40 [dataset]_clean.sav files
#          - Each contains cleaned responses with SPSS labelled format
#
# OUTPUTS: Combined dataset, left in global environment as "merged_df" and
#          written to DIR_MERGED as merged_dataset.sav / .csv / .xlsx
#          - Single dataframe with all participants
#          - Standardized column types
#          - Consistent missing value coding
#          - SPSS-compatible labelled format preserved
#
# KEY CHALLENGES SOLVED:
#   1. Type mismatches: Same column stored as character in one dataset, numeric in another
#   2. Missing value codes: Different datasets use different NA codes (999, -99, etc.)
#   3. Label conflicts: Duplicate/conflicting value labels when merging datasets
#   4. Padding NAs: bind_rows() creates NAs for columns not present in all datasets
#
# PROCESSING STEPS:
#   1. Load all cleaned files
#   2. Standardize column types (categorical→character, numeric→numeric)
#   3. Label existing missing values with SPSS codes (990-999)
#   4. Normalize value labels pre-merge to avoid bind_rows() label-conflict warnings
#   5. Merge all datasets with bind_rows()
#   6. Label padding NAs (990 = "by design", i.e. variable not collected in that dataset)
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

# Load required libraries
library(tidyverse)
library(haven)
library(purrr)
library(dplyr)
library(labelled)
library(writexl)
library(lubridate)
library(here)

# Preparation ----
# Load configuration and helper functions
source(here::here("config", "paths.R"))
source(here::here("src", "utils", "merge_functions.R"))
source(here::here("src", "utils", "validation.R"))
source(here::here("config", "scales.R"))
source(here::here("config", "translations.R"))
source(here::here("config", "variables.R"))  # depends on translations.R
source(here::here("config", "derivations.R"))
source(here::here("src", "utils", "derive_functions.R"))

# LOAD ALL CLEANED DATASETS
# Read all .sav files from clean directory and subfolders and store in named list
file_list <- list.files(
  path = DIR_CLEAN,                   # Clean directory (output from 02_clean.R)
  pattern = "\\.sav$",                # Only .sav files
  full.names = TRUE,                  # Full paths needed for reading
  recursive = TRUE                    # Include subdirectories
)

# Load all files into list of dataframes
dfs <- lapply(file_list, read_sav)

# Name each dataframe by its filename (without .sav extension)
# E.g., "CN_277273_clean.sav" becomes "CN_277273_clean"
names(dfs) <- gsub("\\.sav$", "", basename(file_list))

# Add source_dataset column to each dataframe
for (df_name in names(dfs)) {
  dfs[[df_name]]$source_dataset <- df_name
}

# Define SPSS missing value codes
# These will be applied to all numeric columns when merging
# NOTE: SPSS only allows up to 3 user-missing values per variable
# We use: 990 (by design), 991 (technical error), 999 (missing)
all_na_values <- c(990, 991, 999)

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Rename variables based on data collection stage
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Gender: For pilot and first stage datasets, Gender_v1; others: Gender_v2
# Use the Datasets list from config/paths.R to identify which datasets belong to which stage
for (df_name in names(dfs)) {
  # if df_name starts with any of the datasets in first_stage or "BR_PILOT", rename Gender to Gender_v1,
  # else rename Gender to Gender_v2
  if (any(grepl(paste(DATASETS$first_stage, collapse = "|"), df_name)) || grepl("^BR_PILOT", df_name)) {
    dfs[[df_name]] <- dfs[[df_name]] %>%
      rename(Gender_v1 = Gender)
  } else {
    dfs[[df_name]] <- dfs[[df_name]] %>%
      rename(Gender_v2 = Gender)
  }
}

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Process Nationality, Citizen, and Origin variables ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Nationality means different things depending on the collection stage:
#
#   PILOT / FIRST_STAGE / "auto" datasets:
#     Nationality = country code with categorical labels → keep as character country name
#
#   SECOND_STAGE datasets (all others):
#     Nationality = citizen indicator (yes/no, labelled, may vary by language
#     and encoding: 0/1, 1/2, etc.) → decode using label text → Citizen (0/1)
#     yes = is a citizen (1), no = not a citizen (0)
#
# Origin = country where participant grew up → character country name

# Stage 1 auto datasets: have country-name Nationality (like first_stage)
# Stage 2 auto datasets (RU_AUTO_1, NL_AUTO, etc.) have yes/no Nationality like other second-stage datasets
FIRST_STAGE_AUTO <- c("IT_AUTO")

# Helper: TRUE if df_name belongs to pilot, first_stage, or Stage 1 auto groups
is_country_nationality <- function(df_name) {
  any(sapply(DATASETS$pilot,       function(p) grepl(p, df_name, fixed = TRUE))) ||
  any(sapply(DATASETS$first_stage, function(p) grepl(p, df_name, fixed = TRUE))) ||
  any(sapply(FIRST_STAGE_AUTO,     function(p) grepl(p, df_name, fixed = TRUE)))
}

# VALIDATE: every DATASETS$pilot / DATASETS$first_stage / FIRST_STAGE_AUTO entry
# should match at least one dataset actually loaded from DIR_CLEAN. A token
# matching nothing means is_country_nationality() silently misclassifies that
# dataset's stage - the same failure mode that broke Gender/Nationality
# routing for BR_PILOT before its filename casing was fixed to match
# DATASETS$pilot.
assert_datasets_exist(
  c(DATASETS$pilot, DATASETS$first_stage, FIRST_STAGE_AUTO),
  names(dfs),
  context = "03_merge.R pilot/first_stage/auto groupings",
  fixed = TRUE
)

# Multilingual pattern for "yes / is a citizen"
# Languages inferred from dataset name prefixes (CN, EN, ES, IT, BRPT, SI, NL)
# plus additional languages anticipated in second-stage data collection
citizen_yes_pattern <- paste0(
  "^(",
  "yes",            # English (EN)
  "|ja",            # German (DE), Dutch (NL), Slovenian (SI), Scandinavian
  "|s[i\u00ed\u00ec]", # Spanish s\u00ed (ES), Italian s\u00ec (IT), informal si
  "|sim",           # Portuguese (BRPT)
  "|oui",           # French (FR)
  "|да",            # Russian (RU), Bulgarian, Serbian/Macedonian Cyrillic
  "|tak",           # Polish (PL)
  "|так",            # Ukrainian Cyrillic
  "|ano",           # Czech (CZ)
  "|\u00e1no",      # Slovak
  "|da",            # Croatian (HR), Serbian Latin, Romanian (RO), Albanian
  "|evet",          # Turkish (TR)
  "|igen",          # Hungarian (HU)
  "|ναι",            # Greek (GR)
  "|نعم",            # Arabic (AR)
  "|\u662f",        # Chinese \u662f (CN)
  "|\u662f\u7684",  # Chinese \u662f\u7684
  "|\uc608",        # Korean formal \uc608
  "|\ub124",        # Korean informal \ub124
  "|כן",            # Hebrew (HE)
  "|ใช่",            # Thai (TH)
  "|हाँ",            # Hindi (HI)
  "|c\u00f3",       # Vietnamese (VI) c\u00f3
  "|kyll\u00e4",    # Finnish (FI) kyll\u00e4
  "|ta",            # various
  ")"
)

# Per-dataset regex patterns for deriving Citizen from decoded Nationality strings.
# Covers the Portuguese label text the first-stage/pilot LimeSurvey exports
# actually store (the survey's base language - every first-stage dataset's
# 177-country list is labelled in Portuguese, e.g. "Eslovênia", "Estados
# Unidos da América", whatever language the participant saw), plus local-language
# and English equivalents for files exported differently.
#
#   CN_*    : China, Hong Kong, Macau, Taiwan (Chinese / English / Portuguese)
#   ES_*    : España / Espanha / Spain
#   IT_*    : Italia / Itália / Italy
#   BRPT_*  : Brasil / Brazil, Portugal (mixed pool)
#   SI_*    : Slovenija / Eslovênia / Slovenia
#   US_*    : Estados Unidos da América / United States / USA. "America" only as
#             a whole word - as a bare substring it also matched the "Ilhas do
#             Pacífico (... Samoa Americana ...)" label.
citizen_country_patterns <- list(
  CN    = paste0(
    "\u4e2d\u56fd\u5927\u9646|\u4e2d\u56fd|\u4e2d\u534e\u4eba\u6c11\u5171\u548c\u56fd",  # 中国大陆 / 中国 / 中华人民共和国
    "|\u9999\u6e2f",                           # 香港
    "|\u6fb3\u95e8|\u6fb3\u9580",               # 澳门 / 澳門
    "|\u53f0\u6e7e|\u53f0\u7063",               # 台湾 / 台灣
    "|Mainland China|Hong Kong|Macau|Macao|Taiwan|China"
  ),
  ES    = "Espa\u00f1a|Espana|Espanha|Spain",    # España / Espanha
  IT    = "Italia|Italy|Itália",
  BRPT  = "Brasil|Brazil|Portugal",
  SI    = "Slovenija|Slovenia|Eslov[e\u00ea]nia",  # Eslovênia (Portuguese)
  US    = paste0(
    "Estados Unidos",                          # Estados Unidos da América (Portuguese)
    "|United States|\\bUSA\\b|U\\.S\\.A\\.|\\bU\\.S\\.|\\bAmerica\\b"
  )
)

# Helper: return the citizen pattern for a given df_name, or NULL if not found
get_citizen_pattern <- function(df_name) {
  if      (grepl("^CN",           df_name)) citizen_country_patterns[["CN"]]
  else if (grepl("^ES",           df_name)) citizen_country_patterns[["ES"]]
  else if (grepl("^IT",           df_name)) citizen_country_patterns[["IT"]]
  else if (grepl("^BRPT|^BR_PILOT", df_name)) citizen_country_patterns[["BRPT"]]
  else if (grepl("^SI",           df_name)) citizen_country_patterns[["SI"]]
  else if (grepl("^US",           df_name)) citizen_country_patterns[["US"]]
  else NULL
}

for (df_name in names(dfs)) {
  df <- dfs[[df_name]]

  # --- Nationality ---
  if ("Nationality" %in% names(df)) {
    nat_col <- df[["Nationality"]]

    if (is_country_nationality(df_name)) {
      # Pilot / first_stage / auto: country code → decode to country name string
      if (is.labelled(nat_col)) {
        df[["Nationality"]] <- as.character(as_factor(nat_col))
      } else {
        df[["Nationality"]] <- as.character(nat_col)
      }
      # Row-level NAs: variable present but participant did not answer → true missing
      df[["Nationality"]][is.na(df[["Nationality"]])] <- "999"

      # Derive Citizen from the decoded Nationality value:
      #   - "auto" datasets: all participants are local → Citizen = 1
      #   - other pilot/first_stage: match decoded country name against known patterns
      #   - Nationality = "999" (true missing) → Citizen = NA
      if (grepl("auto", df_name, ignore.case = TRUE)) {
        df[["Citizen"]] <- 1L
      } else {
        pattern <- get_citizen_pattern(df_name)
        if (!is.null(pattern)) {
          nat_decoded <- df[["Nationality"]]
          df[["Citizen"]] <- as.integer(
            grepl(pattern, nat_decoded, ignore.case = TRUE, perl = TRUE)
          )
          # True-missing Nationality → Citizen is also missing
          df[["Citizen"]][nat_decoded == "999"] <- NA_integer_
        } else {
          # VALIDATE: no citizen_country_patterns entry matched this dataset's
          # prefix - Citizen never gets created for these rows at all (not
          # even as NA), which is exactly how the dead "EN" branch behaved.
          warning(
            sprintf(
              "[03_merge.R get_citizen_pattern] No citizen pattern matched '%s' - Citizen will not be created for this dataset.",
              df_name
            ),
            call. = FALSE
          )
        }
      }
    } else {
      # Second-stage: citizen indicator → normalize to 0/1
      # Decode label text (handles multilingual labels) then match against "yes" pattern
      # 1 = citizen of the country, 0 = not a citizen
      label_strings <- as.character(as_factor(nat_col))
      citizen_vals <- as.integer(
        grepl(citizen_yes_pattern, trimws(label_strings), ignore.case = TRUE)
      )
      # Propagate R NAs (true missing responses)
      citizen_vals[is.na(label_strings)] <- NA_integer_
      df[["Citizen"]]     <- citizen_vals
      df[["Nationality"]] <- NULL
    }
  }

  # --- Origin ---
  if ("Origin" %in% names(df)) {
    origin_col <- df[["Origin"]]
    if (is.labelled(origin_col)) {
      df[["Origin"]] <- as.character(as_factor(origin_col))
    } else {
      df[["Origin"]] <- as.character(origin_col)
    }
    # Row-level NAs: variable present but participant did not answer → true missing
    df[["Origin"]][is.na(df[["Origin"]])] <- "999"
  }

  # Stage 1 auto datasets contain only local participants → Citizen = 1 unconditionally.
  # Stage 2 auto datasets derive Citizen from their yes/no Nationality column (handled above).
  if (any(sapply(FIRST_STAGE_AUTO, function(p) grepl(p, df_name, fixed = TRUE)))) {
    df[["Citizen"]] <- 1L
  }

  dfs[[df_name]] <- df
}

# VALIDATE: flag any dataset where Citizen ended up NA for every single row.
# This is the signature a silently-unmatched routing branch would leave behind
# (e.g. get_citizen_pattern() returning NULL for every row, or
# is_country_nationality() misclassifying the dataset's stage) - exactly what
# happened when the "EN" citizen-pattern branch went dead after EN_277273.sav/
# EN_999625.sav stopped being generated.
for (df_name in names(dfs)) {
  citizen_col <- dfs[[df_name]][["Citizen"]]
  if (!is.null(citizen_col) && nrow(dfs[[df_name]]) > 0 && all(is.na(citizen_col))) {
    warning(
      sprintf(
        "[03_merge.R Citizen check] Dataset '%s' has Citizen = NA for every row - likely an unmatched citizen-pattern or stage-routing branch.",
        df_name
      ),
      call. = FALSE
    )
  }
}

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Extract LPSgoal* columns into a separate, id-linked file ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# LPSgoal#_content (free-text goal description) / LPSgoal#_age (target age)
# are open-ended per-goal items, not part of relevant_cols below, so they'd
# otherwise be silently dropped by select(any_of(relevant_cols)). They're kept
# in their own file instead, joinable back to merged_dataset via id. This
# extraction happens before the missing-value-labeling step further down, so
# unanswered items are left as plain NA rather than coded 999/990.
extract_lps_goals <- function(dfs, pattern = "^LPSgoal\\d+_(content|age)$") {
  per_dataset <- lapply(names(dfs), function(df_name) {
    df <- dfs[[df_name]]
    goal_cols <- grep(pattern, names(df), value = TRUE)
    if (length(goal_cols) == 0) return(NULL)
    df %>%
      select(id, source_dataset, all_of(goal_cols)) %>%
      mutate(
        id = as.character(id),
        across(matches("_content$"), as.character),
        across(matches("_age$"), ~ suppressWarnings(as.numeric(as.character(.x))))
      )
  })
  bind_rows(per_dataset)
}

lps_goals_df <- extract_lps_goals(dfs)

# Occupation_other is a character free-text field ("please specify") in most
# datasets, but a plain 0/1 numeric flag in a few (IT_AUTO, RU_AUTO_1/2,
# ZA_AUTO) - normalize every dataset's version to a 0/1 numeric flag (1 =
# wrote something) before the general type-standardization step below would
# otherwise convert character text to NA via as.numeric(), silently losing
# the "selected other" signal entirely. The free-text content itself isn't
# retained (out of scope, similar to how Gender_other's own free text isn't
# translated - see config/translations.R).
dfs <- lapply(dfs, function(df) {
  if ("Occupation_other" %in% names(df) && is.character(df$Occupation_other)) {
    df$Occupation_other <- as.numeric(!is.na(df$Occupation_other) & df$Occupation_other != "")
  }
  df
})

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Race_other / Religion_other: free text -> 0/1 flag; Race_brown ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# The PI wants these "other (please specify)" answers as 0/1 flags, like the
# rest of each multiple-answer question. Unlike Occupation_other above, a
# blank answer only becomes 0 when the participant answered the question at
# all (ticked at least one box): someone who skipped the whole question stays
# missing (999), and a dataset whose export has the free-text column but none
# of the checkboxes (the question wasn't asked - e.g. IL_AR_999625,
# RU_999625) drops the column, so it is padded 990 ("not collected"). Columns
# that are already numeric flags (RU_AUTO_1, ZA_AUTO) are left alone. The
# free text itself stays available in the cleaned files.
normalize_other_flag <- function(df, other_col, flag_cols) {
  if (!other_col %in% names(df) || !is.character(unclass(df[[other_col]]))) return(df)
  present_flags <- intersect(setdiff(flag_cols, other_col), names(df))
  if (length(present_flags) == 0) {
    df[[other_col]] <- NULL
    return(df)
  }
  text <- as.character(unclass(df[[other_col]]))
  wrote <- !is.na(text) & trimws(text) != ""
  ticked_any <- rowSums(do.call(cbind, lapply(df[present_flags], function(f) !is.na(unclass(f)) & unclass(f) == 1))) > 0
  answered_any <- rowSums(do.call(cbind, lapply(df[present_flags], function(f) !is.na(unclass(f))))) > 0
  df[[other_col]] <- ifelse(wrote, 1, ifelse(answered_any | ticked_any, 0, NA_real_))
  df
}

# Brazil: many participants ticked "other" and wrote "pardo"/"parda" (brown),
# so the PI's team added a Race_brown option after the fact. Derived from the
# Race_other text for the Brazilian datasets (BR_PILOT, BRPT_277273); those
# answers are then no longer counted as "other". Must run before
# normalize_other_flag() turns Race_other into a flag. Other datasets get no
# Race_brown column (padded 990).
RACE_BROWN_PATTERN <- "pard"
derive_race_brown <- function(df, df_name) {
  if (!startsWith(df_name, "BR") || !"Race_other" %in% names(df) || !is.character(unclass(df$Race_other))) {
    return(df)
  }
  flags <- intersect(setdiff(RACE_FLAGS, c("Race_other", "Race_brown")), names(df))
  text <- as.character(unclass(df$Race_other))
  wrote <- !is.na(text) & trimws(text) != ""
  answered_any <- wrote | rowSums(do.call(cbind, lapply(df[flags], function(f) !is.na(unclass(f))))) > 0
  pardo <- grepl(RACE_BROWN_PATTERN, text, ignore.case = TRUE)
  df$Race_brown <- ifelse(pardo, 1, ifelse(answered_any, 0, NA_real_))
  df$Race_other[pardo] <- ""
  df
}

# Two checkbox options in the first-stage LimeSurvey exports
# (Religion_christianother, Adults_brother) are stored as text "Y"/"" instead
# of the 0/1 every other option of the same question uses - plain numeric
# conversion would turn every "Y" into NA. "Y" -> 1; blank -> 0 when the
# participant answered the question (some other option of it is non-missing),
# else NA. Numeric columns are left alone.
normalize_yes_flag <- function(df, col, family_cols) {
  if (!col %in% names(df) || !is.character(unclass(df[[col]]))) return(df)
  text <- toupper(trimws(as.character(unclass(df[[col]]))))
  others <- intersect(setdiff(family_cols, col), names(df))
  others <- others[vapply(df[others], function(x) is.numeric(unclass(x)), logical(1))]
  answered_any <- if (length(others) > 0) {
    rowSums(do.call(cbind, lapply(df[others], function(f) !is.na(unclass(f))))) > 0
  } else {
    rep(FALSE, nrow(df))
  }
  df[[col]] <- ifelse(!is.na(text) & text == "Y", 1, ifelse(answered_any, 0, NA_real_))
  df
}

CHECKBOX_FAMILIES <- list(RACE_FLAGS, RELIGION_FLAGS, ADULTS_FLAGS, OCCUPATION_FLAGS,
                          paste0("LPSdomains1_", LPS_DOMAINS), paste0("LPSdomains2_", LPS_DOMAINS))

for (df_name in names(dfs)) {
  for (family in CHECKBOX_FAMILIES) {
    for (col in setdiff(family, grep("_other$", family, value = TRUE))) {
      dfs[[df_name]] <- normalize_yes_flag(dfs[[df_name]], col, family)
    }
  }
  dfs[[df_name]] <- dfs[[df_name]] %>%
    derive_race_brown(df_name) %>%
    normalize_other_flag("Race_other", RACE_FLAGS) %>%
    normalize_other_flag("Religion_other", RELIGION_FLAGS)
}

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Per-dataset derivations ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# (src/utils/derive_functions.R; rules and assumptions in
# docs/relevant_variables_decisions.md)
#   - scales that are completely empty in a dataset -> not collected (990)
#   - *Time totals = years + months / 12
#   - the PI team's own Gender_final / LGBT, joined from their external files
#   - LGBT, from sexual orientation + gender identity where they gave none
pi_team_data <- lapply(
  setNames(nm = unique(vapply(PI_TEAM_FILES, `[[`, character(1), "file"))),
  function(f) read_sav(file.path(DIR_EXTERNAL, f), col_select = c(id, Gender_final, LGBT))
)
for (df_name in names(dfs)) {
  dfs[[df_name]] <- dfs[[df_name]] %>%
    drop_empty_scale_blocks(SCALE_PATTERNS) %>%
    compute_time_totals() %>%
    join_pi_team_variables(sub("_clean$", "", df_name), pi_team_data) %>%
    derive_lgbt()
}

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Drop dataset-restricted columns elsewhere ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Some questions exist in other datasets' exports only as empty or all-zero
# LimeSurvey leftovers (e.g. Condition in IT/SI/US, Industry_SQ* in
# BRPT/IT/SI). Registry entries with `only_in` (config/variables.R) are
# dropped from every other dataset here, so they're padded 990 ("not
# collected") rather than coded 999 or 0.
drop_out_of_scope_columns <- function(dfs, only_in) {
  for (df_name in names(dfs)) {
    dataset <- sub("_clean$", "", df_name)
    drop <- names(only_in)[vapply(only_in, function(keep) !dataset %in% keep, logical(1))]
    dfs[[df_name]] <- dfs[[df_name]] %>% select(-any_of(drop))
  }
  dfs
}

variable_only_in <- registry_only_in()
assert_datasets_exist(
  unique(unlist(variable_only_in)),
  sub("_clean$", "", names(dfs)),
  context = "config/variables.R only_in",
  fixed = TRUE
)
dfs <- drop_out_of_scope_columns(dfs, variable_only_in)

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Define relevant variables ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Non-scale variables come from the registry in config/variables.R.
# Character columns (→ character): "categorical" (closed, labelled sets,
# rendered via their labels) and "text" (free text, kept verbatim).
categorical_cols <- registry_columns(c("categorical", "text"))
text_cols <- registry_columns("text")

# Define which columns should be treated as numeric (→ numeric)
# Scale items come from SCALE_PATTERNS (config/scales.R) - the same registry
# 02_clean.R's QC filters use - rather than a single hand-written FTOS/LPS-only
# regex. Before this fix, that regex meant every non-FTOS/LPS scale
# (CAAS, MLQ, AS, IPIP, GRIT, DASS, IT, DMF, Psy_DGI/Psy_LOT, HS, ES, ESW_PS,
# CAAS_S, Psy_CIPIP, ...) was silently dropped from the merged dataset by the
# select(any_of(relevant_cols)) step below, despite having been specifically
# QC-checked in 02_clean.R (or, for CAAS_S/Psy_CIPIP, despite being legitimate
# scale data never referenced by any filter at all).
all_cols <- unique(unlist(lapply(dfs, names)))
scale_item_cols <- unique(unlist(lapply(SCALE_PATTERNS, function(p) grep(p, all_cols, value = TRUE))))
numerical_cols <- c(scale_item_cols, registry_columns(c("numeric", "binary")))

# Combine all relevant columns into one vector for processing
relevant_cols <- c(categorical_cols, numerical_cols)

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Remove unwanted columns ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Remove any columns that are not in the relevant_cols list
dfs <- lapply(dfs, function(df) {
  df %>% select(any_of(relevant_cols))
})

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Column Type Standardization ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PROBLEM: When merging datasets, bind_rows() fails if same column has
#          different types in different datasets
#
# EXAMPLE: Nationality stored as numeric (35) in one dataset, 
#          character ("China") in another → merge error
#
# SOLUTION: Scan all datasets, identify columns with mixed types,
#           standardize to single type before merging
#
# STRATEGY:
#   - Categorical columns (id, Nationality, Origin, etc.) → character
#   - Numeric columns (scale items, demographics) → numeric
#
# WHY: Preserves meaning while allowing merge
#      - Categorical: Labels preserved (e.g., "China" better than 35)
#      - Numeric: Allows calculation (e.g., age, scale scores)
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

# Scan each column and standardize types if mixed
for (col_name in relevant_cols) {
  # Step 1: Identify what type this column has in each dataset
  col_types <- sapply(dfs, function(df) {
    if (col_name %in% names(df)) {
      # Check underlying type (strip labelled wrapper if present)
      if (is.labelled(df[[col_name]])) {
        class(as.vector(df[[col_name]]))[1]   # "numeric", "character", etc.
      } else {
        class(df[[col_name]])[1]
      }
    } else {
      NA_character_                            # Column not in this dataset
    }
  })
  
  # Remove NAs (datasets without this column)
  col_types <- col_types[!is.na(col_types)]
  
  # Step 2: If column has multiple types, standardize them
  if (length(unique(col_types)) > 1) {
    # Decide target type based on whether column is categorical
    target_type <- if (col_name %in% categorical_cols) "character" else "numeric"
    
    # Log the standardization
    message(sprintf("Standardizing column '%s' to %s (found types: %s)", 
                    col_name, target_type, paste(unique(col_types), collapse=", ")))
    
    # Step 3: Convert each dataset's version of this column to target type
    for (df_name in names(dfs)) {
      if (col_name %in% names(dfs[[df_name]])) {
        
        if (target_type == "character") {
          # CATEGORICAL → CHARACTER
          # Preserve label meanings: convert to factor first, then character
          # E.g., Nationality code 35 → "China" (via factor labels).
          # Free-text columns keep their raw values instead.
          if (col_name %in% text_cols) {
            dfs[[df_name]][[col_name]] <- as.character(zap_labels(dfs[[df_name]][[col_name]]))
          } else if (is.labelled(dfs[[df_name]][[col_name]])) {
            dfs[[df_name]][[col_name]] <- as.character(as_factor(dfs[[df_name]][[col_name]]))
          } else {
            dfs[[df_name]][[col_name]] <- as.character(dfs[[df_name]][[col_name]])
          }
          
        } else {
          # NUMERIC → NUMERIC
          # Strip labels and convert to numeric
          # E.g., labelled(c(1,2,3), labels=c("Low"=1, "High"=3)) → c(1,2,3)
          # Suppress "NAs introduced by coercion" warnings (expected for non-numeric text)
          dfs[[df_name]][[col_name]] <- suppressWarnings(
            as.numeric(as.character(zap_labels(dfs[[df_name]][[col_name]])))
          )
        }
      }
    }
  }
}

# The loop above only converts columns whose type differs ACROSS datasets. A
# numeric column stored as character in every dataset that has it (e.g. the
# Ep_X*_Y* grid, exported as single-digit strings) would otherwise stay
# character and skip the numeric missing-value coding below - so force it.
for (col_name in numerical_cols) {
  for (df_name in names(dfs)) {
    x <- dfs[[df_name]][[col_name]]
    if (!is.null(x) && !is.numeric(unclass(x))) {
      dfs[[df_name]][[col_name]] <- suppressWarnings(as.numeric(as.character(zap_labels(x))))
    }
  }
}

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Label missing values ----
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PROBLEM: Datasets may have various missing value representations:
#          - R NAs
#          - -99, -999 (old SPSS convention)
#          - 999, 990 and 991 (our convention)
#          But not all are properly labeled for SPSS export
#
# SOLUTION: Apply SPSS labelled_spss() to mark missing value codes:
#           990 = "By design"
#           991 = "Technical error"
#           999 = "R NA (true missing data)"
#
# WHY: SPSS recognizes these as user-missing values, handles them correctly
#      in analyses (exclusion from calculations, listwise/pairwise deletion)
#
# MECHANISM:
#   1. Replace R NAs with 999
#   2. In the Dutch dataset, the item 6 of LPS needs to be set as 991 (missing due to technical error) up to participant 97.
#   3. Apply labelled_spss with all reason_codes
#   4. Mark codes 990-999 as SPSS user-missing values
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

for (df_name in names(dfs)) {
  df <- dfs[[df_name]]

  # Apply labelled_spss to all numeric columns
  df_labeled <- df %>%
    mutate(
      across(
        .cols = where(~ is.numeric(.x) || is.integer(.x)),  # Only numeric/integer columns
        .fns = ~ {
          # Step 1: Temporarily replace R NAs with 999 (nonresponse)
          # This ensures true R NAs get labeled (not left as unlabeled missing)
          column_data <- .x
          old_labels <- tryCatch(val_labels(column_data), error = function(e) NULL)
          column_data[is.na(column_data)] <- 999

          # Step 2: Technical error
          # 2. In the Dutch dataset, the item 6 of LPS needs to be set as 991
          # (missing due to technical error) up to participant 97.
          if (startsWith(df_name, "NL") && cur_column() == "LPS_v2_6") {
            # Parse participant IDs separated by _ (e.g., "NL_AUTO_123" → 123)
            ids <- dfs[[df_name]]$id
            participant_ids <- as.numeric(sub(".*_(\\d+)$", "\\1", ids))
            # Set 991 for participants with IDs up to 97
            column_data[participant_ids <= 97] <- 991
          }

          # Step 3: Create limited label set (only unique labels)
          # Start with the 3 missing value codes
          limited_labels <- c(
            "by_design" = 990,
            "technical_error" = 991,
            "missing" = 999
          )
          
          # Add existing labels for non-missing values (avoid duplicates)
          if (!is.null(old_labels)) {
            # Remove any old labels with values in the 990-999 range
            non_missing_labels <- old_labels[!(old_labels %in% 990:999)]
            # Remove any labels that have duplicate values
            limited_labels <- c(non_missing_labels, limited_labels)
            # Keep only unique values (first occurrence)
            limited_labels <- limited_labels[!duplicated(limited_labels)]
            # Also ensure unique names
            limited_labels <- limited_labels[!duplicated(names(limited_labels))]
          }

          # Step 4: Apply SPSS labelled format with limited missing value codes
          # na_values = only 3 codes (SPSS limit)
          # labels = value-to-label mapping
          labelled_spss(
            x = column_data,
            na_values = all_na_values,           # Only 990, 991, 999 (3 codes max)
            labels = limited_labels              # Labels for present values + missing codes
          )
        }
      )
    )

  # Save labeled dataset back to list
  dfs[[df_name]] <- df_labeled
}



# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PRE-MERGE LABEL NORMALISATION ----
# Prevent bind_rows() warnings caused by conflicting value labels:
#
#   1. Numeric scale items (FTOS_v2, LPS_v2): strip language-specific scale-point
#      labels (e.g. "disagree"=1 vs "en désaccord"=1), keeping only the
#      990/991/999 missing-value labels that are already uniform.
#
#   2. Categorical columns (Gender_v2, etc.): unconditionally convert to character
#      so bind_rows() never sees conflicting labelled-integer vectors.  The type-
#      standardisation loop above only fires on type conflicts, not label conflicts,
#      so labelled-integer columns with different language labels slip through.
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
missing_only_labels <- c("by_design" = 990, "technical_error" = 991, "missing" = 999)

# Converts a labelled categorical column to plain character, rendering
# missing-value codes (990/991/999) as their numeric string ("990"/"991"/
# "999") rather than as_factor()'s English label text ("by_design"/
# "technical_error"/"missing") - so categorical columns display missing
# codes the same way numeric columns do (and the same way char_demo_cols'
# post-merge padding already does).
labelled_categorical_to_character <- function(col_data, na_values = all_na_values) {
  char_vals <- as.character(as_factor(col_data))
  raw_vals <- unclass(col_data)
  is_missing_code <- !is.na(raw_vals) & raw_vals %in% na_values
  char_vals[is_missing_code] <- as.character(raw_vals[is_missing_code])
  char_vals
}

# Normalizes one categorical_cols column to character, coding genuine
# within-dataset non-response as "999". Labelled numeric columns go through
# labelled_categorical_to_character(); columns that were already character
# (e.g. Gender_other, an open-ended field that never goes through the
# labelled-numeric missing-value step above) have a blank response as a
# literal "" rather than an R NA or a 999 code, so it's replaced explicitly
# here instead.
normalize_categorical_column <- function(col_data) {
  if (is.labelled(col_data)) {
    return(labelled_categorical_to_character(col_data))
  }
  char_vals <- as.character(col_data)
  char_vals[is.na(char_vals) | char_vals == ""] <- "999"
  char_vals
}

# Normalizes one free-text ("text" in config/variables.R) column to
# character: any value labels are dropped so the raw answer is kept verbatim
# (e.g. Condition stays "Cond1" rather than its label "BCO"), and blank or
# whitespace-only answers become "999".
normalize_text_column <- function(col_data) {
  char_vals <- as.character(zap_labels(col_data))
  char_vals[is.na(char_vals) | trimws(char_vals) == ""] <- "999"
  char_vals
}

dfs <- lapply(dfs, function(df) {
  # 1. Strip scale-point labels from numeric scale columns
  for (col in intersect(numerical_cols, names(df))) {
    col_data <- df[[col]]
    if (is.labelled(col_data)) {
      na_vals <- attr(col_data, "na_values")
      df[[col]] <- labelled_spss(
        x          = unclass(col_data),
        na_values  = if (is.null(na_vals)) all_na_values else na_vals,
        labels     = missing_only_labels
      )
    }
  }
  # 2. Convert categorical columns to plain character, coding genuine
  # within-dataset non-response as "999" (see normalize_categorical_column()).
  for (col in intersect(categorical_cols, names(df))) {
    df[[col]] <- if (col %in% text_cols) normalize_text_column(df[[col]]) else normalize_categorical_column(df[[col]])
  }
  df
})

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# DEFINE FUNCTION: label_merge_NAs()
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PURPOSE: Label padding NAs created by bind_rows() merge
#
# PROBLEM: When merging datasets with bind_rows(), columns not present in
#          all datasets get filled with NAs (padding)
#
# EXAMPLE: Dataset A has GRIT scale, Dataset B doesn't
#          After merge: Dataset B rows have NA for all GRIT columns
#          These NAs mean "scale not included", not "participant didn't answer"
#
# SOLUTION: Replace padding NAs with code 990 ("Missing by design")
#
# CRITICAL CHALLENGE: Haven package overrides is.na() for labelled vectors
#                     is.na(999) returns TRUE even though 999 is a numeric value
#                     This would incorrectly replace 999 codes with 990
#
# FIX: Temporarily remove labelled class with unclass()
#      This restores normal R is.na() behavior
#      Only true R NAs get replaced with 990
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
label_merge_NAs <- function(df, code_to_assign = 990) {
  # Get label for the code we're assigning
  assign_label <- names(reason_codes)[reason_codes == code_to_assign]

  df_labeled <- df %>%
    mutate(
      across(
        # Apply to numeric/integer/labelled columns (not character)
        .cols = where(is.numeric) | where(is.integer) | where(is.labelled),
        .fns = ~ {
          column_data <- .x
          
          # Safety check: Skip if column is actually character
          if (is.character(column_data)) {
            return(column_data)
          }

          # CRITICAL FIX: Temporarily remove labelled class
          # Haven's is.na() method treats code 999 as NA (by design)
          # unclass() restores normal R behavior: is.na(999) = FALSE
          # This lets us distinguish:
          #   - True R NA (padding from bind_rows) → replace with 990
          #   - Numeric 999 (existing missing code) → leave alone
          unclassed_data <- unclass(column_data)
          
          # Another safety check: ensure unclassed_data is numeric
          if (!is.numeric(unclassed_data)) {
            return(column_data)
          }

          # Replace ONLY true R NAs with code 990
          # if_else preserves numeric type (no coercion)
          column_data_replaced <- if_else(
            is.na(unclassed_data),               # TRUE only for R NA (not 999)
            as.numeric(code_to_assign),          # Replace with 990
            unclassed_data                       # Keep existing values (including 999)
          )

          # Get existing labels (only keep unique, non-missing value labels)
          old_labels <- tryCatch(val_labels(column_data), error = function(e) NULL)
          limited_labels <- c(
            "by_design" = 990,
            "technical_error" = 991,
            "missing" = 999
          )
          
          if (!is.null(old_labels)) {
            # Remove old labels with values in 990-999 range
            non_missing_labels <- old_labels[!(old_labels %in% 990:999)]
            limited_labels <- c(non_missing_labels, limited_labels)
            # Remove duplicates by value
            limited_labels <- limited_labels[!duplicated(limited_labels)]
            # Remove duplicates by name
            limited_labels <- limited_labels[!duplicated(names(limited_labels))]
          }

          # Re-apply labelled_spss class with all metadata
          # This maintains SPSS compatibility
          labelled_spss(
            x = column_data_replaced,
            na_values = all_na_values,           # Only 990, 991, 999 (3 codes max)
            labels = limited_labels              # Apply limited label set
          )
        }
      )
    )

  return(df_labeled)
}

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# MERGE ALL DATASETS AND LABEL PADDING NAs
# Final step: Combine all datasets and handle merge-created NAs
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
merged_df <- label_merge_NAs(bind_rows(dfs))

# Derive source_country (e.g. "CN", "BRPT", "IL") from source_dataset (e.g.
# "CN_277273_clean", "BRPT_277273_clean", "IL_AR_999625_clean") by taking the
# token before the first underscore - the same convention write_processed()
# already uses to group split-stage files into DIR_SPLIT/<country>/
# subdirectories, so this always agrees with which folder a dataset's raw
# split file lives in. Language-suffixed datasets (IL_AR, IN_HI, IN_EN)
# collapse to the bare country code (IL, IN), and BR_PILOT collapses to "BR"
# (its country) rather than "BR_PILOT"; BRPT is not split further, since it
# is a single fused code for a pooled Brazil+Portugal sample, not a
# country_language compound - see the "Dataset naming conventions" section
# of CLAUDE.md.
derive_source_country <- function(source_dataset) {
  str_extract(source_dataset, "^[^_]+")
}
merged_df$source_country <- derive_source_country(merged_df$source_dataset)
lps_goals_df$source_country <- derive_source_country(lps_goals_df$source_dataset)
lps_goals_df <- lps_goals_df %>% relocate(source_country, .after = source_dataset)

# Replace padding NAs in character demographic columns with "990" (missing by design).
# Numeric padding NAs are already handled inside label_merge_NAs(); character columns
# need separate treatment because SPSS user-missing codes only apply to numeric variables.
# At this point any remaining NA in these columns must be a padding NA (the column did
# not exist in that source dataset) because within-dataset NAs were already marked "999"
# (labeled "missing") before the categorical-to-character conversion above, for every
# column in categorical_cols. Derived from categorical_cols (minus id/source_dataset,
# which are never NA) rather than hand-listed, so a newly added categorical column can't
# silently miss this padding step the way ImmigrationCountry once did.
char_demo_cols <- setdiff(categorical_cols, c("id", "source_dataset"))
for (col in char_demo_cols) {
  if (col %in% names(merged_df)) {
    merged_df[[col]][is.na(merged_df[[col]])] <- "990"
  }
}

# Translate Sex/Gender_*/Nationality/Origin/ImmigrationCountry to English for
# cross-dataset consistency (see config/translations.R), keeping the
# original-language value in a parallel "<column>_original" column.
# Gender_other is intentionally excluded - it's open-ended free text
# (self-described gender identity), not a bounded set of labels, so it isn't
# translated.
gender_cols <- intersect(c("Sex", "Gender_v1", "Gender_v2"), names(merged_df))
country_cols <- intersect(c("Nationality", "Origin", "ImmigrationCountry"), names(merged_df))
for (col in gender_cols) {
  merged_df[[paste0(col, "_original")]] <- merged_df[[col]]
  merged_df[[col]] <- translate_categorical(merged_df[[col]], GENDER_TRANSLATIONS)
}
for (col in country_cols) {
  merged_df[[paste0(col, "_original")]] <- merged_df[[col]]
  merged_df[[col]] <- translate_categorical(merged_df[[col]], COUNTRY_TRANSLATIONS)
}

# Derived variables built on the merged, translated data (see
# src/utils/derive_functions.R and docs/relevant_variables_decisions.md).
merged_df$Gender <- derive_gender(merged_df)
merged_df$National <- derive_national(merged_df, first_stage_datasets = c(DATASETS$pilot, DATASETS$first_stage))
merged_df$Education_general <- derive_education_general(merged_df)
merged_df$Industry <- collapse_checkboxes(merged_df, INDUSTRY_FLAGS)
merged_df$Position <- collapse_checkboxes(merged_df, POSITION_FLAGS)

# Numeric/binary registry columns with English labels (Education*, COVID*,
# the 0/1 checkbox flags, ...; see config/variables.R): re-attach the
# canonical English label set to their already-numeric codes
# (relabel_numeric(), see config/translations.R), plus the missing-value
# labels. Unlike Sex/Gender/Nationality above, these don't need value
# remapping since the codes are already aligned across datasets; pre-merge
# label normalization stripped their per-dataset (per-language) labels down
# to just the missing-value codes to avoid bind_rows() warnings.
variable_labels <- registry_labels()
for (col in intersect(names(variable_labels), names(merged_df))) {
  merged_df[[col]] <- relabel_numeric(merged_df[[col]], c(variable_labels[[col]], missing_only_labels))
}

# Occupation_SK: translate Slovak occupation categories to English, same
# original-language-preserving pattern as gender_cols/country_cols above.
if ("Occupation_SK" %in% names(merged_df)) {
  merged_df[["Occupation_SK_original"]] <- merged_df[["Occupation_SK"]]
  merged_df[["Occupation_SK"]] <- translate_categorical(merged_df[["Occupation_SK"]], OCCUPATION_SK_TRANSLATIONS)
}

# Rearrange columns: id, info and demographics first (in config/variables.R
# registry order, each translated column followed by its "_original"), then
# scales
registry_order <- names(MERGE_VARIABLES)
first_cols <- c(
  "id", "source_dataset", "source_country",
  as.vector(rbind(registry_order, paste0(registry_order, "_original")))
)
first_cols <- unique(first_cols[first_cols %in% names(merged_df)])
scale_cols <- setdiff(names(merged_df), first_cols)
merged_df <- merged_df %>% select(all_of(first_cols), all_of(scale_cols))

# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# SAVE COMBINED DATASET
# Write the combined dataset to SPSS (.sav file), CSV and EXCEL formats under merged directory
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
output_file_name <- file.path(DIR_MERGED, "merged_dataset")
write_sav(merged_df, paste0(output_file_name, ".sav"))
write_csv(merged_df, paste0(output_file_name, ".csv"))
write_xlsx(merged_df, paste0(output_file_name, ".xlsx"))

# Write the LPSgoal* file separately, linked to merged_dataset via id
lps_goals_file_name <- file.path(DIR_MERGED, "lps_goals")
write_sav(lps_goals_df, paste0(lps_goals_file_name, ".sav"))
write_csv(lps_goals_df, paste0(lps_goals_file_name, ".csv"))
write_xlsx(lps_goals_df, paste0(lps_goals_file_name, ".xlsx"))