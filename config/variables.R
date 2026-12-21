# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# variables.R - Registry of the non-scale variables kept in the merged dataset
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PURPOSE: Single source of truth for "which identifier / demographic /
#          design variables survive 03_merge.R's column selection, and how
#          each one is typed and labelled". Scale items are NOT listed here -
#          they come from SCALE_PATTERNS in config/scales.R.
#
# The target list is the PI's "Relevant Variables" document (see the
# reference memory / project notes). Variables from that document that need
# a derivation rule or PI input first (final Gender, National, harmonised
# Education, single Industry/Position variables, Gender_final/LGBT/*_real)
# are intentionally not here yet.
#
# Each entry is .var(type, labels, only_in):
#   type    - "categorical": a closed set of labelled codes, merged as
#                 character via its value labels (e.g. Sex = "Mulher") and
#                 translated to English post-merge where a lookup exists
#             "text": open-ended free text, merged as character verbatim
#                 (value labels, if any, are dropped - e.g. Condition keeps
#                 its raw "Cond1"/"Cond2" codes); never translated
#             "numeric": a number or a numeric code, merged as numeric
#             "binary": a 0/1 checkbox flag, merged as numeric
#   labels  - optional English value labels re-attached post-merge to a
#             numeric/binary column (per-language labels are stripped
#             pre-merge to avoid bind_rows() label conflicts). Missing-value
#             labels 990/991/999 are always added on top.
#   only_in - optional character vector of dataset names (as in DIR_CLEAN,
#             without the "_clean" suffix). The column is dropped from every
#             other dataset before merging, so it is padded 990 ("not
#             collected") there - for questions that are present in a
#             dataset's export only as empty/all-zero LimeSurvey leftovers.
#
# DEPENDS ON: config/translations.R (EDUCATION_LABELS etc.) - sourced below
#             if not already loaded.
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

if (!exists("EDUCATION_LABELS")) source(here::here("config", "translations.R"))

VARIABLE_TYPES <- c("categorical", "text", "numeric", "binary")

.var <- function(type, labels = NULL, only_in = NULL) {
  if (!type %in% VARIABLE_TYPES) {
    stop(sprintf("variables.R: unknown variable type '%s'", type), call. = FALSE)
  }
  list(type = type, labels = labels, only_in = only_in)
}

# Same spec for several columns at once.
.vars <- function(cols, type, labels = NULL, only_in = NULL) {
  setNames(rep(list(.var(type, labels, only_in)), length(cols)), cols)
}

# ── English value-label sets ────────────────────────────────────────────────────
# Translated from the Portuguese labels every first-stage LimeSurvey export
# stores (the survey's base language), verified identical across datasets.

BINARY_LABELS <- c("Not selected" = 0, "Selected" = 1)

NO_YES_LABELS <- c("No" = 1, "Yes" = 2, "Prefer not to answer" = 666)

# "Do you currently live in the country where you grew up?"
IMMIGRATION_LABELS <- c("Yes" = 1, "No" = 2)

SEX_ORIENTATION_LABELS <- c(
  "Heterosexual" = 1, "Homosexual (gay)" = 2, "Bisexual" = 3,
  "Prefer not to answer" = 666, "Other" = 666666
)

RELATIONSHIP_LABELS <- c(
  "Single" = 1, "In a romantic relationship" = 2,
  "In a stable union / living together" = 3, "Married" = 4,
  "Separated / divorced" = 5, "Widowed" = 6
)

# Pilot-only summary of ChildrenAgeYounger/ChildrenAgeOnly.
CHILDREN_AGE_UNDER_LABELS <- c("No underage children" = 1, "Has underage children" = 2)

EDUCATION_ADULT_LABELS <- c(EDUCATION_LABELS, "Don't know / not sure" = 666)

RELIGION_IMPORTANCE_LABELS <- c(
  "Not at all important" = 1, "Slightly important" = 2,
  "Moderately important" = 3, "Very important" = 4, "Extremely important" = 5
)

COVID1_LABELS <- c(
  "Not concerned at all" = 1, "Slightly concerned" = 2,
  "Moderately concerned" = 3, "Very concerned" = 4, "Extremely concerned" = 5
)

COVID2_LABELS <- c(
  "Not at all" = 1, "Slightly" = 2, "Moderately" = 3, "Very" = 4, "Extremely" = 5
)

LPS_INTEGRATION_LABELS <- c(
  "Answered viewing my listed goals as a whole" = 1,
  "Could not see my goals as a whole; answered thinking of the most important ones" = 2
)

# India: labelled in IN_EN_824323; IN_HI_999625 uses the same codes with empty labels.
CASTE_LABELS <- c("General category" = 1, "SC/ST and other minorities" = 2, "OBC" = 3)

# South Africa: perceived financial security.
FINANCE_ZA_LABELS <- c(
  "No financial problems / more income than needed" = 1,
  "Some financial problems from time to time / just enough" = 2,
  "Serious financial problems / not enough to make ends meet" = 3
)

# South Africa's single-choice race question (kept alongside the Race_*
# flags it is mapped onto in 01_split.R).
RACE_ZA_LABELS <- c(
  "African Black" = 1, "Coloured" = 2, "Indian" = 3, "White" = 4,
  "Other" = 5, "Prefer not to answer" = 6
)

# ── Column families ─────────────────────────────────────────────────────────────

OCCUPATION_FLAGS <- paste0("Occupation_", c("student", "grantholder", "worker", "jobless", "retired", "other"))

# Race_other is free text in the raw exports; 03_merge.R turns it into a 0/1
# flag (normalize_other_flag()). Race_brown is derived for the Brazilian
# datasets from "pardo" answers in Race_other (derive_race_brown());
# Race_coloured exists only in ZA_AUTO (mapped in 01_split.R).
RACE_FLAGS <- paste0("Race_", c(
  "asian", "caucasian", "latino", "indian", "american", "black", "pacific",
  "midleeastern", "brown", "coloured", "noanswer", "other"
))

RELIGION_FLAGS <- paste0("Religion_", c(
  "agnostic", "atheist", "buddhist", "confucian", "catholic", "protestant",
  "kardecist", "lutheran", "anglican", "adventist", "jehovah", "mormon",
  "christianother", "hindu", "islamic", "jewish", "afrobrazilian", "taoism",
  "shinto", "noanswer", "other"
))

ADULTS_FLAGS <- paste0("Adults_", c(
  "mom", "dad", "stepmom", "stepdad", "grandma", "grandpa",
  "aunt", "uncle", "sister", "brother"
))

LPS_DOMAINS <- c(
  "education", "work", "goods", "love", "parenting", "family", "friends",
  "community", "religion", "health", "personality", "appearance", "fame", "leisure"
)

# Industry_SQ001-014 / Position_SQ001-005 are real only in CN_277273; the
# other first-stage exports carry them (and Position_SQ006-016) as all-zero
# leftovers. Kept raw for now - collapsing each into a single variable needs
# the category names from the PI.
INDUSTRY_FLAGS <- sprintf("Industry_SQ%03d", 1:14)
POSITION_FLAGS <- sprintf("Position_SQ%03d", 1:5)

# ── The registry (order = column order in the merged dataset) ────────────────────

MERGE_VARIABLES <- c(
  # Identifiers
  .vars(c("id", "source_dataset"), "categorical"),

  # Study design (which additional measures a participant was routed to)
  .vars("Condition", "text", only_in = c("BRPT_277273", "CN_277273")),
  .vars("ConditionCH", "text", only_in = "CN_277273"),

  # Nationality / citizenship / migration
  .vars("Nationality", "categorical"),
  .vars("Citizen", "numeric"),
  .vars("Origin", "categorical"),
  .vars("ImmigrationCountry", "categorical"),
  .vars("Immigration", "numeric", labels = IMMIGRATION_LABELS),
  .vars(c("ImmigrationTime_years", "ImmigrationTime_months", "ImmigrationTime"), "numeric"),

  # Sex / gender / age
  .vars(c("Sex", "Gender_v1", "Gender_v2"), "categorical"),
  .vars("Gender_other", "text"),
  .vars("Age", "numeric"),

  # Education
  .vars("Education", "numeric", labels = EDUCATION_LABELS),
  .vars("Education_NL", "numeric", labels = EDUCATION_NL_LABELS),
  .vars("Education_SK", "numeric", labels = EDUCATION_SK_LABELS),
  .vars("Education_RS", "text"),

  # Occupation
  .vars(OCCUPATION_FLAGS, "binary", labels = BINARY_LABELS),
  .vars("Occupation_SK", "categorical"),

  # Race / ethnicity
  .vars(RACE_FLAGS, "binary", labels = BINARY_LABELS),
  .vars("Race_ZA", "numeric", labels = RACE_ZA_LABELS),

  # Impact of COVID / of the war (Russia)
  .vars("COVID1", "numeric", labels = COVID1_LABELS),
  .vars("COVID2", "numeric", labels = COVID2_LABELS),
  .vars(c("War1", "War2"), "numeric"),

  # Country-specific sociodemographics
  .vars("Caste", "numeric", labels = CASTE_LABELS),
  .vars("Marital", "numeric"),
  .vars("finance", "numeric", labels = FINANCE_ZA_LABELS),
  .vars(INDUSTRY_FLAGS, "binary", labels = BINARY_LABELS, only_in = "CN_277273"),
  .vars(POSITION_FLAGS, "binary", labels = BINARY_LABELS, only_in = "CN_277273"),

  # First-stage (and pilot) sociodemographics
  .vars("SexOrientation", "numeric", labels = SEX_ORIENTATION_LABELS),
  .vars("SexOrientation_other", "text"),
  .vars(RELIGION_FLAGS, "binary", labels = BINARY_LABELS),
  .vars("ReligionChristOther", "text"),
  .vars("ReligionImportance", "numeric", labels = RELIGION_IMPORTANCE_LABELS),
  .vars(c("Residence_city", "Residence_state"), "text"),
  .vars("Relationship", "numeric", labels = RELATIONSHIP_LABELS),
  .vars(c("RelationshipTime_years", "RelationshipTime_months", "RelationshipTime"), "numeric"),
  .vars("Children", "numeric", labels = NO_YES_LABELS),
  .vars(c("ChildrenQuantity", "ChildrenAgeOlder", "ChildrenAgeYounger", "ChildrenAgeOnly"), "numeric"),
  .vars("ChildrenAge_under", "numeric", labels = CHILDREN_AGE_UNDER_LABELS),
  .vars(ADULTS_FLAGS, "binary", labels = BINARY_LABELS),
  .vars("Adults_other", "text"),
  .vars(c("EducationAdult1", "EducationAdult2"), "numeric", labels = EDUCATION_ADULT_LABELS),
  .vars("FinancialDependency", "numeric", labels = NO_YES_LABELS),
  .vars(c("FamilyIncome", "FamilyIncomePeople"), "numeric"),
  .vars("HealthProblem", "numeric", labels = NO_YES_LABELS),
  .vars("HealthProblemWhich", "text"),
  .vars(c("HealthProblemTime_years", "HealthProblemTime_months", "HealthProblemTime"), "numeric"),
  .vars("PsychiatricDiagnosis", "numeric", labels = NO_YES_LABELS),
  .vars("PsyDiagnosisWhich", "text"),
  .vars(c("PsyDiagnosisNow", "PsyTreatment", "PsyTreatmentPast"), "numeric", labels = NO_YES_LABELS),
  .vars(c("PsyTreatmentTime_years", "PsyTreatmentTime_months", "PsyTreatmentTime",
          "PsyTreatmentPastTime_years", "PsyTreatmentPastTime_months", "PsyTreatmentPastTime"), "numeric"),

  # Life-project domains (first stage)
  .vars(paste0("LPSdomains1_", LPS_DOMAINS), "binary", labels = BINARY_LABELS),
  .vars("LPSdomains1_other", "text"),
  .vars("LPSintegration", "numeric", labels = LPS_INTEGRATION_LABELS),
  .vars(paste0("LPSdomains2_", LPS_DOMAINS), "binary", labels = BINARY_LABELS),
  .vars("LPSdomains2_other", "text")
)

# ── Accessors ───────────────────────────────────────────────────────────────────

# Column names of the given type(s), in registry order.
registry_columns <- function(types = VARIABLE_TYPES, registry = MERGE_VARIABLES) {
  names(registry)[vapply(registry, function(v) v$type %in% types, logical(1))]
}

# Named list: column -> English value labels, for columns that have them.
registry_labels <- function(registry = MERGE_VARIABLES) {
  has <- vapply(registry, function(v) !is.null(v$labels), logical(1))
  lapply(registry[has], `[[`, "labels")
}

# Named list: column -> datasets it is restricted to, for restricted columns.
registry_only_in <- function(registry = MERGE_VARIABLES) {
  has <- vapply(registry, function(v) !is.null(v$only_in), logical(1))
  lapply(registry[has], `[[`, "only_in")
}
