# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# derivations.R - Lookup tables for the derived variables built in 03_merge.R
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Used by src/utils/derive_functions.R. Every table here encodes an
# assumption documented in docs/relevant_variables_decisions.md - change the
# table, not the functions, if the PI decides differently.
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

# ── PI team's own derived variables (Gender_final, LGBT) ────────────────────────
# Their external files use plain numeric ids; ours are COUNTRY_SURVEY_n. The
# numeric suffix of our id plus `offset` gives their id (verified: 2430/2441
# BRPT, 55/57 US_216254, 527/528 US_868141 match; BR_PILOT ids already carry
# the 11100000 prefix).
PI_TEAM_FILES <- list(
  BR_PILOT    = list(file = "DataSet BR&PT.sav",            offset = 0),
  BRPT_277273 = list(file = "DataSet BR&PT.sav",            offset = 22200000),
  US_216254   = list(file = "DataSet US - Extra Check.sav", offset = 33300000),
  US_868141   = list(file = "DataSet US - Extra Check.sav", offset = 44400000)
)

# ── Final Gender ─────────────────────────────────────────────────────────────────
# Datasets where a Sex/Gender contradiction is NOT taken as a dubious answer:
# in CN_277273 the two questions' woman/man codes disagree for ~93% of
# participants (a translation coding swap in the Chinese survey versions,
# direction unconfirmed), so a contradiction says nothing about the person.
DUBIOUS_RULE_EXCLUDED <- c("CN_277273")

# ── Time totals: <prefix>_years + <prefix>_months / 12 ──────────────────────────
TIME_TOTAL_PREFIXES <- c(
  "ImmigrationTime", "RelationshipTime", "HealthProblemTime",
  "PsyTreatmentTime", "PsyTreatmentPastTime"
)

# ── National: data-collection country names per source_country ──────────────────
# Matched case-insensitively against the (English-translated, sometimes
# untranslated) free-text Origin answer.
COLLECTION_COUNTRY_PATTERNS <- c(
  BR   = "brazil|brasil",
  BRPT = "brazil|brasil|portugal",
  CN   = "china|hong kong|macau|macao|taiwan|\u4e2d\u56fd|\u9999\u6e2f|\u6fb3\u95e8|\u53f0\u6e7e",
  ES   = "spain|espa\u00f1a|espanha",
  ID   = "indonesia",
  IL   = "israel|\u05d9\u05e9\u05e8\u05d0\u05dc|\u0627\u0633\u0631\u0627\u0626\u064a\u0644|\u0625\u0633\u0631\u0627\u0626\u064a\u0644",
  IN   = "india|\u092d\u093e\u0930\u0924",
  IT   = "italy|italia",
  MX   = "mexico|m\u00e9xico",
  MZ   = "mozambique|mo\u00e7ambique",
  NL   = "netherlands|nederland|holland",
  RS   = "serbia|srbija|\u0441\u0440\u0431\u0438\u0458\u0430",
  RU   = "russia|\u0440\u043e\u0441\u0441\u0438\u044f|\u0440\u0444",
  SI   = "slovenia|slovenija",
  SK   = "slovakia|slovensko",
  TR   = "turkey|t\u00fcrkiye|turkiye",
  US   = "united states|\\busa\\b|\\bamerica\\b",
  ZA   = "south africa"
)

# Origin answers that are not a place (treated as missing, 999).
ORIGIN_NON_ANSWERS <- c("no", "none", "-", "n/a")

# ── Education_general: highest level completed ──────────────────────────────────
# 1 Incomplete elementary, 2 Elementary, 3 High school, 4 Higher education
EDUCATION_GENERAL_MAPS <- list(
  Education    = c(`1` = 1, `2` = 2, `3` = 2, `4` = 3, `5` = 3, `6` = 4, `7` = 4, `8` = 4, `9` = 4, `10` = 4),
  Education_NL = c(`1` = 1, `2` = 2, `3` = 2, `4` = 3, `5` = 4, `6` = 4, `7` = 4, `8` = 4),
  Education_SK = c(`1` = 2, `2` = 3, `3` = 3, `4` = 4, `5` = 4)
)

# Serbia's free-text education answers (every distinct value observed), by
# highest level completed. "Currently studying at university" -> 3 (secondary
# completed); currently a doctoral/master's student -> 4. Answers that aren't
# an education level are left out (-> 999).
EDUCATION_RS_GENERAL <- c(
  "Bez osnovne \u0161kole ili nepotpuna osnovna \u0161kola"            = 1,
  "Osnovna \u0161kola"                                              = 2,
  "4 godina srednje skole"                                          = 2,
  "Srednja \u0161kola"                                              = 3,
  "Nemam primanja + srednja \u0161kola"                             = 3,
  "V stepen"                                                        = 3,
  "Ausbildung"                                                      = 3,
  "Student"                                                         = 3,
  "student"                                                         = 3,
  "\u0421\u0442\u0443\u0434\u0435\u043d\u0442"                      = 3,
  "Studiram"                                                        = 3,
  "Student osnovnih studija"                                        = 3,
  "Trenutno idem na fakultet"                                       = 3,
  "Trenutno sam na 2. godini studija"                               = 3,
  "Prva godina na fakultetu."                                       = 3,
  "na prvoj godini akademije"                                       = 3,
  "1 godina fakulteta"                                              = 3,
  "\u0422\u0435\u043a \u0441\u0430\u043c \u0443\u043f\u0438\u0441\u0430\u043b\u0430 \u0444\u0430\u043a\u0441" = 3,
  "Na razmeni sam studenata u Spaniji. Zavrsicu fakultet u Srbiji"  = 3,
  "Fakultet ili akademija (Visoko obrazovanje)"                     = 4,
  "Fakultet (ne mogu da obele\u017eim iz nekog razloga)"            = 4,
  "Vi\u0161a \u0161kola (I stepen fakultet)"                        = 4,
  "Master studije (ili magistarski)"                                = 4,
  "\u0417\u0430\u0432\u0440\u0448\u0430\u0432\u0430\u043c \u043c\u0430\u0441\u0442\u0435\u0440" = 4,
  "Doktorske studije (Doktorat)"                                    = 4,
  "Dr. nauka"                                                       = 4,
  "Trenutno doktorand"                                              = 4
)

# ── Industry / Position (CN): single variable from the checkbox flags ────────────
MULTIPLE_SELECTED_CODE <- 98
