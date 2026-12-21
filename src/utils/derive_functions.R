# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# derive_functions.R - Derived variables for the merged dataset
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# Implements the derivations requested in the PI's "Relevant Variables" list.
# Every rule here is an assumption documented (with its evidence) in
# docs/relevant_variables_decisions.md; lookup tables live in
# config/derivations.R. All functions are pure (no file I/O) so they can be
# unit tested.
#
# Two kinds of function:
#   - pre-merge (take/return one dataset's data frame, raw codes, R NA =
#     missing): drop_empty_scale_blocks(), compute_time_totals(),
#     join_pi_team_variables(), derive_lgbt()
#   - post-merge (take the merged data frame, after missing-value coding and
#     English translation; return a numeric vector with 990/999 codes and no
#     NA): derive_gender(), derive_national(), derive_education_general(),
#     collapse_checkboxes()
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

.MISSING_CODES <- c(990, 991, 999)
.MISSING_STRINGS <- c("990", "991", "999")

# Numeric codes of a (possibly labelled) column, NA if absent.
.codes <- function(df, col) {
  if (!col %in% names(df)) return(rep(NA_real_, nrow(df)))
  as.numeric(unclass(df[[col]]))
}

# Character values of a column, "990" if absent.
.chars <- function(df, col) {
  if (!col %in% names(df)) return(rep("990", nrow(df)))
  as.character(df[[col]])
}

# ── Pre-merge ───────────────────────────────────────────────────────────────────

# A scale whose items are completely empty in a dataset was not administered
# there (e.g. the Ep_X*_Y* grid in most survey-999625 datasets is exported as
# empty text). Drop such blocks so the merge pads them 990 ("not collected")
# rather than coding every participant 999 ("missing").
drop_empty_scale_blocks <- function(df, patterns) {
  for (p in patterns) {
    cols <- grep(p, names(df), value = TRUE)
    if (length(cols) == 0) next
    empty <- all(vapply(df[cols], function(x) {
      v <- unclass(x)
      if (is.character(v)) all(is.na(v) | trimws(v) == "") else all(is.na(v))
    }, logical(1)))
    if (empty) df <- df[, setdiff(names(df), cols), drop = FALSE]
  }
  df
}

# <prefix> = <prefix>_years + <prefix>_months / 12 (months missing -> 0;
# years missing -> NA). Reproduces the PI team's own *Time columns in all
# but 2 of ~3,400 cases. Overwrites an existing total (BR_PILOT's come from
# the PI team's file and agree with this formula).
compute_time_totals <- function(df, prefixes = TIME_TOTAL_PREFIXES) {
  for (p in prefixes) {
    years_col <- paste0(p, "_years")
    if (!years_col %in% names(df)) next
    years <- .codes(df, years_col)
    months <- .codes(df, paste0(p, "_months"))
    months[is.na(months)] <- 0
    df[[p]] <- years + months / 12
  }
  df
}

# Copy the PI team's own Gender_final and LGBT (external files) onto the
# matching participants of BR_PILOT, BRPT_277273, US_216254, US_868141.
#   pi_team_data - named list: external file name -> data frame with numeric
#                  id, Gender_final, LGBT
# Adds Gender_final and a temporary LGBT_pi_team (consumed by derive_lgbt()).
join_pi_team_variables <- function(df, dataset, pi_team_data, files = PI_TEAM_FILES) {
  spec <- files[[dataset]]
  if (is.null(spec)) return(df)
  ext <- pi_team_data[[spec$file]]
  key <- suppressWarnings(as.numeric(sub(".*_", "", as.character(df$id)))) + spec$offset
  idx <- match(key, as.numeric(unclass(ext$id)))
  df$Gender_final <- as.numeric(unclass(ext$Gender_final))[idx]
  df$LGBT_pi_team <- as.numeric(unclass(ext$LGBT))[idx]
  df
}

# LGBT (1 not LGBT, 2 LGBT, 666 prefer not to answer), first stage only:
#   2 if orientation is homosexual (2), bisexual (3) or other (666666), or
#     gender identity is trans woman (3), trans man (4) or queer (5)
#   1 if orientation is heterosexual (1)
#   666 if orientation is "prefer not to answer" (666)
# The PI team's own value (LGBT_pi_team) wins wherever present. Datasets
# with neither orientation nor a PI-team value get no LGBT column (-> 990).
derive_lgbt <- function(df) {
  has_so <- "SexOrientation" %in% names(df)
  has_pi <- "LGBT_pi_team" %in% names(df)
  if (!has_so && !has_pi) return(df)
  so <- .codes(df, "SexOrientation")
  g <- .codes(df, "Gender_v1")
  rule <- ifelse(so %in% c(2, 3, 666666) | g %in% c(3, 4, 5), 2,
          ifelse(so %in% 1, 1,
          ifelse(so %in% 666, 666, NA_real_)))
  pi <- if (has_pi) df$LGBT_pi_team else rep(NA_real_, nrow(df))
  df$LGBT <- ifelse(!is.na(pi), pi, rule)
  df
}

# ── Post-merge ──────────────────────────────────────────────────────────────────

# Final Gender (1 Female, 2 Male, 3 Other, 4 Dubious answer, 666 Prefer not
# to answer, 999 missing, 990 not collected). See decisions doc, A1.
derive_gender <- function(merged_df, pi_team_datasets = names(PI_TEAM_FILES),
                          no_dubious_rule = DUBIOUS_RULE_EXCLUDED) {
  v1 <- .chars(merged_df, "Gender_v1")
  v2 <- .chars(merged_df, "Gender_v2")
  sex <- .chars(merged_df, "Sex")
  other_text <- .chars(merged_df, "Gender_other")
  has_text <- !is.na(other_text) & !other_text %in% .MISSING_STRINGS & trimws(other_text) != ""
  gf <- .codes(merged_df, "Gender_final")
  gf[gf %in% .MISSING_CODES] <- NA
  dataset <- sub("_clean$", "", .chars(merged_df, "source_dataset"))

  identity_v1 <- ifelse(v1 %in% c("Female", "Transgender woman"), 1,
                 ifelse(v1 %in% c("Male", "Transgender man"), 2,
                 ifelse(v1 %in% c("Queer/Non-binary", "Other"), 3,
                 ifelse(v1 == "Prefer not to answer", 666, NA_real_))))
  identity_v1[is.na(identity_v1) & has_text] <- 3
  identity_v2 <- ifelse(v2 == "Female", 1,
                 ifelse(v2 == "Male", 2,
                 ifelse(v2 == "Other", 3,
                 ifelse(v2 == "Prefer not to answer", 666, NA_real_))))
  identity_v2[is.na(identity_v2) & has_text] <- 3

  contradicts <- (sex == "Female" & v1 == "Male") | (sex == "Male" & v1 == "Female")
  uses_pi <- dataset %in% pi_team_datasets & !is.na(gf)
  from_pi <- ifelse(gf %in% c(1, 2), gf,
             ifelse(gf == 3, ifelse(identity_v1 %in% c(1, 2, 3), identity_v1, 3), gf))
  first_stage <- ifelse(uses_pi, from_pi,
                 ifelse(contradicts & !dataset %in% no_dubious_rule, 4, identity_v1))

  out <- ifelse(v1 != "990", first_stage, ifelse(v2 != "990", identity_v2, 990))
  out[is.na(out)] <- 999
  as.numeric(out)
}

# National (1 not a foreigner, 2 foreigner who grew up in the country,
# 3 foreigner who did not grow up in the country). See decisions doc, A5.
derive_national <- function(merged_df, first_stage_datasets,
                            country_patterns = COLLECTION_COUNTRY_PATTERNS,
                            non_answers = ORIGIN_NON_ANSWERS) {
  dataset <- sub("_clean$", "", .chars(merged_df, "source_dataset"))
  first <- dataset %in% first_stage_datasets
  citizen <- .codes(merged_df, "Citizen")
  immigration <- .codes(merged_df, "Immigration")
  real <- function(x) ifelse(x %in% .MISSING_CODES, NA_real_, x)
  years <- real(.codes(merged_df, "ImmigrationTime_years"))
  months <- real(.codes(merged_df, "ImmigrationTime_months"))
  months[is.na(months)] <- 0
  age_at_move <- real(.codes(merged_df, "Age")) - (years + months / 12)

  origin <- .chars(merged_df, "Origin")
  origin_usable <- !origin %in% .MISSING_STRINGS & !tolower(trimws(origin)) %in% non_answers & !is.na(origin)
  pattern <- unname(country_patterns[.chars(merged_df, "source_country")])
  grew_up_here <- mapply(function(o, p) !is.na(p) && grepl(p, o, ignore.case = TRUE, perl = TRUE), origin, pattern)

  first_stage_foreigner <- ifelse(immigration %in% 1, 3,
                           ifelse(!is.na(age_at_move) & age_at_move >= 0, ifelse(age_at_move < 12, 2, 3), 999))
  second_stage_foreigner <- ifelse(origin_usable, ifelse(grew_up_here, 2, 3), 999)

  out <- ifelse(citizen %in% 990, 990,
         ifelse(citizen %in% 1, 1,
         ifelse(citizen %in% 0, ifelse(first, first_stage_foreigner, second_stage_foreigner), 999)))
  as.numeric(unname(out))
}

# Education_general (1 incomplete elementary, 2 elementary, 3 high school,
# 4 higher education), by highest level completed. See decisions doc, A6.
derive_education_general <- function(merged_df, maps = EDUCATION_GENERAL_MAPS, rs_map = EDUCATION_RS_GENERAL) {
  n <- nrow(merged_df)
  out <- rep(NA_real_, n)
  collected <- rep(FALSE, n)
  for (col in names(maps)) {
    codes <- .codes(merged_df, col)
    collected <- collected | (!is.na(codes) & codes != 990)
    mapped <- unname(maps[[col]][as.character(codes)])
    fill <- is.na(out) & !is.na(mapped)
    out[fill] <- mapped[fill]
  }
  rs <- .chars(merged_df, "Education_RS")
  collected <- collected | rs != "990"
  mapped <- unname(rs_map[rs])
  fill <- is.na(out) & !is.na(mapped)
  out[fill] <- mapped[fill]
  out[is.na(out)] <- ifelse(collected[is.na(out)], 999, 990)
  out
}

# One variable from a set of single-answer-intended checkbox flags (CN's
# Industry_SQ* / Position_SQ*): the ticked box's number; MULTIPLE_SELECTED_CODE
# (98) if more than one; 999 if none ticked or unanswered; 990 if not collected.
collapse_checkboxes <- function(merged_df, cols, multiple_code = MULTIPLE_SELECTED_CODE) {
  cols <- intersect(cols, names(merged_df))
  if (length(cols) == 0) return(rep(990, nrow(merged_df)))
  m <- do.call(cbind, lapply(cols, function(c) .codes(merged_df, c)))
  not_collected <- rowSums(m == 990, na.rm = TRUE) == length(cols)
  ticked <- m == 1 & !is.na(m)
  n_ticked <- rowSums(ticked)
  first_ticked <- max.col(ticked, ties.method = "first")
  as.numeric(ifelse(not_collected, 990,
             ifelse(n_ticked == 1, first_ticked,
             ifelse(n_ticked > 1, multiple_code, 999))))
}
