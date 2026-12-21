# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# validation.R - Loud-failure checks for dataset-name matching
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░
# PURPOSE: Catch silent mismatches between configured dataset-name tokens
#          (DATASETS groupings from config/paths.R, or hardcoded literals like
#          "IT_AUTO" scattered through the pipeline scripts) and the datasets
#          that actually exist at runtime.
#
# WHY THIS EXISTS: A token that matches nothing is a bug that otherwise fails
#          silently - a filter quietly never applies to anyone, a branch
#          quietly never fires - rather than raising an error. This exact
#          failure mode has bitten this pipeline more than once: the
#          DATASETS$ch / DATASETS$cn key mismatch in 02_clean.R, the dead
#          "EN" branch in 03_merge.R's get_citizen_pattern(), and the
#          br_pilot / BR_PILOT case mismatch across all three scripts all
#          would have been caught immediately by the checks below.
# ░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░░

# Warn if any token in `tokens` matches none of `known_names`.
#
# `fixed` controls the matching semantics and should match whatever the
# calling script actually uses to test these same tokens against dataset
# names:
#   - fixed = FALSE (default): tokens are treated as regex patterns, tested
#     with grepl(token, name, perl = TRUE) - matches cleaning_functions.R's
#     own .matches() used to gate mk_step()/mk_group().
#   - fixed = TRUE: tokens are treated as literal substrings, tested with
#     grepl(token, name, fixed = TRUE) - matches 03_merge.R's
#     is_country_nationality() / get_citizen_pattern() matching style.
assert_datasets_exist <- function(tokens, known_names, context, fixed = FALSE) {
  tokens <- unique(tokens)
  if (length(tokens) == 0) {
    return(invisible(character(0)))
  }

  matched <- vapply(tokens, function(tok) {
    any(grepl(tok, known_names, fixed = fixed, perl = !fixed))
  }, logical(1))

  missing <- tokens[!matched]

  if (length(missing) > 0) {
    warning(
      sprintf(
        "[%s] The following dataset token(s) matched NO dataset in this run:\n  %s\n  Known datasets (%d): %s",
        context,
        paste(missing, collapse = ", "),
        length(known_names),
        paste(sort(known_names), collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(missing)
}

# Warn if a scale check's column pattern matches no column in the datasets it
# targets. Such a check silently removes no one - which is how the "IPIP"
# quality checks never ran for BRPT_277273, whose items are named Psy_CIPIP#
# (^IPIP_\d+$ matched nothing), with nothing in the audit trail to show it.
#
#   checks             - data frame with columns `name` (check name),
#                        `pattern` (column regex) and `datasets` (list column
#                        of character vectors of dataset names)
#   columns_by_dataset - named list: dataset name -> its column names.
#                        Targeted datasets absent from this list are ignored
#                        (they're not part of this run).
#   require            - "each": the pattern must match in every targeted
#                        dataset present (constant-answer / zigzag checks);
#                        "any": in at least one of them (the deliberately
#                        broad atypical-pattern scale lists).
# Returns (invisibly) the offending "check -> dataset(s)" strings.
assert_scale_checks_match <- function(checks, columns_by_dataset, context, require = c("each", "any")) {
  require <- match.arg(require)
  problems <- character(0)
  for (i in seq_len(nrow(checks))) {
    present <- intersect(checks$datasets[[i]], names(columns_by_dataset))
    if (length(present) == 0) next
    matched <- vapply(present, function(ds) any(grepl(checks$pattern[i], columns_by_dataset[[ds]])), logical(1))
    if (require == "each" && !all(matched)) {
      problems <- c(problems, sprintf("%s -> %s", checks$name[i], paste(present[!matched], collapse = ", ")))
    } else if (require == "any" && !any(matched)) {
      problems <- c(problems, sprintf("%s -> none of %s", checks$name[i], paste(present, collapse = ", ")))
    }
  }

  if (length(problems) > 0) {
    warning(
      sprintf(
        "[%s] These scale checks match NO columns in the dataset(s) they target, so they silently remove no one:\n  %s",
        context, paste(problems, collapse = "\n  ")
      ),
      call. = FALSE
    )
  }

  invisible(problems)
}
