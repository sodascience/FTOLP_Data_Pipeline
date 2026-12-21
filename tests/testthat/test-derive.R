# Tests for src/utils/derive_functions.R (loaded by helper-setup.R). Rules
# and evidence: docs/relevant_variables_decisions.md.

test_that("drop_empty_scale_blocks drops a scale whose items are all empty, keeps partly answered ones", {
  df <- tibble(id = 1:2, Ep_X1_Y1 = c("", ""), Ep_X1_Y2 = c(" ", NA), PANAS_1 = c(NA, 3), PANAS_2 = c(NA, NA))
  out <- drop_empty_scale_blocks(df, SCALE_PATTERNS)
  expect_named(out, c("id", "PANAS_1", "PANAS_2"))
})

test_that("compute_time_totals adds years + months/12, treating missing months as 0 and missing years as NA", {
  df <- tibble(RelationshipTime_years = c(2, 0, NA), RelationshipTime_months = c(6, NA, 4))
  out <- compute_time_totals(df)
  expect_equal(out$RelationshipTime, c(2.5, 0, NA))
  expect_false("ImmigrationTime" %in% names(out)) # no _years column -> nothing created
})

test_that("join_pi_team_variables matches our ids to the PI team's numeric ids via the dataset offset", {
  ext <- list("DataSet BR&PT.sav" = tibble(id = c(22200001, 22200003), Gender_final = c(1, 3), LGBT = c(1, 2)))
  df <- tibble(id = c("BRPT_277273_1", "BRPT_277273_2", "BRPT_277273_3"))
  out <- join_pi_team_variables(df, "BRPT_277273", ext)
  expect_equal(out$Gender_final, c(1, NA, 3))
  expect_equal(out$LGBT_pi_team, c(1, NA, 2))
  expect_identical(join_pi_team_variables(df, "CN_277273", ext), df) # no PI-team file
})

test_that("derive_lgbt: orientation homo/bi/other or a trans/queer identity -> 2, hetero -> 1, prefer not -> 666; PI-team value wins", {
  df <- tibble(
    SexOrientation = c(1, 2, 3, 666666, 666, 1, NA, 1),
    Gender_v1      = c(1, 2, 1, 2, 1, 4, NA, 1),
    LGBT_pi_team   = c(NA, NA, NA, NA, NA, NA, NA, 2)
  )
  expect_equal(derive_lgbt(df)$LGBT, c(1, 2, 2, 2, 666, 2, NA, 2))
  expect_false("LGBT" %in% names(derive_lgbt(tibble(Gender_v2 = 1)))) # second stage: not collected
})

test_that("derive_gender: second stage maps Gender_v2; 'Other' text with no answer -> 3; missing -> 999", {
  df <- tibble(
    source_dataset = "MX_999625_clean", Sex = "990", Gender_v1 = "990",
    Gender_v2 = c("Female", "Male", "Other", "Prefer not to answer", "999", "999"),
    Gender_other = c("999", "999", "x", "999", "nonbinary", "999"), Gender_final = 990
  )
  expect_equal(derive_gender(df), c(1, 2, 3, 666, 3, 999))
})

test_that("derive_gender: first stage folds trans identities into female/male and flags contradictions as dubious (4)", {
  df <- tibble(
    source_dataset = "SI_277273_clean",
    Sex       = c("Female", "Male",   "Male",              "Female", "Female", "Male"),
    Gender_v1 = c("Female", "Male",   "Transgender woman", "Male",   "Queer/Non-binary", "Prefer not to answer"),
    Gender_v2 = "990", Gender_other = "999", Gender_final = 990
  )
  expect_equal(derive_gender(df), c(1, 2, 1, 4, 3, 666))
})

test_that("derive_gender: the PI team's Gender_final resolves BR/US cases; their blank on a contradiction = dubious", {
  df <- tibble(
    source_dataset = "BRPT_277273_clean",
    Sex       = c("Male",   "Male",   "Female", "Female", "Male"),
    Gender_v1 = c("Female", "Female", "Male",   "Female", "Transgender man"),
    Gender_v2 = "990", Gender_other = "999",
    Gender_final = c(2, 3, 999, 1, 3)   # resolved to man / TGNC / blank (dubious) / woman / TGNC
  )
  expect_equal(derive_gender(df), c(2, 1, 4, 1, 2))
})

test_that("derive_gender does not flag Sex/Gender contradictions as dubious in CN (systematic coding swap)", {
  df <- tibble(source_dataset = "CN_277273_clean", Sex = "Male", Gender_v1 = "Female",
               Gender_v2 = "990", Gender_other = "999", Gender_final = 990)
  expect_equal(derive_gender(df), 1)
})

test_that("derive_national: citizens -> 1; first-stage foreigners by age at move (<12 -> 2); not collected -> 990", {
  df <- tibble(
    source_dataset = c("BRPT_277273_clean", "BRPT_277273_clean", "BRPT_277273_clean", "BRPT_277273_clean", "BRPT_277273_clean", "SK_AUTO_clean"),
    source_country = c("BRPT", "BRPT", "BRPT", "BRPT", "BRPT", "SK"),
    Citizen = c(1, 0, 0, 0, 0, 990), Immigration = c(1, 2, 2, 1, 2, 990),
    Age = c(30, 30, 30, 30, 30, 40),
    ImmigrationTime_years = c(990, 25, 5, 990, 999, 990), ImmigrationTime_months = c(990, 0, 6, 990, 999, 990),
    Origin = "990"
  )
  # moved at 5 -> 2; moved at 24.5 -> 3; lives in own (foreign) country -> 3; unknown -> 999
  expect_equal(derive_national(df, first_stage_datasets = "BRPT_277273"), c(1, 2, 3, 3, 999, 990))
})

test_that("derive_national: second-stage foreigners by Origin vs the data-collection country", {
  df <- tibble(
    source_dataset = "RU_999625_clean", source_country = "RU",
    Citizen = c(0, 0, 0, 0, 1), Immigration = 990, Age = 30,
    ImmigrationTime_years = 990, ImmigrationTime_months = 990,
    Origin = c("Russia", "Armenia", "999", "no", "999")
  )
  expect_equal(derive_national(df, first_stage_datasets = character(0)), c(2, 3, 999, 999, 1))
})

test_that("derive_education_general maps each source by highest level completed", {
  df <- tibble(
    Education    = c(1, 3, 5, 7, 990, 990, 990, 999),
    Education_NL = c(990, 990, 990, 990, 4, 990, 990, 990),
    Education_SK = c(990, 990, 990, 990, 990, 2, 990, 990),
    Education_RS = c("990", "990", "990", "990", "990", "990", "Srednja \u0161kola", "990")
  )
  expect_equal(derive_education_general(df), c(1, 2, 3, 4, 3, 3, 3, 999))
  rs_unknown <- tibble(Education = 990, Education_NL = 990, Education_SK = 990, Education_RS = "Pismen")
  expect_equal(derive_education_general(rs_unknown), 999)
  not_collected <- tibble(Education = 990, Education_NL = 990, Education_SK = 990, Education_RS = "990")
  expect_equal(derive_education_general(not_collected), 990)
})

test_that("collapse_checkboxes: one ticked -> its number, several -> 98, none/unanswered -> 999, not collected -> 990", {
  df <- tibble(
    Industry_SQ001 = c(0, 1, 0, 999, 990),
    Industry_SQ002 = c(1, 1, 0, 999, 990),
    Industry_SQ003 = c(0, 0, 0, 999, 990)
  )
  expect_equal(collapse_checkboxes(df, INDUSTRY_FLAGS), c(2, 98, 999, 999, 990))
})

test_that("every Serbian education mapping is a valid Education_general code", {
  expect_true(all(EDUCATION_RS_GENERAL %in% EDUCATION_GENERAL_LABELS))
  for (m in EDUCATION_GENERAL_MAPS) expect_true(all(m %in% EDUCATION_GENERAL_LABELS))
})
