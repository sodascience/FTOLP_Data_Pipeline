test_that("normalize_column_names collapses redundant double prefixes", {
  env <- load_split_functions()
  df <- tibble(IT_IT1 = 1, CAAS_CAAS5 = 2, id = "x")
  out <- env$normalize_column_names(df)
  expect_true(all(c("IT_1", "CAAS_5") %in% names(out)))
})

test_that("normalize_column_names standardizes known scale abbreviations", {
  env <- load_split_functions()
  df <- tibble(
    CAAS_SQ001 = 1, Prospera_Pr2 = 2, DASS21_DASS3 = 3,
    ESS_ES4 = 4, MiLQ_5 = 5, LS_BRS6 = 6, id = "x"
  )
  out <- env$normalize_column_names(df)
  expect_true(all(c("CAAS_1", "Prospera_2", "DASS_3", "ES_4", "MLQ_5", "BRS_6") %in% names(out)))
})

test_that("normalize_column_names capitalizes demographic columns and fixes control-item/date casing", {
  env <- load_split_functions()
  df <- tibble(
    age = 30, gender = 1, education = 2, origin = "x", nationality = "y",
    CAAS_X = 1, FTOS_X = 1, LPS_X = 1, StartDate = "2024-01-01", id = "x"
  )
  out <- env$normalize_column_names(df)
  expect_true(all(c(
    "Age", "Gender", "Education", "Origin", "Nationality",
    "CAAS_x", "FTOS_x", "LPS_x", "startdate"
  ) %in% names(out)))
})

test_that("normalize_column_names fixes LPS goals column naming", {
  env <- load_split_functions()
  df <- tibble(LPSgoals_goal1_content = "a", LPSgoals2_age = 30, id = "x")
  out <- env$normalize_column_names(df)
  expect_true(all(c("LPSgoal1_content", "LPSgoal2_age") %in% names(out)))
})

test_that("normalize_column_names drops rows where Ref/Name EXACTLY equals 'test' but keeps near-matches", {
  # Regression test: the comments used to (wrongly) say this filter matched
  # on "contains 'test'"; the actual regex is anchored (^test$), so a Ref
  # like "testperson" or "beta tester" must survive.
  env <- load_split_functions()
  df <- tibble(
    id = c("a", "b", "c", "d"),
    Ref = c("test", "TEST", "testperson", NA),
    FTOS_v1_1 = c(1, 2, 3, 4)
  )
  out <- env$normalize_column_names(df)
  expect_equal(sort(out$id), c("c", "d"))
})

test_that("write_processed creates a subdirectory named after the token before the first underscore", {
  env <- load_split_functions()
  tmp <- tempfile("dir_split_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  env$DIR_SPLIT <- tmp

  df <- tibble(id = "BRPT_277273_1", FTOS_v1_1 = 3)
  env$write_processed(df, "BRPT_277273.sav")

  # Regression test for the BR_PT -> BRPT rename: BRPT_277273.sav must land
  # in its own BRPT/ folder now, not share BR/ with BR_PILOT.sav.
  expect_true(file.exists(file.path(tmp, "BRPT", "BRPT_277273.sav")))
})

test_that("write_processed drops all-NA columns before saving", {
  env <- load_split_functions()
  tmp <- tempfile("dir_split_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  env$DIR_SPLIT <- tmp

  df <- tibble(id = "CN_277273_1", FTOS_v1_1 = 3, all_na_col = NA)
  env$write_processed(df, "CN_277273.sav")

  written <- read_sav(file.path(tmp, "CN", "CN_277273.sav"))
  expect_false("all_na_col" %in% names(written))
})

test_that("rename_scales_brazil_pilot splits LoTeDGI into Psy_DGI (odd items) and Psy_LOT (even items)", {
  env <- load_split_functions()
  cols <- as.list(1:13)
  names(cols) <- sprintf("LoTeDGI_SQ%03d", 1:13)
  df <- as_tibble(cols)
  out <- env$rename_scales_brazil_pilot(df)
  expect_true(all(paste0("Psy_DGI", 1:7) %in% names(out)))
  expect_true(all(paste0("Psy_LOT", 1:6) %in% names(out)))
  expect_equal(nrow(out), 1)
})

test_that("rename_scales_brazil_pilot is a no-op when no LoTeDGI columns are present", {
  env <- load_split_functions()
  df <- tibble(FTOS_v1_1 = 1, id = "x")
  out <- env$rename_scales_brazil_pilot(df)
  expect_equal(names(out), names(df))
})

test_that("brazil_pilot_fix_factors converts A1/A2/A3-style factor levels to numeric while preserving the question label", {
  # Mimics the real LimeSurvey export quirk: data stored as character
  # "A1"/"A2"/"A3" but with numeric-keyed value labels attached.
  col <- structure(
    c("A1", "A2", "A3", "A1"),
    label = "I feel a sense of purpose",
    labels = c("Strongly Disagree" = 1, "Disagree" = 2, "Neutral" = 3),
    class = "haven_labelled"
  )
  df <- tibble(Psy_DGI1 = col)

  env <- load_split_functions()
  out <- env$brazil_pilot_fix_factors(df)

  expect_equal(as.numeric(out$Psy_DGI1), c(1, 2, 3, 1))
  expect_equal(attr(out$Psy_DGI1, "label"), "I feel a sense of purpose")
})

test_that("rename_scale_version tags FTOS/LPS columns with the given survey-stage version", {
  env <- load_split_functions()
  df <- tibble(FTOS_1 = 1, LPS_2 = 2, id = "x")
  out <- env$rename_scale_version(df, "v2")
  expect_true(all(c("FTOS_v2_1", "LPS_v2_2") %in% names(out)))
})

test_that("rename_scale_version fixes the FTOS_FTOS#/LPS_LPS# duplicate-prefix export quirk only when asked", {
  env <- load_split_functions()
  df <- tibble(FTOS_FTOS1 = 1, LPS_LPS2 = 2, id = "x")

  out_off <- env$rename_scale_version(df, "v1", fix_duplicate_prefix = FALSE)
  expect_true(all(c("FTOS_FTOS1", "LPS_LPS2") %in% names(out_off))) # untouched

  out_on <- env$rename_scale_version(df, "v1", fix_duplicate_prefix = TRUE)
  expect_true(all(c("FTOS_v1_1", "LPS_v1_2") %in% names(out_on)))
})

test_that("process_dataset chains id-prefixing, extra_mutate, scale renaming, normalization and lastpage filtering in order", {
  env <- load_split_functions()
  tmp <- tempfile("dir_split_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  env$DIR_SPLIT <- tmp

  fixture <- tibble(
    id = c(1, 2), FTOS_1 = c(3, 4), LPS_1 = c(5, 6), lastpage = c(1, -1)
  )
  fake_read <- function(filename) fixture

  out <- env$process_dataset(
    raw_file = "fake.sav", id_prefix = "ZZ_1_", scale_version = "v2",
    output_file = "ZZ_1.sav",
    extra_mutate = \(df) df %>% dplyr::mutate(strategy = "wave 1"),
    read_fn = fake_read
  )

  expect_equal(out$id, "ZZ_1_1")              # id-prefixed, then lastpage=-1 row dropped
  expect_true(all(c("FTOS_v2_1", "LPS_v2_1") %in% names(out)))
  expect_equal(out$strategy, "wave 1")
  expect_true(file.exists(file.path(tmp, "ZZ", "ZZ_1.sav")))
})

test_that("process_dataset applies pre_normalize_steps between scale renaming and normalization", {
  env <- load_split_functions()
  tmp <- tempfile("dir_split_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  env$DIR_SPLIT <- tmp

  fixture <- tibble(id = 1, CAAS_1 = 5, lastpage = 1)
  fake_read <- function(filename) fixture

  out <- env$process_dataset(
    raw_file = "fake.sav", id_prefix = "ZZ_", scale_version = "v2",
    output_file = "ZZ.sav",
    pre_normalize_steps = \(df) df %>% dplyr::rename_with(~ stringr::str_replace(.x, "^CAAS_(\\d+)$", "CAAS_S_\\1")),
    read_fn = fake_read
  )

  expect_true("CAAS_S_1" %in% names(out))
})

test_that("process_dataset skips the lastpage filter when filter_incomplete = FALSE", {
  env <- load_split_functions()
  tmp <- tempfile("dir_split_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  env$DIR_SPLIT <- tmp

  fixture <- tibble(id = c(1, 2), FTOS_1 = c(3, 4), lastpage = c(1, -1))
  fake_read <- function(filename) fixture

  out <- env$process_dataset(
    raw_file = "fake.sav", id_prefix = "ZZ_", scale_version = "v2",
    output_file = "ZZ.sav", filter_incomplete = FALSE, read_fn = fake_read
  )

  expect_equal(nrow(out), 2) # the lastpage=-1 row is kept
})

test_that("keep_most_complete_row prefers status == 'complete' over any other status", {
  env <- load_split_functions()
  df <- tibble(
    id = c("1", "1"), status = c("complete", "no_consent"),
    FTOS_v2_1 = c(3, NA), Duration__in_seconds_ = c(1325, 7)
  )
  out <- env$keep_most_complete_row(df)
  expect_equal(nrow(out), 1)
  expect_equal(out$status, "complete")
})

test_that("keep_most_complete_row prefers fewest missing scale answers among equally-complete rows", {
  env <- load_split_functions()
  df <- tibble(
    id = c("1", "1"), status = c("complete", "complete"),
    FTOS_v2_1 = c(3, 3), FTOS_v2_2 = c(4, NA), Duration__in_seconds_ = c(100, 100)
  )
  out <- env$keep_most_complete_row(df)
  expect_equal(nrow(out), 1)
  expect_false(is.na(out$FTOS_v2_2))
})

test_that("keep_most_complete_row breaks remaining ties by longest duration, then most recent submission", {
  env <- load_split_functions()
  df <- tibble(
    id = c("1", "1", "1"),
    status = c("complete", "complete", "complete"),
    FTOS_v2_1 = c(3, 3, 3),
    Duration__in_seconds_ = c(1925, 1530, 1355),
    RecordedDate = as.POSIXct(c("2021-11-10 10:52:40", "2021-11-11 09:19:54", "2021-11-12 09:53:58"))
  )
  out <- env$keep_most_complete_row(df)
  expect_equal(nrow(out), 1)
  expect_equal(out$Duration__in_seconds_, 1925) # longest duration wins, not most recent
})

test_that("keep_most_complete_row leaves rows with unique ids untouched", {
  env <- load_split_functions()
  df <- tibble(id = c("1", "2", "3"), FTOS_v2_1 = c(1, 2, 3))
  out <- env$keep_most_complete_row(df)
  expect_equal(nrow(out), 3)
  expect_setequal(out$id, c("1", "2", "3"))
})

test_that("keep_most_complete_row is a no-op when the status/duration/recorded columns are absent", {
  env <- load_split_functions()
  df <- tibble(id = c("1", "1"), FTOS_v2_1 = c(3, NA))
  out <- env$keep_most_complete_row(df)
  expect_equal(nrow(out), 1)
  expect_equal(out$FTOS_v2_1, 3) # fewer missing answers still breaks the tie
})

test_that("clean_rs_auto_age parses plain ages, with or without Serbian 'years' suffixes/punctuation", {
  env <- load_split_functions()
  out <- env$clean_rs_auto_age(
    c("20", "20.", "20 godina", "22 godine", "40god", "49 god.", "59.g.", "Imam 61 god."),
    submission_year = 2023
  )
  expect_equal(out, c(20, 20, 20, 22, 40, 49, 59, 61))
})

test_that("clean_rs_auto_age converts 4-digit birth years to age using the submission year", {
  env <- load_split_functions()
  out <- env$clean_rs_auto_age(c("1973", "2005"), submission_year = 2023)
  expect_equal(out, c(50, 18))
})

test_that("clean_rs_auto_age prefers the 'godina'-labeled part of a combined birth-year/age answer", {
  env <- load_split_functions()
  out <- env$clean_rs_auto_age("2003 / 20. godine", submission_year = 2023)
  expect_equal(out, 20) # not 2023-2003=20 by coincidence - real answers can differ
})

test_that("clean_rs_auto_age returns NA for unparseable text (spelled-out numbers, refusals) and implausible ages", {
  env <- load_split_functions()
  out <- env$clean_rs_auto_age(
    c("Devetnaest", "Pedeset dve", "mnogo", "Srednje godine", "Dovoljno",
      "Ne želim da eksponiram broj godina moje starosti.", "5", "E5", "2p", "7o"),
    submission_year = 2023
  )
  expect_true(all(is.na(out)))
})

test_that("clean_rs_auto_age extracts a plausible age from digits embedded in typo'd text", {
  env <- load_split_functions()
  out <- env$clean_rs_auto_age("19p", submission_year = 2023)
  expect_equal(out, 19)
})

test_that("fix_mojibake_utf8 reverses UTF-8 bytes double-encoded as windows-1256, recovering the original Arabic text", {
  env <- load_split_functions()
  # Simulates the actual bug: read_sav(..., encoding = "windows-1256")
  # misreads IL_AR_AUTO's already-UTF-8 Gender labels' raw bytes as
  # windows-1256, producing mojibake. iconv(..., from = "windows-1256")
  # reproduces that misread directly on "ذكر" ("male").
  mojibake <- iconv("ذكر", from = "windows-1256", to = "UTF-8")
  out <- env$fix_mojibake_utf8(mojibake)
  expect_equal(out, "ذكر")
})

test_that("fix_mojibake_utf8 leaves plain ASCII text unchanged", {
  env <- load_split_functions()
  expect_equal(env$fix_mojibake_utf8("other"), "other")
})

test_that("recode_unchecked_occupation_na recodes NA to 0 (not selected) for labelled numeric columns, preserving labels", {
  # IL_AR_AUTO/NL_AUTO/RU_AUTO_1's Occupation_* checkboxes only record an
  # explicit 1 when checked; unchecked boxes are raw NA rather than an
  # explicit 0 - this treats that NA as "not selected", not missing.
  env <- load_split_functions()
  df <- tibble::tibble(
    Occupation_worker = labelled(c(1, NA, 1, NA), labels = c("Não selecionado" = 0, "Sim" = 1))
  )
  out <- env$recode_unchecked_occupation_na(df, "Occupation_worker")
  expect_equal(as.numeric(unclass(out$Occupation_worker)), c(1, 0, 1, 0))
  expect_equal(val_labels(out$Occupation_worker), c("Não selecionado" = 0, "Sim" = 1))
})

test_that("recode_unchecked_occupation_na recodes NA to '' for character columns (e.g. Occupation_other free text)", {
  env <- load_split_functions()
  df <- tibble::tibble(Occupation_other = c("teacher", NA, ""))
  out <- env$recode_unchecked_occupation_na(df, "Occupation_other")
  expect_equal(out$Occupation_other, c("teacher", "", ""))
})

test_that("recode_unchecked_occupation_na only touches columns that are actually present", {
  env <- load_split_functions()
  df <- tibble::tibble(Occupation_worker = c(1, NA))
  out <- env$recode_unchecked_occupation_na(df, c("Occupation_worker", "Occupation_grantholder"))
  expect_equal(names(out), "Occupation_worker")
  expect_equal(out$Occupation_worker, c(1, 0))
})

test_that("rename_za_goal_columns maps LPM#_goal/LPM#_age onto the LPSgoal# convention", {
  # Without this, 03_merge.R's extract_lps_goals() finds no goals for ZA_AUTO.
  env <- load_split_functions()
  df <- tibble::tibble(
    id = "ZA_AUTO_1", LPM1_goal = "a", LPM1_age = "30",
    LPM15_goal = "b", LPM15_age = "40", LPS_1 = 3
  )
  out <- env$rename_za_goal_columns(df)
  expect_equal(
    names(out),
    c("id", "LPSgoal1_content", "LPSgoal1_age", "LPSgoal15_content", "LPSgoal15_age", "LPS_1")
  )
  expect_true(all(grepl("^LPSgoal\\d+_(content|age)$", grep("^LPSgoal", names(out), value = TRUE))))
})

test_that("mark_as_national sets Nationality to 1 (yes) and keeps its value labels", {
  # A plain `Nationality = 1` dropped the labels, so 03_merge.R read Citizen = 0
  # for all of IN_EN_999625.
  env <- load_split_functions()
  x <- labelled(c(2, NA, 1), labels = c("Sim" = 1, "N\u00e3o" = 2), label = "Are you Indian?")
  out <- env$mark_as_national(x)
  expect_equal(as.numeric(unclass(out)), c(1, 1, 1))
  expect_equal(val_labels(out), val_labels(x))
  expect_equal(as.character(as_factor(out)), rep("Sim", 3))
})

test_that("recode_il_ar_auto_nationality turns the stored 'israel' text into the labelled yes code", {
  env <- load_split_functions()
  x <- labelled(c("israel", " Israel ", "2", "", NA), labels = c(yes = "1", no = "2"))
  out <- env$recode_il_ar_auto_nationality(x)
  expect_equal(as.numeric(unclass(out)), c(1, 1, 2, NA, NA))
  expect_equal(unname(val_labels(out)), c(1, 2))
  expect_equal(as.character(as_factor(out))[1], "\u0646\u0639\u0645")
})

test_that("recode_unchecked_checkbox_na recodes NA to 0 only in rows where some box was ticked", {
  # RU_AUTO_1's Race_* checkboxes only record a 1; a participant who ticked
  # nothing at all skipped the question and must stay missing.
  env <- load_split_functions()
  df <- tibble::tibble(
    Race_asian = labelled(c(1, NA, NA), labels = c("Não selecionado" = 0, "Sim" = 1)),
    Race_black = c(NA, 1, NA)
  )
  out <- env$recode_unchecked_checkbox_na(df, c("Race_asian", "Race_black", "Race_latino"))
  expect_equal(as.numeric(unclass(out$Race_asian)), c(1, 0, NA))
  expect_equal(out$Race_black, c(0, 1, NA))
  expect_equal(val_labels(out$Race_asian), c("Não selecionado" = 0, "Sim" = 1))
  expect_named(out, c("Race_asian", "Race_black"))
})

test_that("fix_checkbox_offset remaps the external BR&PT file's 1/2 checkboxes to 0/1 and a 666 refusal to NA", {
  env <- load_split_functions()
  x <- labelled(c(1, 2, NA, 666), labels = c("Não selecionado" = 0, "Sim" = 1), label = "[Mãe] Adults")
  out <- env$fix_checkbox_offset(x)
  expect_equal(as.numeric(unclass(out)), c(0, 1, NA, NA))
  expect_equal(val_labels(out), c("Não selecionado" = 0, "Sim" = 1))
  expect_equal(var_label(out), "[Mãe] Adults")
})

test_that("fix_checkbox_offset refuses a column that already contains 0 (i.e. is genuinely 0/1, like Race_noanswer)", {
  env <- load_split_functions()
  expect_error(env$fix_checkbox_offset(c(0, 1, 1)), "already contains 0")
})

test_that("map_za_race maps South Africa's single-choice race onto the Race_* flags and keeps the answer as Race_ZA", {
  env <- load_split_functions()
  df <- tibble::tibble(race = labelled(c(1, 2, 3, 4, 5, 6, NA), labels = c("African Black" = 1, "Coloured" = 2)))
  out <- env$map_za_race(df)
  expect_false("race" %in% names(out))
  expect_equal(as.numeric(unclass(out$Race_ZA)), c(1:6, NA))
  expect_equal(as.numeric(unclass(out$Race_black)),     c(1, 0, 0, 0, 0, 0, NA))
  expect_equal(as.numeric(unclass(out$Race_coloured)),  c(0, 1, 0, 0, 0, 0, NA))
  expect_equal(as.numeric(unclass(out$Race_indian)),    c(0, 0, 1, 0, 0, 0, NA))
  expect_equal(as.numeric(unclass(out$Race_caucasian)), c(0, 0, 0, 1, 0, 0, NA))
  expect_equal(as.numeric(unclass(out$Race_other)),     c(0, 0, 0, 0, 1, 0, NA))
  expect_equal(as.numeric(unclass(out$Race_noanswer)),  c(0, 0, 0, 0, 0, 1, NA))
  # Options South Africa didn't offer are not created (padded 990 at merge).
  expect_false(any(c("Race_asian", "Race_latino") %in% names(out)))
})
