test_that("collect_dataset_tokens walks nested mk_group/mk_step structures and bare lists", {
  fake_steps <- list(
    mk_group("g1", steps = list(
      mk_step("s1", identity, datasets = c("A", "B")),
      mk_step("s2", identity, exclude = "C")
    )),
    list(name = "bare_step", fn = identity, datasets = "D") # e.g. short-duration/us_external filters
  )
  tokens <- collect_dataset_tokens(fake_steps)
  expect_setequal(tokens, c("A", "B", "C", "D"))
})

test_that("assert_datasets_exist warns when a token matches nothing", {
  expect_warning(
    assert_datasets_exist(c("A", "MISSING"), c("A_clean", "B_clean"), context = "unit-test", fixed = TRUE),
    "MISSING"
  )
})

test_that("assert_datasets_exist is silent when every token matches", {
  expect_no_warning(
    assert_datasets_exist(c("A", "B"), c("A_clean", "B_clean"), context = "unit-test", fixed = TRUE)
  )
})

test_that("assert_datasets_exist regex mode (fixed = FALSE) matches like .matches() in cleaning_functions.R", {
  expect_no_warning(
    assert_datasets_exist("^IT_AUTO$", c("IT_AUTO", "CN_277273"), context = "unit-test", fixed = FALSE)
  )
  expect_warning(
    assert_datasets_exist("^ZZ_AUTO$", c("IT_AUTO", "CN_277273"), context = "unit-test", fixed = FALSE),
    "ZZ_AUTO"
  )
})

test_that("real DATASETS groupings in config/paths.R are internally non-empty (sanity check)", {
  # Not a full coverage check (that needs real split/clean files) - just
  # guards against an empty/typo'd DATASETS list silently passing everything.
  for (key in c("brpt", "cn", "us", "cn_us_10_min", "pilot", "first_stage", "first_stage_brpt", "datasets_to_remove")) {
    expect_true(key %in% names(DATASETS), info = paste("DATASETS should have a", key, "entry"))
    expect_gt(length(DATASETS[[key]]), 0)
  }
})

test_that("assert_scale_checks_match warns when a check matches no column in a targeted dataset (require = 'each')", {
  checks <- tibble::tibble(
    name = c("IPIP", "MLQ"),
    pattern = c("^IPIP_\\d+$", "^MLQ_\\d+$"),
    datasets = list("BRPT_277273", c("BRPT_277273", "CN_277273"))
  )
  cols <- list(BRPT_277273 = c("Psy_CIPIP1", "MLQ_1"), CN_277273 = c("MLQ_1"))
  expect_warning(out <- assert_scale_checks_match(checks, cols, "unit-test", require = "each"), "IPIP -> BRPT_277273")
  expect_equal(out, "IPIP -> BRPT_277273")
})

test_that("assert_scale_checks_match with require = 'any' only warns when no targeted dataset matches", {
  checks <- tibble::tibble(
    name = c("DASS", "GHOST"),
    pattern = c("^DASS_\\d+$", "^GHOST_\\d+$"),
    datasets = list(c("SI_277273", "IT_277273"), c("SI_277273", "IT_277273"))
  )
  cols <- list(SI_277273 = "DASS_1", IT_277273 = "IT_1")
  expect_warning(out <- assert_scale_checks_match(checks, cols, "unit-test", require = "any"), "GHOST")
  expect_length(out, 1)
})

test_that("assert_scale_checks_match is silent when everything matches, and ignores datasets not in this run", {
  checks <- tibble::tibble(name = "CIPIP", pattern = "^Psy_CIPIP\\d+$", datasets = list(c("BRPT_277273", "NOT_IN_RUN")))
  expect_silent(assert_scale_checks_match(checks, list(BRPT_277273 = "Psy_CIPIP1"), "unit-test"))
  expect_silent(assert_scale_checks_match(checks, list(), "unit-test"))
})
