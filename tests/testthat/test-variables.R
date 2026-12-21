# Tests for the config/variables.R registry (loaded by helper-setup.R).

test_that("every registry entry has a valid type and no column is listed twice", {
  types <- vapply(MERGE_VARIABLES, `[[`, character(1), "type")
  expect_true(all(types %in% VARIABLE_TYPES))
  expect_false(any(duplicated(names(MERGE_VARIABLES))))
})

test_that("value labels are only attached to numeric/binary columns, and every binary column is labelled 0/1", {
  labelled_cols <- names(registry_labels())
  expect_true(all(labelled_cols %in% registry_columns(c("numeric", "binary"))))
  binary_cols <- registry_columns("binary")
  expect_true(all(binary_cols %in% labelled_cols))
  for (col in binary_cols) expect_equal(unname(registry_labels()[[col]]), c(0, 1), info = col)
})

test_that("no label set reuses a missing-value code (990/991/999) or has duplicate values/names", {
  for (col in names(registry_labels())) {
    labs <- registry_labels()[[col]]
    expect_false(any(labs %in% c(990, 991, 999)), info = col)
    expect_false(any(duplicated(labs)), info = col)
    expect_false(any(duplicated(names(labs))), info = col)
  }
})

test_that("no registry column is also swept in as a scale item by SCALE_PATTERNS", {
  overlap <- names(MERGE_VARIABLES)[vapply(names(MERGE_VARIABLES), function(col) {
    any(vapply(SCALE_PATTERNS, function(p) grepl(p, col), logical(1)))
  }, logical(1))]
  expect_length(overlap, 0)
})

test_that("registry_columns keeps registry order and filters by type", {
  expect_equal(registry_columns()[1:2], c("id", "source_dataset"))
  expect_true(all(c("Gender_other", "Education_RS", "Condition") %in% registry_columns("text")))
  expect_false("Sex" %in% registry_columns("text"))
  expect_true(all(c("Sex", "Gender_v1", "Nationality") %in% registry_columns("categorical")))
})

test_that("registry_only_in restricts Condition to BRPT/CN, ConditionCH and Industry/Position flags to CN", {
  only_in <- registry_only_in()
  expect_setequal(only_in$Condition, c("BRPT_277273", "CN_277273"))
  expect_equal(only_in$ConditionCH, "CN_277273")
  expect_equal(only_in$Industry_SQ001, "CN_277273")
  expect_equal(only_in$Position_SQ005, "CN_277273")
  expect_null(only_in$Age)
})

test_that("Race_other and Religion_other are registered as 0/1 flags (03_merge.R converts their free text)", {
  expect_true(all(c("Race_other", "Race_brown", "Race_coloured", "Religion_other") %in% registry_columns("binary")))
})
