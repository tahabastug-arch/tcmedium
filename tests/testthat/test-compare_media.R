test_that("compare_media compares ions with 0-safe fold changes and metrics", {
  cmp <- compare_media("MS", "B5", by = "ions")
  expect_s3_class(cmp, "tc_comparison")
  expect_equal(cmp$label_a, "MS")
  expect_equal(cmp$label_b, "B5")
  expect_equal(nrow(cmp$table), 18L)
  expect_equal(
    cmp$table$diff_b_minus_a_mM,
    cmp$table$b_mM - cmp$table$a_mM,
    tolerance = 1e-12
  )

  # N6 omits Mo, Cu, Co -> fold_change from N6 to MS is Inf for Mo; N6 to N6 is 1
  cmp_n6_ms <- compare_media("N6", "MS", by = "ions")
  mo_row <- cmp_n6_ms$table[cmp_n6_ms$table$ion == "Mo", ]
  expect_equal(mo_row$a_mM, 0)
  expect_true(is.infinite(mo_row$fold_change_b_over_a))

  cmp_self <- compare_media("N6", "N6", by = "ions")
  mo_self <- cmp_self$table[cmp_self$table$ion == "Mo", ]
  expect_equal(mo_self$fold_change_b_over_a, 1)
})

test_that("compare_media by salts detects hydrate differences within same anhydrous_id", {
  cmp <- compare_media(medium_recipe("MS"), medium_recipe("B5"), by = "salts")
  expect_s3_class(cmp, "tc_comparison")
  mn4 <- cmp$table[cmp$table$component_id == "MnSO4_4H2O", ]
  mn1 <- cmp$table[cmp$table$component_id == "MnSO4_H2O", ]
  expect_true(grepl("MnSO4_H2O", mn4$hydrate_note, fixed = TRUE))
  expect_true(grepl("MnSO4_4H2O", mn1$hydrate_note, fixed = TRUE))
})

test_that("compare_media S3 methods and input validation work", {
  cmp <- compare_media("MS", "WPM", by = "salts")
  capture.output(expect_invisible(p <- print(cmp)))
  expect_identical(p, cmp)
  capture.output(expect_invisible(s <- summary(cmp)))
  expect_identical(s, cmp)
  df <- as.data.frame(cmp)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), nrow(cmp$table))

  expect_error(compare_media("INVALID", "MS"))
  expect_error(compare_media(123, "MS"))
  expect_error(compare_media("MS", "B5", by = "invalid"))
})
