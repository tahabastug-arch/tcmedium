test_that("default macro LP salt pool contains exactly 14 macro-only salts", {
  pool <- tcmedium:::.tc_default_macro_lp_salts()
  salts <- tcmedium:::.tc_salts
  expect_length(pool, 14L)
  expect_equal(length(unique(pool)), 14L)
  expect_true(all(pool %in% salts$salt_id))

  roles <- salts$role[match(pool, salts$salt_id)]
  expect_true(all(roles == "macro"))
  expect_false(any(roles %in% c("micro", "iron_chelate")))
})

test_that("internal sysdata tables have verified Phase 1 dimensions", {
  expect_equal(nrow(tcmedium:::.tc_salts), 30L)
  expect_equal(nrow(tcmedium:::.tc_pgrs), 23L)
  expect_equal(nrow(tcmedium:::.tc_media), 87L)
  expect_equal(nrow(tcmedium:::.tc_refs), 10L)
})

test_that("closed salt-dissociation electroneutrality holds for every salt and all 5 media", {
  salts <- tcmedium:::.tc_salts
  for (sid in salts$salt_id) {
    m <- tcmedium:::.tc_dissociation_metrics(sid, 1.0)
    expect_lt(abs(m$charge_balance_mEq_l), 1e-12)
  }

  for (med in c("MS", "B5", "N6", "WPM", "DKW")) {
    rec <- medium_recipe(med)
    pf <- salt_to_ions(rec, include_micro_counterions = TRUE)
    pm <- salt_to_ions(rec, include_micro_counterions = FALSE)
    expect_lt(abs(pf$summary_metrics$charge_balance_mEq_l), 1e-12)
    expect_lt(abs(pm$summary_metrics$charge_balance_mEq_l), 1e-12)
  }
})
