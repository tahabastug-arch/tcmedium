test_that("stock_plan strictly separates macro_Ca and macro_SO4_PO4 across all 5 media", {
  salts <- tcmedium:::.tc_salts
  ca_salts <- salts$salt_id[salts$stock_compat_group == "macro_Ca"]
  so4_po4_salts <- salts$salt_id[salts$stock_compat_group == "macro_SO4_PO4"]

  for (med in c("MS", "B5", "N6", "WPM", "DKW")) {
    plan <- stock_plan(medium_recipe(med), split_incompatible = TRUE)
    expect_s3_class(plan, "tc_stock_plan")

    wt <- plan$weighing_table
    ca_bottles <- unique(wt$bottle_id[wt$component_id %in% ca_salts])
    so4_bottles <- unique(wt$bottle_id[wt$component_id %in% so4_po4_salts])
    expect_length(intersect(ca_bottles, so4_bottles), 0L)
    expect_equal(ca_bottles, "Macro_A_Ca")
    expect_equal(so4_bottles, "Macro_B_SO4_PO4")

    iron_row <- plan$bottles[plan$bottles$bottle_id == "Iron_Chelate", ]
    expect_true(iron_row$light_protected)
    expect_true(grepl("amber", iron_row$storage, ignore.case = TRUE))
    expect_true(plan$iron_check$balanced)
  }

  expect_warning(
    plan_comb <- stock_plan(medium_recipe("MS"), split_incompatible = FALSE),
    "CaSO4"
  )
  expect_true(any(grepl("CaSO4", plan_comb$warnings, fixed = TRUE)))
})

test_that("stock_plan checks 1:1 Fe:EDTA balance and chelation instructions", {
  rec_unbal <- medium_recipe("MS", custom_salts = c(Na2EDTA_2H2O = 10))
  expect_warning(
    plan_unbal <- stock_plan(rec_unbal),
    "Fe:EDTA"
  )
  expect_false(plan_unbal$iron_check$balanced)

  rec_fena <- medium_recipe(
    "MS",
    custom_salts = c(FeSO4_7H2O = 0, Na2EDTA_2H2O = 0, FeNaEDTA_anhydrous = 36.705)
  )
  plan_fena <- stock_plan(rec_fena)
  expect_true(plan_fena$iron_check$balanced)
  expect_true(grepl("pre-chelated", plan_fena$iron_check$note, ignore.case = TRUE))
})

test_that("70 percent solubility safety check passes 100x MS and warns on 120x MS and 50x DKW", {
  # Scenario 1: 100x MS negative control (KNO3 = 190 g/L <= 221.2 g/L = 70% of 316 g/L)
  expect_no_warning(
    plan_ms100 <- stock_plan(medium_recipe("MS"), stock_factors = c(macro = 100))
  )
  kno3_100 <- plan_ms100$weighing_table[plan_ms100$weighing_table$component_id == "KNO3", ]
  expect_equal(kno3_100$pct_of_solubility, 100 * 190 / 316, tolerance = 1e-4)
  expect_equal(kno3_100$solubility_status, "OK")
  c_bot_100 <- plan_ms100$bottles[plan_ms100$bottles$bottle_id == "Macro_C_N_neutral", ]
  expect_true(c_bot_100$solubility_ok)

  # Scenario 2: 120x MS KNO3 exceeds 70% (228 g/L > 221.2 g/L), recommends 116x
  expect_warning(
    plan_ms120 <- stock_plan(medium_recipe("MS"), stock_factors = c(macro = 120)),
    "KNO3.*116x"
  )
  kno3_120 <- plan_ms120$weighing_table[plan_ms120$weighing_table$component_id == "KNO3", ]
  expect_equal(kno3_120$solubility_status, "EXCEEDS_SAFE_LIMIT")
  expect_equal(floor(kno3_120$max_safe_factor_x), 116)
  c_bot_120 <- plan_ms120$bottles[plan_ms120$bottles$bottle_id == "Macro_C_N_neutral", ]
  expect_false(c_bot_120$solubility_ok)

  # Scenario 3: 50x DKW K2SO4 exceeds 70% (77.95 g/L > 77.70 g/L), recommends 49x
  expect_warning(
    plan_dkw50 <- stock_plan(medium_recipe("DKW"), stock_factors = c(macro = 50)),
    "K2SO4.*49x"
  )
  k2so4_50 <- plan_dkw50$weighing_table[plan_dkw50$weighing_table$component_id == "K2SO4", ]
  expect_equal(k2so4_50$solubility_status, "EXCEEDS_SAFE_LIMIT")
  expect_equal(floor(k2so4_50$max_safe_factor_x), 49)
  b_bot_50 <- plan_dkw50$bottles[plan_dkw50$bottles$bottle_id == "Macro_B_SO4_PO4", ]
  expect_false(b_bot_50$solubility_ok)
})

test_that("filter_0.22um and partial_loss components move to post_autoclave block", {
  rec <- medium_recipe("MS", pgrs = c(BAP_free = 1.0, GA3_free = 0.5, IAA_free = 0.2))
  plan <- stock_plan(rec)

  expect_true(all(c("GA3_free", "IAA_free", "thiamine_HCl") %in% plan$post_autoclave$component_id))
  expect_false(any(c("GA3_free", "IAA_free", "thiamine_HCl") %in% plan$weighing_table$component_id))

  expect_true("BAP_free" %in% plan$weighing_table$component_id)
  expect_false("BAP_free" %in% plan$post_autoclave$component_id)

  ga3_row <- plan$post_autoclave[plan$post_autoclave$component_id == "GA3_free", ]
  expect_equal(ga3_row$sterilization, "filter_0.22um")
  expect_equal(ga3_row$aliquot_ul_for_recipe, 500, tolerance = 1e-8)
})

test_that("export_bench_sheet renders markdown, csv, and text and S3 methods work", {
  rec <- medium_recipe("MS", pgrs = c(GA3_free = 1.0))
  plan <- stock_plan(rec)

  md <- export_bench_sheet(plan, format = "markdown", include_notes = TRUE)
  expect_type(md, "character")
  expect_length(md, 1L)
  expect_true(grepl("## Stock bottles", md, fixed = TRUE))
  expect_true(grepl("## Post-autoclave additions", md, fixed = TRUE))
  expect_true(grepl("0.22 um", md, fixed = TRUE))
  expect_true(grepl("common-ion", md, fixed = TRUE))

  md_no_notes <- export_bench_sheet(plan, format = "markdown", include_notes = FALSE)
  expect_false(grepl("## Notes", md_no_notes, fixed = TRUE))

  csv_txt <- export_bench_sheet(plan, format = "csv", include_notes = TRUE)
  parsed <- utils::read.csv(text = csv_txt, stringsAsFactors = FALSE)
  expect_equal(nrow(parsed), nrow(plan$weighing_table))
  expect_true("bottle_notes" %in% names(parsed))
  expect_true(any(grepl("amber", parsed$bottle_notes, ignore.case = TRUE)))

  csv_no_notes <- export_bench_sheet(plan, format = "csv", include_notes = FALSE)
  parsed_no_notes <- utils::read.csv(text = csv_no_notes, stringsAsFactors = FALSE)
  expect_equal(nrow(parsed_no_notes), nrow(plan$weighing_table))
  expect_false("bottle_notes" %in% names(parsed_no_notes))

  txt <- export_bench_sheet(plan, format = "text", include_notes = TRUE)
  expect_true(grepl("Weighing table:", txt, fixed = TRUE))
  expect_true(grepl("Post-autoclave additions:", txt, fixed = TRUE))

  capture.output(expect_invisible(p <- print(plan)))
  expect_identical(p, plan)
  capture.output(expect_invisible(s <- summary(plan)))
  expect_identical(s, plan)
  expect_equal(nrow(as.data.frame(plan)), nrow(plan$weighing_table))

  expect_error(stock_plan("not_a_recipe"))
  expect_error(stock_plan(rec, solubility_safety = 1.2))
  expect_error(stock_plan(rec, stock_factors = c(unknown = 10)))
  expect_error(export_bench_sheet("not_a_plan"))
  expect_error(export_bench_sheet(plan, format = "html"))
})
