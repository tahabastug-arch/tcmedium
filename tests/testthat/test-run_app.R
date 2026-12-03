test_that("run_app validates arguments and creates a valid shiny.appobj", {
  expect_error(run_app(launch.browser = "yes"))
  expect_error(run_app(launch.browser = NA))

  expect_equal(.tc_safe_num(NA_real_, 10), 10)
  expect_equal(.tc_safe_num(NULL, 10), 10)
  expect_equal(.tc_safe_num(-5, 10), 10)
  expect_equal(.tc_safe_num(0, 10, allow_zero = TRUE), 0)

  lbl_en <- .tc_app_labels("en")
  lbl_tr <- .tc_app_labels("tr")
  expect_identical(sort(names(lbl_en)), sort(names(lbl_tr)))
  expect_true(all(nzchar(unlist(lbl_en))))
  expect_true(all(nzchar(unlist(lbl_tr))))
  expect_false(any(grepl("besiyeri", unlist(lbl_tr), ignore.case = TRUE)))

  skip_if_not_installed("shiny")
  app <- .tc_create_shiny_app()
  expect_s3_class(app, "shiny.appobj")
  expect_true(is.function(app$httpHandler))
  expect_true(is.function(app$serverFuncSource))
  srv <- app$serverFuncSource()
  expect_true(is.function(srv))
})

test_that("run_app server reactives handle NA inputs, hydrate guard, EN/TR switch, and downloads", {
  skip_if_not_installed("shiny")
  app <- .tc_create_shiny_app()

  shiny::testServer(app, {
    session$setInputs(
      app_lang = "en",
      basal_base = "B5",
      basal_strength = 1,
      basal_volume = 1,
      basal_sucrose = 30,
      swap_mn = TRUE,
      swap_ca = TRUE,
      swap_mg = FALSE,
      pgr_id = "GA3_free",
      pgr_val = 1,
      pgr_unit = "mg/L",
      pgr_include = TRUE,
      sf_macro = NA_real_,
      sf_iron = NA_real_,
      sf_micro = NA_real_,
      sf_vitamin = NA_real_,
      stock_vol_ml = NA_real_,
      split_incompat = TRUE,
      lp_NO3 = 40, lp_NH4 = 20, lp_K = 20, lp_Ca = 3,
      lp_Mg = 1.5, lp_SO4 = 1.5, lp_H2PO4 = 1.25, lp_Cl = 4.75, lp_Na = 0,
      lp_mode = "exact", lp_balance = "none", lp_objective = "min_mass",
      methods_src = "recipe", methods_digits = 2
    )

    # Cleared NA numeric inputs fall back safely without throwing errors
    plan <- active_plan()
    expect_s3_class(plan, "tc_stock_plan")
    expect_equal(plan$stock_factors[["macro"]], 10)
    expect_equal(plan$stock_volume_ml, 1000)

    # B5 has MnSO4_H2O (not MnSO4_4H2O), so swap_mn is ignored cleanly
    rec <- active_recipe()
    expect_equal(nrow(rec$hydrate_swaps), 1L)
    expect_equal(rec$hydrate_swaps$from_salt[[1L]], "CaCl2_2H2O")

    # EN methods output
    en_txt <- output$methods_text_out
    expect_true(grepl("Gamborg et al., 1968", en_txt, fixed = TRUE))

    # Switch to Turkish and verify localized summary + methods output
    session$setInputs(app_lang = "tr")
    expect_true(grepl("Toplam N:", output$basal_summary_txt, fixed = TRUE))
    expect_true(grepl("Durum: exact", output$lp_status_txt, fixed = TRUE))
    expect_true(grepl("besin ortam", output$methods_text_out, fixed = TRUE))

    # Bench sheet downloads produce valid non-empty content
    md_path <- output$dl_bench_md
    csv_path <- output$dl_bench_csv
    expect_true(file.exists(md_path))
    expect_true(file.exists(csv_path))
    expect_true(any(grepl("# tcmedium bench sheet", readLines(md_path), fixed = TRUE)))
    expect_true(any(grepl("bottle_notes", readLines(csv_path), fixed = TRUE)))
  })
})
