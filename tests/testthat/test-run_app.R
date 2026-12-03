test_that("run_app validates arguments, labels, and creates a valid shiny.appobj", {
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

  expect_identical(unname(.tc_basal_choices("en")), c("MS", "B5", "N6", "WPM", "DKW"))
  expect_identical(unname(.tc_basal_choices("tr")), c("MS", "B5", "N6", "WPM", "DKW"))
  expect_true(grepl("0.22 um", .tc_pretty_steril("filter_0.22um", "tr"), fixed = TRUE))
  expect_true(grepl("su", .tc_pretty_solvent("1N_NaOH_then_water", "tr"), fixed = TRUE))

  skip_if_not_installed("shiny")
  app <- .tc_create_shiny_app()
  expect_s3_class(app, "shiny.appobj")
  expect_true(is.function(app$httpHandler))
  expect_true(is.function(app$serverFuncSource))
  srv <- app$serverFuncSource()
  expect_true(is.function(srv))
})

test_that("run_app server reactives handle NA inputs, hydrate feedback, LP charge, EN/TR switch, and downloads", {
  skip_if_not_installed("shiny")
  app <- .tc_create_shiny_app()

  shiny::testServer(app, {
    session$setInputs(
      app_lang = "en",
      basal_base = "B5",
      basal_strength = 1,
      basal_volume = 1,
      basal_sucrose = 30,
      basal_plot_scope = "macro",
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

    # B5 has MnSO4_H2O (not MnSO4_4H2O), so swap_mn is skipped cleanly and reported in UI
    rec <- active_recipe()
    expect_equal(nrow(rec$hydrate_swaps), 1L)
    expect_equal(rec$hydrate_swaps$from_salt[[1L]], "CaCl2_2H2O")
    hyd_html <- as.character(output$hydrate_status_ui$html)
    expect_true(grepl("CaCl2_anhydrous", hyd_html, fixed = TRUE))
    expect_true(grepl("MnSO4.4H2O", hyd_html, fixed = TRUE))

    # Active context bar and KPI cards render cleanly
    ctx_html <- as.character(output$active_ctx_bar$html)
    expect_true(grepl("B5", ctx_html, fixed = TRUE))
    expect_true(grepl("GA3_free", ctx_html, fixed = TRUE))
    kpi_html <- as.character(output$basal_kpi_ui$html)
    expect_true(grepl("26.76 mM", kpi_html, fixed = TRUE))

    # Electroneutral LP target badge & exact status KPI
    badge_html <- as.character(output$lp_charge_badge_ui$html)
    expect_true(grepl("0.00 mEq/L", badge_html, fixed = TRUE))
    lp_kpi_html <- as.character(output$lp_kpi_ui$html)
    expect_true(grepl("EXACT", lp_kpi_html, fixed = TRUE))

    # Unbalanced LP target triggers warning badge and infeasible guidance banner
    session$setInputs(lp_Cl = 0)
    unbal_html <- as.character(output$lp_charge_badge_ui$html)
    expect_true(grepl("Na_Cl", unbal_html, fixed = TRUE))
    infeas_html <- as.character(output$lp_infeas_alert_ui$html)
    expect_true(grepl("Na_Cl", infeas_html, fixed = TRUE))

    # One-click preset loader triggers without error
    expect_no_error(session$setInputs(lp_load_basal = 1))

    # EN methods output
    en_txt <- output$methods_text_out
    expect_true(grepl("Gamborg et al., 1968", en_txt, fixed = TRUE))

    # Switch to Turkish and verify localized KPI, tables, and methods output
    session$setInputs(app_lang = "tr", lp_Cl = 4.75)
    expect_true(grepl("Toplam Azot", as.character(output$basal_kpi_ui$html), fixed = TRUE))
    expect_true(grepl("besin ortam", output$methods_text_out, fixed = TRUE))
    expect_true(grepl("Tart", as.character(output$stock_weighing_table), fixed = TRUE))

    # All three downloads produce valid non-empty content
    md_path <- output$dl_bench_md
    csv_path <- output$dl_bench_csv
    txt_path <- output$dl_methods_txt
    expect_true(file.exists(md_path))
    expect_true(file.exists(csv_path))
    expect_true(file.exists(txt_path))
    expect_true(any(grepl("# tcmedium bench sheet", readLines(md_path), fixed = TRUE)))
    expect_true(any(grepl("bottle_notes", readLines(csv_path), fixed = TRUE)))
    expect_true(any(grepl("Gamborg", readLines(txt_path), fixed = TRUE)))
  })
})
