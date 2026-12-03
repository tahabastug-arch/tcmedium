test_that("generate_methods_text works for tc_recipe in EN and TR with hydrates, PGRs, and sucrose", {
  ms <- suppressMessages(
    medium_recipe(
      "MS",
      volume_l = 1,
      strength = 1,
      hydrates = c(MnSO4_4H2O = "MnSO4_H2O", CaCl2_2H2O = "CaCl2_anhydrous"),
      pgrs = data.frame(
        compound_id = c("BAP_free", "GA3_free"),
        value = c(1, 0.5),
        unit = c("mg/L", "mg/L"),
        stringsAsFactors = FALSE
      ),
      sucrose_g_l = 30
    )
  )

  en <- generate_methods_text(ms, lang = "en", digits = 2)
  tr <- generate_methods_text(ms, lang = "tr", digits = 2)

  expect_type(en, "character")
  expect_length(en, 1L)
  expect_true(nzchar(en))
  expect_true(grepl("Murashige & Skoog, 1962", en, fixed = TRUE))
  expect_false(grepl("((", en, fixed = TRUE))
  expect_false(grepl("))", en, fixed = TRUE))
  expect_true(grepl("MnSO4_4H2O", en, fixed = TRUE))
  expect_true(grepl("MnSO4_H2O", en, fixed = TRUE))
  expect_true(grepl("molar invariance", en, fixed = TRUE))
  expect_true(grepl("30.00 g/L", en, fixed = TRUE))
  expect_true(grepl("60.02 mM", en, fixed = TRUE))
  expect_true(grepl("0.22 um", en, fixed = TRUE))
  expect_true(grepl("uM", en, fixed = TRUE))
  expect_false(grepl("Inf|NaN|\\bNA\\b", en))

  expect_type(tr, "character")
  expect_length(tr, 1L)
  expect_true(nzchar(tr))
  expect_true(grepl("Murashige & Skoog, 1962", tr, fixed = TRUE))
  expect_false(grepl("((", tr, fixed = TRUE))
  expect_false(grepl("))", tr, fixed = TRUE))
  expect_true(grepl("besin ortam", tr, fixed = TRUE))
  expect_false(grepl("besiyeri", tr, ignore.case = TRUE))
  expect_true(grepl("MnSO4_H2O", tr, fixed = TRUE))
  expect_true(grepl("30.00 g/L", tr, fixed = TRUE))
  expect_true(grepl("60.02 mM", tr, fixed = TRUE))
  expect_true(grepl("0.22 um", tr, fixed = TRUE))
  expect_false(grepl("Inf|NaN|\\bNA\\b", tr))
})

test_that("generate_methods_text handles NH4+ = 0 without Inf or NaN", {
  rec_no3 <- medium_recipe(
    base = NULL,
    custom_salts = c(KNO3 = 1011.03, KH2PO4 = 136.086),
    sucrose_g_l = 0
  )
  prof_no3 <- salt_to_ions(rec_no3)

  for (obj in list(rec_no3, prof_no3)) {
    en <- generate_methods_text(obj, lang = "en")
    tr <- generate_methods_text(obj, lang = "tr")
    expect_false(grepl("Inf|NaN", en))
    expect_false(grepl("Inf|NaN", tr))
    expect_true(grepl("solely as nitrate", en, fixed = TRUE))
    expect_true(grepl("yaln\u0131zca nitrat", tr, fixed = TRUE))
  }
})

test_that("generate_methods_text works for tc_ion_profile, tc_lp_solution, and tc_stock_plan", {
  prof_b5 <- salt_to_ions(medium_recipe("B5"))
  en_p <- generate_methods_text(prof_b5, lang = "en")
  tr_p <- generate_methods_text(prof_b5, lang = "tr")
  expect_true(grepl("Gamborg et al., 1968", en_p, fixed = TRUE))
  expect_true(grepl("26.76 mM", en_p, fixed = TRUE))
  expect_true(grepl("Gamborg et al., 1968", tr_p, fixed = TRUE))
  expect_true(grepl("26.76 mM", tr_p, fixed = TRUE))

  target <- c(
    NO3 = 40, NH4 = 20, K = 20, Ca = 3,
    Mg = 1.5, SO4 = 1.5, H2PO4 = 1.25, Cl = 4.75
  )
  sol <- solve_ion_recipe(target, mode = "exact")
  en_lp <- generate_methods_text(sol, lang = "en")
  tr_lp <- generate_methods_text(sol, lang = "tr")
  expect_true(grepl("exact", en_lp, fixed = TRUE))
  expect_true(grepl("lpSolve", en_lp, fixed = TRUE))
  expect_true(grepl("60.00 mM", en_lp, fixed = TRUE))
  expect_false(grepl("((", en_lp, fixed = TRUE))
  expect_false(grepl("))", en_lp, fixed = TRUE))
  expect_true(grepl("exact", tr_lp, fixed = TRUE))
  expect_true(grepl("60.00 mM", tr_lp, fixed = TRUE))
  expect_false(grepl("((", tr_lp, fixed = TRUE))
  expect_false(grepl("))", tr_lp, fixed = TRUE))

  sol_inf <- solve_ion_recipe(c(NO3 = 20, K = 10), mode = "exact")
  en_inf <- generate_methods_text(sol_inf, lang = "en")
  tr_inf <- generate_methods_text(sol_inf, lang = "tr")
  expect_true(grepl("infeasible", en_inf, fixed = TRUE))
  expect_false(grepl(".,", en_inf, fixed = TRUE))
  expect_true(grepl("infeasible", tr_inf, fixed = TRUE))
  expect_false(grepl("((", tr_inf, fixed = TRUE))
  expect_false(grepl("))", tr_inf, fixed = TRUE))

  dkw <- medium_recipe(
    "DKW",
    pgrs = c(GA3_free = 1),
    sucrose_g_l = 30
  )
  plan <- suppressWarnings(stock_plan(dkw, stock_factors = c(macro = 40)))
  en_sp <- generate_methods_text(plan, lang = "en")
  tr_sp <- generate_methods_text(plan, lang = "tr")
  expect_true(grepl("Driver & Kuniyuki, 1984", en_sp, fixed = TRUE))
  expect_true(grepl("Macro_A_Ca", en_sp, fixed = TRUE))
  expect_true(grepl("0.22 um", en_sp, fixed = TRUE))
  expect_true(grepl("GA3_free", en_sp, fixed = TRUE))
  expect_true(grepl("70%", en_sp, fixed = TRUE))
  expect_true(grepl("Driver & Kuniyuki, 1984", tr_sp, fixed = TRUE))
  expect_true(grepl("Macro_A_Ca", tr_sp, fixed = TRUE))
  expect_true(grepl("0.22 um", tr_sp, fixed = TRUE))
  expect_true(grepl("GA3_free", tr_sp, fixed = TRUE))
  expect_true(grepl("%70", tr_sp, fixed = TRUE))
})

test_that("generate_methods_text validates unsupported classes and bad arguments", {
  ms <- medium_recipe("MS")
  expect_error(generate_methods_text(list(a = 1)))
  expect_error(generate_methods_text(ms, lang = "de"))
  expect_error(generate_methods_text(ms, digits = -1))
  expect_error(generate_methods_text(ms, digits = 2.5))
  expect_error(generate_methods_text(ms, digits = NA_real_))
})
