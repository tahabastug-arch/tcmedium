test_that("medium_recipe constructs all 5 standard basal media accurately", {
  for (med in c("MS", "B5", "N6", "WPM", "DKW")) {
    rec <- medium_recipe(med)
    expect_s3_class(rec, "tc_recipe")
    expect_equal(rec$base, med)
    expect_equal(rec$volume_l, 1)
    expect_equal(rec$strength, 1)
    expect_gt(nrow(rec$components), 10L)
    expect_true(all(rec$components$mg_per_l > 0))
    expect_equal(
      rec$components$mmol_per_l,
      rec$components$mg_per_l / rec$components$mw_g_mol,
      tolerance = 1e-12
    )
    expect_equal(
      rec$components$mg_for_volume,
      rec$components$mg_per_l * rec$volume_l,
      tolerance = 1e-12
    )
  }

  b5 <- medium_recipe("B5")
  ms <- medium_recipe("MS")
  expect_true(grepl("Sequestrene 330 Fe", b5$metadata$b5_iron_note, fixed = TRUE))
  expect_true(is.na(ms$metadata$b5_iron_note))
})

test_that("strength scales base components only and volume scales mg_for_volume", {
  ms_full <- medium_recipe("MS", volume_l = 1, strength = 1)
  ms_half <- medium_recipe(
    "MS",
    volume_l = 2.5,
    strength = 0.5,
    pgrs = c(BAP_free = 1.0, "24D_free" = 0.5),
    sucrose_g_l = 30,
    custom_salts = c(KNO3 = 2000)
  )

  kno3_row <- ms_half$components[ms_half$components$component_id == "KNO3", ]
  expect_equal(kno3_row$mg_per_l, 2000)
  expect_equal(kno3_row$mg_for_volume, 5000)

  nh4_full <- ms_full$components$mg_per_l[ms_full$components$component_id == "NH4NO3"]
  nh4_half <- ms_half$components$mg_per_l[ms_half$components$component_id == "NH4NO3"]
  expect_equal(nh4_half, nh4_full * 0.5, tolerance = 1e-12)

  bap_row <- ms_half$components[ms_half$components$component_id == "BAP_free", ]
  expect_equal(bap_row$mg_per_l, 1.0)
  expect_equal(bap_row$mg_for_volume, 2.5)
  expect_equal(ms_half$sucrose_g_l, 30)
})

test_that("hydrate conversions change salt mass while preserving molar ion profile", {
  ms_orig <- medium_recipe("MS")
  ms_ca <- suppressMessages(
    medium_recipe("MS", hydrates = c(CaCl2_2H2O = "CaCl2_anhydrous"))
  )
  ms_mn <- suppressMessages(
    medium_recipe("MS", hydrates = c(MnSO4_4H2O = "MnSO4_H2O"))
  )

  ca_mg <- ms_ca$components$mg_per_l[ms_ca$components$component_id == "CaCl2_anhydrous"]
  expect_equal(ca_mg, 440 * 110.98 / 147.01, tolerance = 1e-6)
  expect_equal(nrow(ms_ca$hydrate_swaps), 1L)
  expect_false("CaCl2_2H2O" %in% ms_ca$components$component_id)

  mn_mg <- ms_mn$components$mg_per_l[ms_mn$components$component_id == "MnSO4_H2O"]
  expect_equal(mn_mg, 22.3 * 169.02 / 223.06, tolerance = 1e-6)
  expect_equal(nrow(ms_mn$hydrate_swaps), 1L)

  ions_orig <- salt_to_ions(ms_orig, include_micro_counterions = TRUE)$ions
  ions_ca <- salt_to_ions(ms_ca, include_micro_counterions = TRUE)$ions
  ions_mn <- salt_to_ions(ms_mn, include_micro_counterions = TRUE)$ions

  expect_equal(ions_ca$concentration_mM, ions_orig$concentration_mM, tolerance = 1e-6)
  expect_equal(ions_mn$concentration_mM, ions_orig$concentration_mM, tolerance = 1e-6)

  expect_error(
    medium_recipe("MS", hydrates = c(CaCl2_2H2O = "MgSO4_7H2O")),
    "anhydrous"
  )
})

test_that("pgrs data.frame converts uM and mM accurately and custom_salts works", {
  pgr_df <- data.frame(
    compound_id = c("IBA_K", "GA3_free"),
    value = c(5, 1),
    unit = c("uM", "mg/L"),
    stringsAsFactors = FALSE
  )
  rec <- medium_recipe("MS", pgrs = pgr_df, custom_salts = c(KH2PO4 = 0))
  expect_false("KH2PO4" %in% rec$components$component_id)

  expected_iba_mg <- pgr_convert("IBA_K", 5, from = "uM", to = "mg/L")$table$mg_per_l[[1L]]
  actual_iba_mg <- rec$components$mg_per_l[rec$components$component_id == "IBA_K"]
  expect_equal(actual_iba_mg, expected_iba_mg, tolerance = 1e-10)

  custom_only <- medium_recipe(base = NULL, custom_salts = c(KNO3 = 1000, KH2PO4 = 100))
  expect_equal(custom_only$base, "custom")
  expect_equal(nrow(custom_only$components), 2L)
})

test_that("medium_recipe S3 methods and input validation behave properly", {
  rec <- medium_recipe("MS", sucrose_g_l = 30)
  capture.output(expect_invisible(out_p <- print(rec)))
  expect_identical(out_p, rec)
  capture.output(expect_invisible(out_s <- summary(rec)))
  expect_identical(out_s, rec)
  df <- as.data.frame(rec)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), nrow(rec$components))

  expect_error(medium_recipe(base = NULL))
  expect_error(medium_recipe(base = "INVALID"))
  expect_error(medium_recipe("MS", volume_l = -1))
  expect_error(medium_recipe("MS", strength = 0))
  expect_error(medium_recipe("MS", sucrose_g_l = -5))
  expect_error(medium_recipe("MS", custom_salts = c(FAKE_SALT = 10)))
  expect_error(medium_recipe("MS", pgrs = c(BAP_free = -1)))
})
