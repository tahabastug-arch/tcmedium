test_that("all 5 standard media match Phase 1 reference ion profiles within 0.02 mM", {
  macro_refs <- list(
    MS  = c(NO3 = 39.41, NH4 = 20.61, K = 20.04, Ca = 2.99, Mg = 1.50, SO4 = 1.50, H2PO4 = 1.25, Cl = 5.99, Na = 0.00),
    B5  = c(NO3 = 24.73, NH4 = 2.03,  K = 24.73, Ca = 1.02, Mg = 1.01, SO4 = 2.03, H2PO4 = 1.09, Cl = 2.04, Na = 1.09),
    N6  = c(NO3 = 27.99, NH4 = 7.01,  K = 30.93, Ca = 1.13, Mg = 0.75, SO4 = 4.25, H2PO4 = 2.94, Cl = 2.26, Na = 0.00),
    WPM = c(NO3 = 9.71,  NH4 = 5.00,  K = 12.61, Ca = 3.01, Mg = 1.50, SO4 = 7.18, H2PO4 = 1.25, Cl = 1.31, Na = 0.00),
    DKW = c(NO3 = 34.36, NH4 = 17.69, K = 19.84, Ca = 9.35, Mg = 3.00, SO4 = 11.95, H2PO4 = 1.95, Cl = 2.03, Na = 0.00)
  )
  full_refs <- list(
    MS  = c(NO3 = 39.41, SO4 = 1.73,  K = 20.05, Na = 0.20),
    B5  = c(NO3 = 24.73, SO4 = 2.19,  K = 24.73, Na = 1.29),
    N6  = c(NO3 = 27.99, SO4 = 4.38,  K = 30.94, Na = 0.20),
    WPM = c(NO3 = 9.71,  SO4 = 7.45,  K = 12.61, Na = 0.20),
    DKW = c(NO3 = 34.47, SO4 = 12.27, K = 19.84, Na = 0.25)
  )

  for (med in names(macro_refs)) {
    rec <- medium_recipe(med)
    pm <- salt_to_ions(rec, include_micro_counterions = FALSE)
    pf <- salt_to_ions(rec, include_micro_counterions = TRUE)

    expect_s3_class(pm, "tc_ion_profile")
    expect_s3_class(pf, "tc_ion_profile")

    m_vals <- stats::setNames(pm$ions$concentration_mM, pm$ions$ion)
    f_vals <- stats::setNames(pf$ions$concentration_mM, pf$ions$ion)

    for (ion in names(macro_refs[[med]])) {
      expect_equal(
        unname(m_vals[[ion]]),
        unname(macro_refs[[med]][[ion]]),
        tolerance = 0.02
      )
    }
    for (ion in names(full_refs[[med]])) {
      expect_equal(
        unname(f_vals[[ion]]),
        unname(full_refs[[med]][[ion]]),
        tolerance = 0.02
      )
    }

    expect_equal(
      pf$ions$total_mM - pf$ions$macro_only_mM,
      pf$ions$micro_iron_delta_mM,
      tolerance = 1e-12
    )
    expect_equal(pf$ions$concentration_mM, pf$ions$total_mM, tolerance = 1e-12)
    expect_equal(pm$ions$concentration_mM, pm$ions$macro_only_mM, tolerance = 1e-12)
  }
})

test_that("EDTA mg_per_l_element is NA_real_ and other 17 ions are finite", {
  pf <- salt_to_ions(medium_recipe("MS"), include_micro_counterions = TRUE)
  edta_val <- pf$ions$mg_per_l_element[pf$ions$ion == "EDTA"]
  other_vals <- pf$ions$mg_per_l_element[pf$ions$ion != "EDTA"]
  expect_true(is.na(edta_val))
  expect_true(all(is.finite(other_vals)))
})

test_that("NO3/NH4 ratio, sucrose osmolarity, and Fe-EDTA closed speciation are exact", {
  p_no3_only <- salt_to_ions(c(KNO3 = 1011.03), include_micro_counterions = FALSE)
  expect_true(is.infinite(p_no3_only$summary_metrics$no3_nh4_ratio))

  p_no_n <- salt_to_ions(c(CaCl2_2H2O = 147.01), include_micro_counterions = FALSE)
  expect_true(is.na(p_no_n$summary_metrics$no3_nh4_ratio))

  p_no_suc <- salt_to_ions(medium_recipe("MS", sucrose_g_l = NULL))
  expect_true(is.na(p_no_suc$summary_metrics$sucrose_osmolarity_mOsm_l))
  expect_true(is.na(p_no_suc$summary_metrics$total_ideal_osmolarity_mOsm_l))
  expect_true(is.finite(p_no_suc$summary_metrics$ionic_osmolarity_mOsm_l))

  p_suc <- salt_to_ions(medium_recipe("MS", sucrose_g_l = 30))
  expect_equal(
    p_suc$summary_metrics$sucrose_osmolarity_mOsm_l,
    (30 / 342.30) * 1000,
    tolerance = 1e-10
  )
  expect_equal(
    p_suc$summary_metrics$total_ideal_osmolarity_mOsm_l,
    p_suc$summary_metrics$ionic_osmolarity_mOsm_l +
      p_suc$summary_metrics$sucrose_osmolarity_mOsm_l,
    tolerance = 1e-10
  )

  # 1 mM FeNaEDTA_anhydrous -> Na+ (+1) + [Fe(EDTA)]- (-1): 2 mOsm/L, I = 1 mM
  p_fena <- salt_to_ions(c(FeNaEDTA_anhydrous = 367.05), include_micro_counterions = TRUE)
  expect_equal(p_fena$summary_metrics$ionic_osmolarity_mOsm_l, 2.0, tolerance = 1e-10)
  expect_equal(p_fena$summary_metrics$ionic_strength_mM, 1.0, tolerance = 1e-10)
  expect_lt(abs(p_fena$summary_metrics$charge_balance_mEq_l), 1e-12)

  # 1 mM FeSO4_7H2O + 1 mM Na2EDTA_2H2O -> 5 mOsm/L, I = 7 mM
  p_pair <- salt_to_ions(
    c(FeSO4_7H2O = 278.02, Na2EDTA_2H2O = 372.24),
    include_micro_counterions = TRUE
  )
  expect_equal(p_pair$summary_metrics$ionic_osmolarity_mOsm_l, 5.0, tolerance = 1e-10)
  expect_equal(p_pair$summary_metrics$ionic_strength_mM, 7.0, tolerance = 1e-10)
  expect_lt(abs(p_pair$summary_metrics$charge_balance_mEq_l), 1e-12)
})

test_that("salt_to_ions S3 methods and input validation work", {
  pf <- salt_to_ions(medium_recipe("MS"))
  capture.output(expect_invisible(out_p <- print(pf)))
  expect_identical(out_p, pf)
  txt <- capture.output(out_s <- summary(pf))
  expect_identical(out_s, pf)
  expect_true(any(grepl("closed salt-dissociation", txt, fixed = TRUE)))
  expect_true(any(grepl("van't Hoff", txt, fixed = TRUE)))
  df <- as.data.frame(pf)
  expect_equal(nrow(df), 18L)

  expect_error(salt_to_ions(c(NO_SUCH_SALT = 100)))
  expect_error(salt_to_ions(c(KNO3 = -5)))
  expect_error(salt_to_ions(medium_recipe("MS"), include_micro_counterions = NA))
})
