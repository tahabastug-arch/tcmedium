test_that("plot.tc_ion_profile works with base and ggplot2 engines", {
  prof_ms <- salt_to_ions(medium_recipe("MS"))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  mar_before <- graphics::par("mar")
  res_macro <- plot(prof_ms, include = "macro", engine = "base")
  expect_identical(res_macro, prof_ms)
  expect_equal(graphics::par("mar"), mar_before)
  res_all <- plot(prof_ms, include = "all", engine = "base")
  expect_identical(res_all, prof_ms)

  # Nitrate-only (NH4+ = 0) and N-free profiles do not fail or leak Inf/NaN
  prof_no3 <- salt_to_ions(c(KNO3 = 1011.03))
  expect_identical(plot(prof_no3, engine = "base"), prof_no3)
  prof_nfree <- salt_to_ions(c(KCl = 74.55))
  expect_identical(plot(prof_nfree, engine = "base"), prof_nfree)

  expect_error(plot(prof_ms, include = "invalid", engine = "base"))
  expect_error(plot(prof_ms, engine = "invalid"))

  skip_if_not_installed("ggplot2")
  p_macro <- plot(prof_ms, include = "macro", engine = "ggplot2")
  expect_s3_class(p_macro, "ggplot")
  expect_true(grepl("Total N =", p_macro$labels$subtitle, fixed = TRUE))
  expect_false(grepl("Inf|NaN", p_macro$labels$subtitle))

  p_no3 <- plot(prof_no3, engine = "ggplot2")
  expect_s3_class(p_no3, "ggplot")
  expect_true(grepl("NO3- only", p_no3$labels$subtitle, fixed = TRUE))
  expect_false(grepl("Inf|NaN", p_no3$labels$subtitle))

  p_auto <- plot(prof_ms, engine = "auto")
  expect_s3_class(p_auto, "ggplot")
})

test_that("plot.tc_lp_solution works for exact, approximate, and infeasible fits", {
  target <- c(
    NO3 = 40, NH4 = 20, K = 20, Ca = 3,
    Mg = 1.5, SO4 = 1.5, H2PO4 = 1.25, Cl = 4.75
  )
  sol_exact <- solve_ion_recipe(target, mode = "exact")
  sol_infeas <- solve_ion_recipe(c(NO3 = 20, K = 10), mode = "exact")
  sol_approx <- suppressWarnings(
    solve_ion_recipe(
      c(NO3 = 45, NH4 = 15, K = 20, Ca = 3, Mg = 1.5, SO4 = 1.5, H2PO4 = 1.25),
      allowed_salts = c("NH4NO3", "KNO3", "CaCl2_2H2O", "MgSO4_7H2O", "KH2PO4"),
      mode = "closest",
      balance_charge = "Na_Cl"
    )
  )

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_identical(plot(sol_exact, engine = "base"), sol_exact)
  expect_identical(plot(sol_approx, engine = "base"), sol_approx)
  expect_identical(plot(sol_infeas, engine = "base"), sol_infeas)
  expect_error(plot(sol_exact, engine = "bad"))

  skip_if_not_installed("ggplot2")
  p_exact <- plot(sol_exact, engine = "ggplot2")
  expect_s3_class(p_exact, "ggplot")
  expect_true(grepl("exact", p_exact$labels$subtitle, fixed = TRUE))

  p_infeas <- plot(sol_infeas, engine = "ggplot2")
  expect_s3_class(p_infeas, "ggplot")
  expect_true(grepl("infeasible", p_infeas$labels$subtitle, fixed = TRUE))
})

test_that("plot.tc_comparison supports diff, side_by_side, ions, and salts modes", {
  cmp_ions <- compare_media("MS", "B5", by = "ions")
  cmp_salts <- compare_media("MS", "WPM", by = "salts")
  cmp_same <- compare_media("MS", "MS", by = "ions")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_identical(plot(cmp_ions, type = "diff", engine = "base"), cmp_ions)
  expect_identical(plot(cmp_ions, type = "side_by_side", engine = "base"), cmp_ions)
  expect_identical(plot(cmp_ions, type = "diff", include = "all", engine = "base"), cmp_ions)
  expect_identical(plot(cmp_salts, type = "diff", engine = "base"), cmp_salts)
  expect_identical(plot(cmp_salts, type = "side_by_side", engine = "base"), cmp_salts)
  expect_identical(plot(cmp_same, type = "side_by_side", engine = "base"), cmp_same)

  expect_error(plot(cmp_ions, type = "bad", engine = "base"))
  expect_error(plot(cmp_ions, include = "bad", engine = "base"))
  expect_error(plot(cmp_ions, engine = "bad"))

  skip_if_not_installed("ggplot2")
  p_diff <- plot(cmp_ions, type = "diff", engine = "ggplot2")
  expect_s3_class(p_diff, "ggplot")
  p_side <- plot(cmp_ions, type = "side_by_side", engine = "ggplot2")
  expect_s3_class(p_side, "ggplot")
  p_salts <- plot(cmp_salts, type = "diff", engine = "ggplot2")
  expect_s3_class(p_salts, "ggplot")
  p_same <- plot(cmp_same, type = "side_by_side", engine = "ggplot2")
  expect_s3_class(p_same, "ggplot")
})
