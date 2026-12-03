# Validate common arguments for generate_methods_text().
.tc_validate_methods_args <- function(lang, digits) {
  lang <- .tc_choice(lang, c("en", "tr"), "lang")
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits) ||
      !is.finite(digits) || digits < 0 || digits > 8 ||
      digits != floor(digits)) {
    cli::cli_abort(
      "{.arg digits} must be a single non-negative integer between 0 and 8."
    )
  }
  list(lang = lang, digits = as.integer(digits))
}

# Format a scalar numeric value with fixed decimal places.
.tc_fmt_num <- function(x, digits = 2L) {
  sprintf(paste0("%.", as.integer(digits), "f"), as.numeric(x))
}

# Resolve primary citation string from internal .tc_refs for standard media.
.tc_base_reference <- function(base_name) {
  ref_map <- c(
    MS = "MS1962",
    B5 = "B5_1968",
    N6 = "N6_1975",
    WPM = "WPM1980",
    DKW = "DKW1984"
  )
  if (!is.character(base_name) || length(base_name) != 1L ||
      !base_name %in% names(ref_map)) {
    return(NA_character_)
  }
  rid <- ref_map[[base_name]]
  idx <- match(rid, .tc_refs$ref_id)
  if (is.na(idx)) {
    return(NA_character_)
  }
  raw <- .tc_refs$citation_short[[idx]]
  sub(" \\(([0-9]{4})\\)$", ", \\1", raw)
}

# Format nitrogen speciation phrase safely (never emits Inf or NaN).
.tc_nitrogen_phrase <- function(no3, nh4, total_n, lang, digits = 2L) {
  tn_txt <- .tc_fmt_num(total_n, digits)
  no3_txt <- .tc_fmt_num(no3, digits)
  nh4_txt <- .tc_fmt_num(nh4, digits)

  if (lang == "en") {
    if (!is.finite(total_n) || total_n <= 0) {
      return("total nitrogen concentration of 0 mM (nitrogen-free)")
    }
    if (is.finite(nh4) && nh4 > 0 && is.finite(no3) && no3 > 0) {
      ratio_txt <- .tc_fmt_num(no3 / nh4, digits)
      return(paste0(
        "total nitrogen concentration of ", tn_txt, " mM (",
        no3_txt, " mM NO3- and ", nh4_txt, " mM NH4+; NO3-/NH4+ molar ratio ",
        ratio_txt, ")"
      ))
    }
    if (is.finite(no3) && no3 > 0) {
      return(paste0(
        "total nitrogen concentration of ", tn_txt,
        " mM supplied solely as nitrate (NO3-, ", no3_txt,
        " mM; NH4+ absent)"
      ))
    }
    return(paste0(
      "total nitrogen concentration of ", tn_txt,
      " mM supplied solely as ammonium (NH4+, ", nh4_txt,
      " mM; NO3- absent)"
    ))
  }

  # Turkish (pure ASCII via Unicode escapes; uses "besin ortam\u0131" terminology)
  if (!is.finite(total_n) || total_n <= 0) {
    return("0 mM toplam azot (azotsuz form\u00fclasyon)")
  }
  if (is.finite(nh4) && nh4 > 0 && is.finite(no3) && no3 > 0) {
    ratio_txt <- .tc_fmt_num(no3 / nh4, digits)
    return(paste0(
      tn_txt, " mM toplam azot (", no3_txt, " mM NO3- ve ", nh4_txt,
      " mM NH4+; NO3-/NH4+ molar oran\u0131 ", ratio_txt, ")"
    ))
  }
  if (is.finite(no3) && no3 > 0) {
    return(paste0(
      tn_txt, " mM toplam azot (yaln\u0131zca nitrat, NO3-, formunda ",
      no3_txt, " mM; NH4+ bulunmamaktad\u0131r)"
    ))
  }
  paste0(
    tn_txt, " mM toplam azot (yaln\u0131zca amonyum, NH4+, formunda ",
    nh4_txt, " mM; NO3- bulunmamaktad\u0131r)"
  )
}

# Format PGR summary items with both mg/L and uM concentrations.
.tc_format_pgr_items <- function(comp_df, digits = 2L) {
  pgr_rows <- comp_df[comp_df$component_group == "pgr", , drop = FALSE]
  if (nrow(pgr_rows) == 0L) {
    return(character())
  }
  vapply(seq_len(nrow(pgr_rows)), function(i) {
    cid <- pgr_rows$component_id[[i]]
    pidx <- match(cid, .tc_pgrs$compound_id)
    cname <- if (!is.na(pidx)) .tc_pgrs$common_name[[pidx]] else cid
    mg_txt <- .tc_fmt_num(pgr_rows$mg_per_l[[i]], digits)
    um_txt <- .tc_fmt_num(pgr_rows$mmol_per_l[[i]] * 1000, digits)
    paste0(cname, " at ", mg_txt, " mg/L (", um_txt, " uM)")
  }, character(1))
}

.tc_format_pgr_items_tr <- function(comp_df, digits = 2L) {
  pgr_rows <- comp_df[comp_df$component_group == "pgr", , drop = FALSE]
  if (nrow(pgr_rows) == 0L) {
    return(character())
  }
  vapply(seq_len(nrow(pgr_rows)), function(i) {
    cid <- pgr_rows$component_id[[i]]
    pidx <- match(cid, .tc_pgrs$compound_id)
    cname <- if (!is.na(pidx)) .tc_pgrs$common_name[[pidx]] else cid
    mg_txt <- .tc_fmt_num(pgr_rows$mg_per_l[[i]], digits)
    um_txt <- .tc_fmt_num(pgr_rows$mmol_per_l[[i]] * 1000, digits)
    paste0(mg_txt, " mg/L (", um_txt, " uM) ", cname)
  }, character(1))
}

#' Generate publication-ready Materials and Methods text (EN/TR)
#'
#' @description
#' Generates reproducible, copy-ready Materials and Methods prose in English
#' (\code{"en"}) or Turkish (\code{"tr"}) directly from validated
#' \pkg{tcmedium} objects (\code{tc_recipe}, \code{tc_ion_profile},
#' \code{tc_lp_solution}, or \code{tc_stock_plan}). All numerical values,
#' primary literature citations, hydrate conversions, PGR concentrations,
#' ion-space metrics, LP residuals, and stock-sterilization rules are populated
#' directly from the object.
#'
#' @param x A \code{tc_recipe}, \code{tc_ion_profile}, \code{tc_lp_solution},
#'   or \code{tc_stock_plan} object.
#' @param lang Output language: \code{"en"} (English, default) or \code{"tr"}
#'   (Turkish).
#' @param digits Non-negative integer controlling decimal rounding (default
#'   \code{2L}).
#' @param ... Additional arguments (currently unused).
#'
#' @return A single character string (\code{character(1)}) suitable for
#'   inclusion in a manuscript Materials and Methods section.
#'
#' @examples
#' ms <- medium_recipe(
#'   "MS",
#'   hydrates = c(MnSO4_4H2O = "MnSO4_H2O"),
#'   sucrose_g_l = 30
#' )
#' cat(generate_methods_text(ms, lang = "en"), "\n")
#' cat(generate_methods_text(ms, lang = "tr"), "\n")
#'
#' @export
generate_methods_text <- function(x, lang = c("en", "tr"), digits = 2L, ...) {
  UseMethod("generate_methods_text")
}

#' @rdname generate_methods_text
#' @export
generate_methods_text.default <- function(x, lang = c("en", "tr"),
                                          digits = 2L, ...) {
  cls <- paste(class(x), collapse = "/")
  cli::cli_abort(c(
    "No {.fn generate_methods_text} method for object of class {.cls {cls}}.",
    "i" = "Supported classes: {.cls tc_recipe}, {.cls tc_ion_profile}, {.cls tc_lp_solution}, and {.cls tc_stock_plan}."
  ))
}

#' @rdname generate_methods_text
#' @export
generate_methods_text.tc_recipe <- function(x, lang = c("en", "tr"),
                                            digits = 2L, ...) {
  opts <- .tc_validate_methods_args(lang, digits)
  lang <- opts$lang
  digits <- opts$digits

  prof <- salt_to_ions(x, include_micro_counterions = TRUE)
  m <- prof$summary_metrics
  no3 <- prof$ions$concentration_mM[match("NO3", prof$ions$ion)]
  nh4 <- prof$ions$concentration_mM[match("NH4", prof$ions$ion)]
  ref_txt <- .tc_base_reference(x$base)

  vol_txt <- .tc_fmt_num(x$volume_l, digits)
  str_txt <- .tc_fmt_num(x$strength, digits)
  is_txt <- .tc_fmt_num(m$ionic_strength_mM, digits)
  iosm_txt <- .tc_fmt_num(m$ionic_osmolarity_mOsm_l, digits)
  n_phrase <- .tc_nitrogen_phrase(no3, nh4, m$total_N_mM, lang, digits)

  if (lang == "en") {
    if (identical(x$base, "custom")) {
      s1 <- paste0(
        "A custom mineral salt culture medium (final volume ", vol_txt,
        " L) was formulated."
      )
    } else {
      ref_part <- if (!is.na(ref_txt)) paste0(" (", ref_txt, ")") else ""
      str_part <- if (abs(x$strength - 1) < 1e-9) {
        "full-strength (1x)"
      } else {
        paste0(str_txt, "x-strength")
      }
      s1 <- paste0(
        "Cultures were maintained on ", str_part, " ", x$base,
        " basal medium", ref_part, " prepared to a final volume of ",
        vol_txt, " L."
      )
    }

    parts <- c(s1)

    if (nrow(x$hydrate_swaps) > 0L) {
      swaps <- vapply(seq_len(nrow(x$hydrate_swaps)), function(i) {
        paste0(
          x$hydrate_swaps$from_salt[[i]], " (",
          .tc_fmt_num(x$hydrate_swaps$old_mg_per_l[[i]], digits),
          " mg/L) replaced with ", x$hydrate_swaps$to_salt[[i]], " (",
          .tc_fmt_num(x$hydrate_swaps$new_mg_per_l[[i]], digits), " mg/L)"
        )
      }, character(1))
      parts <- c(parts, paste0(
        "Reagent hydrate substitutions were adjusted by exact molecular-weight ",
        "ratios to preserve molar invariance: ",
        paste(swaps, collapse = "; "), "."
      ))
    }

    pgr_items <- .tc_format_pgr_items(x$components, digits)
    if (length(pgr_items) > 0L) {
      parts <- c(parts, paste0(
        "The medium was supplemented with plant growth regulators (PGRs): ",
        paste(pgr_items, collapse = "; "), "."
      ))
    }

    if (!is.null(x$sucrose_g_l)) {
      if (x$sucrose_g_l > 0) {
        parts <- c(parts, paste0(
          "Sucrose was added at ", .tc_fmt_num(x$sucrose_g_l, digits), " g/L."
        ))
      } else {
        parts <- c(parts, "The medium was prepared sucrose-free (0 g/L sucrose).")
      }
    }

    osm_part <- if (!is.na(m$total_ideal_osmolarity_mOsm_l)) {
      paste0(
        "ionic osmolarity of ", iosm_txt, " mOsm/L (total ideal osmolarity ",
        .tc_fmt_num(m$total_ideal_osmolarity_mOsm_l, digits),
        " mOsm/L including sucrose)"
      )
    } else {
      paste0("ionic osmolarity of ", iosm_txt, " mOsm/L")
    }

    parts <- c(parts, paste0(
      "In ion space (including micro and iron-chelate counter-ions), the ",
      "formulation provided a ", n_phrase, ", an ionic strength of ",
      is_txt, " mM, and an ", osm_part, "."
    ))

    post_rows <- x$components[
      x$components$sterilization %in% c("filter_0.22um", "partial_loss"), ,
      drop = FALSE
    ]
    if (nrow(post_rows) > 0L) {
      pnames <- paste(post_rows$component_id, collapse = ", ")
      parts <- c(parts, paste0(
        "Heat-labile or filter-sterilized components (", pnames,
        ") were scheduled for post-autoclave addition through a 0.22 um ",
        "syringe filter into cooled (~50-55 C) medium."
      ))
    }

    parts <- c(parts, paste0(
      "All ion-space calculations and hydrate conversions were performed ",
      "reproducibly using the tcmedium R package."
    ))
    return(paste(parts, collapse = " "))
  }

  # Turkish output (pure ASCII Unicode escapes)
  if (identical(x$base, "custom")) {
    s1 <- paste0(
      "Son hacmi ", vol_txt, " L olacak bi\u00e7imde \u00f6zel bir mineral ",
      "tuz besin ortam\u0131 form\u00fcle edilmi\u015ftir."
    )
  } else {
    ref_part <- if (!is.na(ref_txt)) paste0(" (", ref_txt, ")") else ""
    str_part <- if (abs(x$strength - 1) < 1e-9) {
      "tam g\u00fc\u00e7te (1x)"
    } else {
      paste0(str_txt, "x g\u00fc\u00e7te")
    }
    s1 <- paste0(
      "K\u00fclt\u00fcrler, son hacmi ", vol_txt, " L olacak \u015fekilde ",
      str_part, " ", x$base, " bazal besin ortam\u0131", ref_part,
      " \u00fczerinde haz\u0131rlanm\u0131\u015ft\u0131r."
    )
  }

  parts <- c(s1)

  if (nrow(x$hydrate_swaps) > 0L) {
    swaps <- vapply(seq_len(nrow(x$hydrate_swaps)), function(i) {
      paste0(
        x$hydrate_swaps$from_salt[[i]], " (",
        .tc_fmt_num(x$hydrate_swaps$old_mg_per_l[[i]], digits),
        " mg/L) yerine ", x$hydrate_swaps$to_salt[[i]], " (",
        .tc_fmt_num(x$hydrate_swaps$new_mg_per_l[[i]], digits), " mg/L)"
      )
    }, character(1))
    parts <- c(parts, paste0(
      "Reaktif hidrat ikameleri molar iyon de\u011fi\u015fmezli\u011fi ",
      "korunarak molek\u00fcl a\u011f\u0131rl\u0131\u011f\u0131 oran\u0131na ",
      "g\u00f6re uyarlanm\u0131\u015ft\u0131r: ",
      paste(swaps, collapse = "; "), "."
    ))
  }

  pgr_items_tr <- .tc_format_pgr_items_tr(x$components, digits)
  if (length(pgr_items_tr) > 0L) {
    parts <- c(parts, paste0(
      "Besin ortam\u0131na bitki b\u00fcy\u00fcme d\u00fczenleyicisi (BBD) ",
      "olarak ", paste(pgr_items_tr, collapse = "; "),
      " ilave edilmi\u015ftir."
    ))
  }

  if (!is.null(x$sucrose_g_l)) {
    if (x$sucrose_g_l > 0) {
      parts <- c(parts, paste0(
        "Karbon kayna\u011f\u0131 olarak ",
        .tc_fmt_num(x$sucrose_g_l, digits),
        " g/L s\u00fckroz eklenmi\u015ftir."
      ))
    } else {
      parts <- c(parts, paste0(
        "Besin ortam\u0131 s\u00fckrozsuz (0 g/L s\u00fckroz) olarak ",
        "haz\u0131rlanm\u0131\u015ft\u0131r."
      ))
    }
  }

  osm_part <- if (!is.na(m$total_ideal_osmolarity_mOsm_l)) {
    paste0(
      iosm_txt, " mOsm/L iyonik ozmolarite (s\u00fckroz dahil toplam ideal ",
      "ozmolarite ", .tc_fmt_num(m$total_ideal_osmolarity_mOsm_l, digits),
      " mOsm/L)"
    )
  } else {
    paste0(iosm_txt, " mOsm/L iyonik ozmolarite")
  }

  parts <- c(parts, paste0(
    "\u0130yon uzay\u0131nda (mikro ve demir-\u015felat kar\u015f\u0131 ",
    "iyonlar\u0131 dahil) form\u00fclasyon ", n_phrase, ", ", is_txt,
    " mM iyonik g\u00fc\u00e7 ve ", osm_part, " sa\u011flam\u0131\u015ft\u0131r."
  ))

  post_rows <- x$components[
    x$components$sterilization %in% c("filter_0.22um", "partial_loss"), ,
    drop = FALSE
  ]
  if (nrow(post_rows) > 0L) {
    pnames <- paste(post_rows$component_id, collapse = ", ")
    parts <- c(parts, paste0(
      "Is\u0131ya duyarl\u0131 veya filtre sterilizasyonu gerektiren ",
      "bile\u015fenler (", pnames,
      ") otoklav sonras\u0131nda ~50-55 C'ye so\u011futulmu\u015f besin ",
      "ortam\u0131na 0.22 um \u015f\u0131r\u0131nga filtresinden ",
      "ge\u00e7irilerek eklenmi\u015ftir."
    ))
  }

  parts <- c(parts, paste0(
    "T\u00fcm iyon uzay\u0131 hesaplamalar\u0131 ve hidrat ",
    "d\u00f6n\u00fc\u015f\u00fcmleri tcmedium R paketi ile ",
    "tekrarlanabilir bi\u00e7imde y\u00fcr\u00fct\u00fclm\u00fc\u015ft\u00fcr."
  ))
  paste(parts, collapse = " ")
}

#' @rdname generate_methods_text
#' @export
generate_methods_text.tc_ion_profile <- function(x, lang = c("en", "tr"),
                                                 digits = 2L, ...) {
  opts <- .tc_validate_methods_args(lang, digits)
  lang <- opts$lang
  digits <- opts$digits

  m <- x$summary_metrics
  no3 <- x$ions$concentration_mM[match("NO3", x$ions$ion)]
  nh4 <- x$ions$concentration_mM[match("NH4", x$ions$ion)]
  ref_txt <- .tc_base_reference(x$source)
  n_phrase <- .tc_nitrogen_phrase(no3, nh4, m$total_N_mM, lang, digits)
  is_txt <- .tc_fmt_num(m$ionic_strength_mM, digits)
  iosm_txt <- .tc_fmt_num(m$ionic_osmolarity_mOsm_l, digits)

  if (lang == "en") {
    src_txt <- if (!is.na(ref_txt)) {
      paste0(x$source, " basal medium (", ref_txt, ")")
    } else if (x$source %in% c("custom", "custom_salts")) {
      "the custom mineral salt formulation"
    } else {
      paste0("the ", x$source, " salt formulation")
    }
    layer_txt <- if (isTRUE(x$include_micro_counterions)) {
      "including micro and iron-chelate counter-ions"
    } else {
      "restricted to macro salts only"
    }
    osm_txt <- if (!is.na(m$total_ideal_osmolarity_mOsm_l)) {
      paste0(
        "an ionic osmolarity of ", iosm_txt, " mOsm/L (total ideal osmolarity ",
        .tc_fmt_num(m$total_ideal_osmolarity_mOsm_l, digits), " mOsm/L)"
      )
    } else {
      paste0("an ionic osmolarity of ", iosm_txt, " mOsm/L")
    }
    return(paste0(
      "The dissolved ion profile of ", src_txt, " (", layer_txt,
      ") was quantified using the closed salt-dissociation model in tcmedium. ",
      "The solution supplied a ", n_phrase, ", an ionic strength of ", is_txt,
      " mM, and ", osm_txt, " (ideal van 't Hoff approximation)."
    ))
  }

  src_txt <- if (!is.na(ref_txt)) {
    paste0(x$source, " bazal besin ortam\u0131n\u0131n (", ref_txt, ")")
  } else if (x$source %in% c("custom", "custom_salts")) {
    "\u00f6zel mineral tuz form\u00fclasyonunun"
  } else {
    paste0(x$source, " tuz form\u00fclasyonunun")
  }
  layer_txt <- if (isTRUE(x$include_micro_counterions)) {
    "mikro ve demir-\u015felat kar\u015f\u0131 iyonlar\u0131 dahil"
  } else {
    "yaln\u0131zca makro tuzlarla s\u0131n\u0131rl\u0131"
  }
  osm_txt <- if (!is.na(m$total_ideal_osmolarity_mOsm_l)) {
    paste0(
      iosm_txt, " mOsm/L iyonik ozmolarite (toplam ideal ozmolarite ",
      .tc_fmt_num(m$total_ideal_osmolarity_mOsm_l, digits), " mOsm/L)"
    )
  } else {
    paste0(iosm_txt, " mOsm/L iyonik ozmolarite")
  }
  paste0(
    src_txt, " \u00e7\u00f6z\u00fcnm\u00fc\u015f iyon profili (", layer_txt,
    ") tcmedium paketindeki kapal\u0131 tuz ayr\u0131\u015fma modeli ile ",
    "hesaplanm\u0131\u015ft\u0131r. \u00c7\u00f6zelti ", n_phrase, ", ",
    is_txt, " mM iyonik g\u00fc\u00e7 ve ", osm_txt,
    " (ideal van 't Hoff yakla\u015f\u0131m\u0131) sa\u011flam\u0131\u015ft\u0131r."
  )
}

#' @rdname generate_methods_text
#' @export
generate_methods_text.tc_lp_solution <- function(x, lang = c("en", "tr"),
                                                 digits = 2L, ...) {
  opts <- .tc_validate_methods_args(lang, digits)
  lang <- opts$lang
  digits <- opts$digits

  d <- x$diagnostics
  obj_en <- if (identical(x$objective, "min_mass")) {
    "minimum total salt mass"
  } else {
    "minimum total salt moles"
  }
  obj_tr <- if (identical(x$objective, "min_mass")) {
    "en d\u00fc\u015f\u00fck toplam tuz k\u00fctlesi"
  } else {
    "en d\u00fc\u015f\u00fck toplam tuz mol\u00fc"
  }

  no3_idx <- match("NO3", x$ion_fit$ion)
  nh4_idx <- match("NH4", x$ion_fit$ion)
  no3_val <- if (!is.na(no3_idx)) x$ion_fit$achieved_mM[[no3_idx]] else 0
  nh4_val <- if (!is.na(nh4_idx)) x$ion_fit$achieved_mM[[nh4_idx]] else 0
  if (is.na(no3_val)) no3_val <- 0
  if (is.na(nh4_val)) nh4_val <- 0
  n_phrase <- .tc_nitrogen_phrase(
    no3_val, nh4_val, no3_val + nh4_val, lang, digits
  )

  if (lang == "en") {
    parts <- c(paste0(
      "An inverse ion-space salt recipe was formulated by linear programming ",
      "using solve_ion_recipe() in tcmedium via lpSolve in ", x$mode,
      " mode with a ", obj_en, " objective across ", d$n_allowed_salts,
      " candidate salts."
    ))

    if (!is.na(d$charge_adjustment_ion) && d$charge_adjustment_mM > 0) {
      parts <- c(parts, paste0(
        "Target electroneutrality was enforced via Na_Cl charge balancing ",
        "by adding ", .tc_fmt_num(d$charge_adjustment_mM, digits), " mM ",
        d$charge_adjustment_ion, "."
      ))
    }

    if (identical(x$status, "infeasible")) {
      clean_msg <- sub("\\.$", "", trimws(d$message))
      parts <- c(parts, paste0(
        "The optimization terminated with status 'infeasible' (",
        clean_msg, "), and no salt combination was returned."
      ))
    } else {
      parts <- c(parts, paste0(
        "The solver reached status '", x$status, "' using ", nrow(x$salts),
        " salt(s) totaling ", .tc_fmt_num(d$total_salt_mg_l, digits),
        " mg/L, with a maximum absolute ion residual of ",
        sprintf("%.2e", d$max_abs_residual_mM), " mM (L1 residual ",
        .tc_fmt_num(d$l1_residual_mM, digits),
        " mM) and achieved a ", n_phrase, "."
      ))
      if (length(d$uncovered_ions) > 0L) {
        parts <- c(parts, paste0(
          "Uncovered target ion(s) excluded from the candidate salt pool: ",
          paste(d$uncovered_ions, collapse = ", "), "."
        ))
      }
    }
    return(paste(parts, collapse = " "))
  }

  parts <- c(paste0(
    "Ters iyon uzay\u0131 tuz re\u00e7etesi, ", d$n_allowed_salts,
    " aday tuz \u00fczerinde '", x$mode, "' modu ve ", obj_tr,
    " amac\u0131yla tcmedium paketindeki solve_ion_recipe() i\u015flevi ",
    "(lpSolve do\u011frusal programlama) kullan\u0131larak ",
    "\u00e7\u00f6z\u00fclm\u00fc\u015ft\u00fcr."
  ))

  if (!is.na(d$charge_adjustment_ion) && d$charge_adjustment_mM > 0) {
    parts <- c(parts, paste0(
      "Hedef elektriksel n\u00f6trl\u00fck, Na_Cl y\u00fck dengelemesi ",
      "kapsam\u0131nda ", .tc_fmt_num(d$charge_adjustment_mM, digits),
      " mM ", d$charge_adjustment_ion,
      " eklenerek sa\u011flanm\u0131\u015ft\u0131r."
    ))
  }

  if (identical(x$status, "infeasible")) {
    parts <- c(parts, paste0(
      "Optimizasyon 'infeasible' (uygun \u00e7\u00f6z\u00fcm yok) durumu ile ",
      "sonu\u00e7lanm\u0131\u015f ve ge\u00e7erli bir tuz kombinasyonu ",
      "d\u00f6nd\u00fcr\u00fclmemi\u015ftir."
    ))
  } else {
    parts <- c(parts, paste0(
      "\u00c7\u00f6z\u00fcc\u00fc '", x$status, "' durumuna ",
      nrow(x$salts), " tuz ve toplam ",
      .tc_fmt_num(d$total_salt_mg_l, digits),
      " mg/L tuz k\u00fctlesi ile ula\u015fm\u0131\u015f; en y\u00fcksek ",
      "mutlak iyon art\u0131\u011f\u0131 ",
      sprintf("%.2e", d$max_abs_residual_mM), " mM (L1 art\u0131\u011f\u0131 ",
      .tc_fmt_num(d$l1_residual_mM, digits), " mM) olmu\u015f ve ",
      n_phrase, " elde edilmi\u015ftir."
    ))
    if (length(d$uncovered_ions) > 0L) {
      parts <- c(parts, paste0(
        "Aday tuz havuzunda kar\u015f\u0131lanamayan hedef iyon(lar): ",
        paste(d$uncovered_ions, collapse = ", "), "."
      ))
    }
  }
  paste(parts, collapse = " ")
}

#' @rdname generate_methods_text
#' @export
generate_methods_text.tc_stock_plan <- function(x, lang = c("en", "tr"),
                                                digits = 2L, ...) {
  opts <- .tc_validate_methods_args(lang, digits)
  lang <- opts$lang
  digits <- opts$digits

  ref_txt <- .tc_base_reference(x$recipe_base)
  vol_txt <- .tc_fmt_num(x$target_medium_volume_l, digits)
  svol_txt <- .tc_fmt_num(x$stock_volume_ml, digits)
  safety_pct <- round(100 * x$solubility_safety)
  bottle_names <- paste(x$bottles$bottle_id, collapse = ", ")
  macro_bottles <- intersect(
    c("Macro_A_Ca", "Macro_B_SO4_PO4", "Macro_C_N_neutral"),
    x$bottles$bottle_id
  )
  all_sol_ok <- nrow(x$bottles) == 0L || all(x$bottles$solubility_ok)

  if (lang == "en") {
    base_txt <- if (!is.na(ref_txt)) {
      paste0(x$recipe_base, " (", ref_txt, ")")
    } else if (identical(x$recipe_base, "custom")) {
      "custom mineral salt"
    } else {
      x$recipe_base
    }
    split_txt <- if (isTRUE(x$split_incompatible) && length(macro_bottles) > 0L) {
      paste0(
        "Incompatible macro salts (Ca2+ vs SO4^2-/H2PO4-) were segregated ",
        "into separate pre-autoclave macro stock bottles (",
        paste(macro_bottles, collapse = ", "),
        ") to prevent CaSO4 and Ca3(PO4)2 precipitation, alongside remaining ",
        "stock bottles (", bottle_names, ")."
      )
    } else if (nrow(x$bottles) > 0L) {
      if (isTRUE(x$split_incompatible)) {
        paste0(
          "Pre-autoclave stock solutions were organized into ",
          nrow(x$bottles), " bottle(s) (", bottle_names, ")."
        )
      } else {
        paste0(
          "Pre-autoclave stock solutions were organized into ",
          nrow(x$bottles), " bottle(s) (", bottle_names,
          ") without Ca2+ versus SO4^2-/H2PO4- segregation."
        )
      }
    } else {
      "No pre-autoclave stock bottles were required."
    }
    sol_txt <- if (all_sol_ok) {
      paste0(
        "All stock concentrations complied with the ", safety_pct,
        "% 20 C single-salt aqueous solubility safety limit."
      )
    } else {
      exceeded <- x$weighing_table$component_id[
        x$weighing_table$solubility_status == "EXCEEDS_SAFE_LIMIT"
      ]
      paste0(
        "Solubility screening against the ", safety_pct,
        "% 20 C aqueous limit flagged ",
        paste(unique(exceeded), collapse = ", "),
        " as exceeding the safe threshold."
      )
    }

    iron_txt <- if (x$iron_check$fe_mmol_l > 0 || x$iron_check$edta_mmol_l > 0) {
      ratio_str <- if (is.finite(x$iron_check$fe_edta_ratio)) {
        paste0("Fe:EDTA molar ratio ", .tc_fmt_num(x$iron_check$fe_edta_ratio, digits))
      } else {
        paste0(
          "Fe = ", .tc_fmt_num(x$iron_check$fe_mmol_l, digits),
          " mM, EDTA = ", .tc_fmt_num(x$iron_check$edta_mmol_l, digits), " mM"
        )
      }
      paste0(
        "The iron-chelate stock (", ratio_str,
        ") was stored at 4 C in an amber light-protected bottle."
      )
    } else {
      ""
    }

    post_txt <- if (nrow(x$post_autoclave) > 0L) {
      pnames <- paste(x$post_autoclave$component_id, collapse = ", ")
      paste0(
        "Heat-labile and filter-sterilized components (", pnames,
        ") were excluded from autoclaving and added post-autoclave through ",
        "a 0.22 um syringe filter into cooled (~50-55 C) medium."
      )
    } else {
      "No post-autoclave 0.22 um filter-sterilized additions were required."
    }

    parts <- c(
      paste0(
        "Concentrated stock solutions (", svol_txt,
        " mL per bottle; nominal factors macro ",
        x$stock_factors[["macro"]], "x, iron ", x$stock_factors[["iron"]],
        "x, micro ", x$stock_factors[["micro"]], "x, vitamin ",
        x$stock_factors[["vitamin"]], "x) were planned in tcmedium for ",
        vol_txt, " L of ", base_txt, " medium."
      ),
      split_txt,
      sol_txt,
      iron_txt,
      post_txt
    )
    return(paste(parts[nzchar(parts)], collapse = " "))
  }

  # Turkish output (pure ASCII Unicode escapes)
  base_txt <- if (!is.na(ref_txt)) {
    paste0(x$recipe_base, " (", ref_txt, ")")
  } else if (identical(x$recipe_base, "custom")) {
    "\u00f6zel mineral tuz"
  } else {
    x$recipe_base
  }
  split_txt <- if (isTRUE(x$split_incompatible) && length(macro_bottles) > 0L) {
    paste0(
      "CaSO4 ve Ca3(PO4)2 \u00e7\u00f6kelmesini \u00f6nlemek amac\u0131yla ",
      "uyumsuz makro tuzlar (Ca2+ ile SO4^2-/H2PO4-) otoklav \u00f6ncesi ",
      "ayr\u0131 makro stok \u015fi\u015felerine ayr\u0131lm\u0131\u015f (",
      paste(macro_bottles, collapse = ", "),
      ") ve t\u00fcm \u00f6n-otoklav stok \u015fi\u015feleri (",
      bottle_names, ") planlanm\u0131\u015ft\u0131r."
    )
  } else if (nrow(x$bottles) > 0L) {
    if (isTRUE(x$split_incompatible)) {
      paste0(
        "Otoklav \u00f6ncesi stok \u00e7\u00f6zeltileri ",
        nrow(x$bottles), " \u015fi\u015fede planlanm\u0131\u015ft\u0131r (",
        bottle_names, ")."
      )
    } else {
      paste0(
        "Otoklav \u00f6ncesi stok \u00e7\u00f6zeltileri Ca2+ ve ",
        "SO4^2-/H2PO4- ayr\u0131m\u0131 yap\u0131lmaks\u0131z\u0131n ",
        nrow(x$bottles), " \u015fi\u015fede planlanm\u0131\u015ft\u0131r (",
        bottle_names, ")."
      )
    }
  } else {
    "Otoklav \u00f6ncesi stok \u015fi\u015fesi gerekmemi\u015ftir."
  }

  sol_txt <- if (all_sol_ok) {
    paste0(
      "T\u00fcm stok deri\u015fimleri 20 C sulu \u00e7\u00f6z\u00fcn\u00fcrl\u00fck ",
      "s\u0131n\u0131r\u0131n\u0131n %", safety_pct,
      " g\u00fcvenlik e\u015fi\u011fi i\u00e7inde kalm\u0131\u015ft\u0131r."
    )
  } else {
    exceeded <- x$weighing_table$component_id[
      x$weighing_table$solubility_status == "EXCEEDS_SAFE_LIMIT"
    ]
    paste0(
      "20 C sulu \u00e7\u00f6z\u00fcn\u00fcrl\u00fck %", safety_pct,
      " g\u00fcvenlik kontrol\u00fcnde ",
      paste(unique(exceeded), collapse = ", "),
      " bile\u015fenlerinin g\u00fcvenli s\u0131n\u0131r\u0131 a\u015ft\u0131\u011f\u0131 ",
      "belirlenmi\u015ftir."
    )
  }

  iron_txt <- if (x$iron_check$fe_mmol_l > 0 || x$iron_check$edta_mmol_l > 0) {
    ratio_str <- if (is.finite(x$iron_check$fe_edta_ratio)) {
      paste0("Fe:EDTA molar oran\u0131 ", .tc_fmt_num(x$iron_check$fe_edta_ratio, digits))
    } else {
      paste0(
        "Fe = ", .tc_fmt_num(x$iron_check$fe_mmol_l, digits),
        " mM, EDTA = ", .tc_fmt_num(x$iron_check$edta_mmol_l, digits), " mM"
      )
    }
    paste0(
      "Demir-\u015felat stoku (", ratio_str,
      ") 4 C'de \u0131\u015f\u0131ktan korunmu\u015f amber \u015fi\u015fede ",
      "saklanm\u0131\u015ft\u0131r."
    )
  } else {
    ""
  }

  post_txt <- if (nrow(x$post_autoclave) > 0L) {
    pnames <- paste(x$post_autoclave$component_id, collapse = ", ")
    paste0(
      "Is\u0131ya duyarl\u0131 ve filtre sterilizasyonu gerektiren ",
      "bile\u015fenler (", pnames,
      ") otoklav \u00f6ncesi kar\u0131\u015f\u0131ma al\u0131nmay\u0131p ",
      "otoklav sonras\u0131nda ~50-55 C'ye so\u011futulmu\u015f besin ",
      "ortam\u0131na 0.22 um \u015f\u0131r\u0131nga filtresinden ",
      "ge\u00e7irilerek ilave edilmi\u015ftir."
    )
  } else {
    paste0(
      "Otoklav sonras\u0131 0.22 um filtre sterilizasyonu gerektiren ",
      "bile\u015fen bulunmamaktad\u0131r."
    )
  }

  parts <- c(
    paste0(
      vol_txt, " L ", base_txt, " besin ortam\u0131 i\u00e7in deri\u015fik ",
      "stok \u00e7\u00f6zeltileri (\u015fi\u015fe ba\u015f\u0131na ",
      svol_txt, " mL; makro ", x$stock_factors[["macro"]], "x, demir ",
      x$stock_factors[["iron"]], "x, mikro ", x$stock_factors[["micro"]],
      "x, vitamin ", x$stock_factors[["vitamin"]],
      "x) tcmedium paketi ile planlanm\u0131\u015ft\u0131r."
    ),
    split_txt,
    sol_txt,
    iron_txt,
    post_txt
  )
  paste(parts[nzchar(parts)], collapse = " ")
}
