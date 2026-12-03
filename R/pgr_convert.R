#' Convert plant growth regulator concentrations and stock pipetting volumes
#'
#' @description
#' Converts between mg/L, uM, and mM for a selected PGR form, and optionally
#' computes the volume to pipette from a stock solution. Free acid/base and
#' K/Na salt forms are resolved separately because their molecular weights
#' differ substantially.
#'
#' @param compound A full \code{compound_id} (for example \code{"BAP_free"})
#'   or a short base name (for example \code{"BAP"}, \code{"IBA"}, \code{"24D"}).
#' @param value Numeric vector of input values. All values must be finite and
#'   non-negative.
#' @param from Input unit: \code{"mg/L"}, \code{"uM"}, or \code{"mM"}.
#' @param to Output unit: \code{"uM"}, \code{"mg/L"}, or \code{"mM"}.
#' @param salt_form Optional salt form such as \code{"free"}, \code{"K"}, or
#'   \code{"Na"}.
#' @param stock_conc Optional positive stock concentration. Must be supplied
#'   together with \code{stock_unit}.
#' @param stock_unit Optional stock unit: \code{"mg/mL"}, \code{"mg/L"},
#'   \code{"mM"}, or \code{"uM"}.
#' @param target_volume_ml Target medium volume in mL for pipetting
#'   calculations.
#'
#' @return A list of class \code{tc_pgr_conversion} with elements
#'   \code{compound_id}, \code{common_name}, \code{salt_form}, \code{cas},
#'   \code{mw_g_mol}, \code{default_solvent}, \code{sterilization},
#'   \code{table}, and \code{notes}.
#'
#' @examples
#' pgr_convert("IBA", 1, from = "mg/L", to = "uM", salt_form = "K")
#'
#' pgr_convert(
#'   "BAP_free", c(0.5, 1, 2),
#'   from = "mg/L", to = "uM",
#'   stock_conc = 1, stock_unit = "mg/mL",
#'   target_volume_ml = 500
#' )
#'
#' @export
pgr_convert <- function(compound, value,
                        from = c("mg/L", "uM", "mM"),
                        to = c("uM", "mg/L", "mM"),
                        salt_form = NULL,
                        stock_conc = NULL,
                        stock_unit = NULL,
                        target_volume_ml = 1000) {
  if (!is.character(compound) || length(compound) != 1L ||
      is.na(compound) || !nzchar(compound)) {
    cli::cli_abort("{.arg compound} must be a single non-empty string.")
  }
  if (!is.null(salt_form)) {
    if (!is.character(salt_form) || length(salt_form) != 1L ||
        is.na(salt_form) || !nzchar(salt_form)) {
      cli::cli_abort("{.arg salt_form} must be a single non-empty string or NULL.")
    }
  }

  ids <- .tc_pgrs$compound_id
  if (compound %in% ids) {
    idx <- match(compound, ids)
    if (!is.null(salt_form) && .tc_pgrs$salt_form[[idx]] != salt_form) {
      actual_sf <- .tc_pgrs$salt_form[[idx]]
      cli::cli_abort(c(
        "Compound {.val {compound}} has salt_form {.val {actual_sf}}, not {.val {salt_form}}.",
        "i" = "Use a matching salt_form or a different compound_id."
      ))
    }
  } else {
    sf <- if (is.null(salt_form)) "free" else salt_form
    candidate <- paste0(compound, "_", sf)
    if (candidate %in% ids) {
      idx <- match(candidate, ids)
      cli::cli_inform(
        "Resolved {.val {compound}} with salt_form {.val {sf}} to {.val {candidate}}."
      )
    } else {
      prefix <- paste0(compound, "_")
      present <- ids[startsWith(ids, prefix)]
      if (length(present) > 0L) {
        cli::cli_abort(c(
          "Compound {.val {compound}} is not available with salt_form {.val {sf}}.",
          "i" = "Available compound_id values: {.val {present}}."
        ))
      }
      cli::cli_abort(c(
        "Unknown compound {.val {compound}}.",
        "i" = "Valid compound_id values: {.val {ids}}."
      ))
    }
  }

  if (!is.numeric(value) || length(value) < 1L || anyNA(value) ||
      any(!is.finite(value)) || any(value < 0)) {
    cli::cli_abort(
      "{.arg value} must be a non-empty numeric vector of finite non-negative values."
    )
  }

  from <- .tc_choice(from, c("mg/L", "uM", "mM"), "from")
  to <- .tc_choice(to, c("uM", "mg/L", "mM"), "to")
  check_positive_scalar(target_volume_ml, "target_volume_ml")

  if (xor(is.null(stock_conc), is.null(stock_unit))) {
    cli::cli_abort(
      "{.arg stock_conc} and {.arg stock_unit} must be supplied together."
    )
  }
  if (!is.null(stock_conc)) {
    check_positive_scalar(stock_conc, "stock_conc")
    if (!is.character(stock_unit) || length(stock_unit) != 1L ||
        is.na(stock_unit) ||
        !stock_unit %in% c("mg/mL", "mg/L", "mM", "uM")) {
      cli::cli_abort(
        "{.arg stock_unit} must be one of {.val mg/mL}, {.val mg/L}, {.val mM}, or {.val uM}."
      )
    }
  }

  mw <- .tc_pgrs$mw_g_mol[[idx]]

  mg_per_l <- switch(
    from,
    "mg/L" = value,
    "uM" = value * mw / 1000,
    "mM" = value * mw
  )
  uM <- mg_per_l / mw * 1000
  mM <- mg_per_l / mw
  output_value <- switch(
    to,
    "mg/L" = mg_per_l,
    "uM" = uM,
    "mM" = mM
  )

  if (!is.null(stock_conc)) {
    stock_mg_l <- switch(
      stock_unit,
      "mg/mL" = stock_conc * 1000,
      "mg/L" = stock_conc,
      "mM" = stock_conc * mw,
      "uM" = stock_conc * mw / 1000
    )
    pipet_ml <- target_volume_ml * (mg_per_l / stock_mg_l)
    pipet_ul <- pipet_ml * 1000
  } else {
    pipet_ml <- rep(NA_real_, length(value))
    pipet_ul <- rep(NA_real_, length(value))
  }

  table <- data.frame(
    input_value = value,
    from = from,
    output_value = output_value,
    to = to,
    mg_per_l = mg_per_l,
    uM = uM,
    mM = mM,
    pipet_ul = pipet_ul,
    pipet_ml = pipet_ml,
    stringsAsFactors = FALSE
  )

  steril <- .tc_pgrs$sterilization[[idx]]
  steril_text <- switch(
    steril,
    "autoclavable" = "autoclavable",
    "partial_loss" = "partial heat loss possible; minimize heat exposure",
    "filter_0.22um" = "filter-sterilize through 0.22 um",
    steril
  )
  form_label <- if (.tc_pgrs$salt_form[[idx]] == "free") {
    "free acid/base"
  } else {
    paste0(.tc_pgrs$salt_form[[idx]], " salt")
  }
  notes <- paste0(
    "Molecular weight of the ", form_label, " form (",
    format(mw, digits = 6),
    " g/mol) was used. Free acid/base and K/Na salt forms are not ",
    "mass-equivalent. Default solvent: ",
    .tc_pgrs$default_solvent[[idx]], ". Sterilization: ", steril_text, "."
  )

  structure(
    list(
      compound_id = .tc_pgrs$compound_id[[idx]],
      common_name = .tc_pgrs$common_name[[idx]],
      salt_form = .tc_pgrs$salt_form[[idx]],
      cas = .tc_pgrs$cas[[idx]],
      mw_g_mol = mw,
      default_solvent = .tc_pgrs$default_solvent[[idx]],
      sterilization = steril,
      table = table,
      notes = notes
    ),
    class = "tc_pgr_conversion"
  )
}

#' @rdname pgr_convert
#' @param x A \code{tc_pgr_conversion} object.
#' @param ... Additional arguments (currently unused).
#' @return \code{print()} returns \code{x} invisibly.
#' @export
print.tc_pgr_conversion <- function(x, ...) {
  cat("<tc_pgr_conversion>\n")
  cat("  Compound:", x$common_name, "(", x$compound_id, ")\n")
  cat("  Salt form:", x$salt_form, "| MW (g/mol):",
      format(x$mw_g_mol, trim = TRUE, digits = 6), "\n")
  cat("  Solvent:", x$default_solvent, "| Sterilization:", x$sterilization, "\n")
  print(x$table, row.names = FALSE, digits = 6)
  if (nzchar(x$notes)) {
    cat("  Notes:", x$notes, "\n")
  }
  invisible(x)
}

#' @rdname pgr_convert
#' @param row.names Optional row names for the returned data frame.
#' @param optional Unused; included for compatibility with
#'   \code{as.data.frame()}.
#' @return \code{as.data.frame()} returns the \code{table} data frame.
#' @export
as.data.frame.tc_pgr_conversion <- function(x, row.names = NULL,
                                            optional = FALSE, ...) {
  out <- x$table
  if (!is.null(row.names)) {
    rownames(out) <- row.names
  }
  out
}
