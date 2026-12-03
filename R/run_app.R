# Safe scalar fallback helper for Shiny numeric inputs (handles NULL/NA/NaN/Inf).
.tc_safe_num <- function(val, default, allow_zero = FALSE) {
  if (is.null(val) || length(val) != 1L || !is.numeric(val) ||
      is.na(val) || !is.finite(val)) {
    return(default)
  }
  if (allow_zero) {
    if (val < 0) return(default)
  } else {
    if (val <= 0) return(default)
  }
  val
}

# Human-readable localized choice vectors for selectInput controls.
.tc_basal_choices <- function(lang = "en") {
  if (identical(lang, "tr")) {
    return(c(
      "MS - Murashige & Skoog (1962)" = "MS",
      "B5 - Gamborg ve ark. (1968)" = "B5",
      "N6 - Chu ve ark. (1975)" = "N6",
      "WPM - Lloyd & McCown (1980)" = "WPM",
      "DKW - Driver & Kuniyuki (1984)" = "DKW"
    ))
  }
  c(
    "MS - Murashige & Skoog (1962)" = "MS",
    "B5 - Gamborg et al. (1968)" = "B5",
    "N6 - Chu et al. (1975)" = "N6",
    "WPM - Lloyd & McCown (1980)" = "WPM",
    "DKW - Driver & Kuniyuki (1984)" = "DKW"
  )
}

.tc_lp_mode_choices <- function(lang = "en") {
  if (identical(lang, "tr")) {
    return(c(
      "Tam e\u015fle\u015fme (exact)" = "exact",
      "En yak\u0131n L1 uyum (closest)" = "closest"
    ))
  }
  c(
    "Exact ion match (exact)" = "exact",
    "Closest weighted-L1 fit (closest)" = "closest"
  )
}

.tc_lp_balance_choices <- function(lang = "en") {
  if (identical(lang, "tr")) {
    return(c(
      "Yok (girdi hedeflerini koru)" = "none",
      "Na+ / Cl- ile otomatik dengele (Na_Cl)" = "Na_Cl"
    ))
  }
  c(
    "None (keep input targets as entered)" = "none",
    "Auto-balance with Na+ / Cl- (Na_Cl)" = "Na_Cl"
  )
}

.tc_lp_obj_choices <- function(lang = "en") {
  if (identical(lang, "tr")) {
    return(c(
      "En d\u00fc\u015f\u00fck toplam tuz k\u00fctlesi (mg/L)" = "min_mass",
      "En d\u00fc\u015f\u00fck toplam tuz mol\u00fc (mmol/L)" = "min_moles"
    ))
  }
  c(
    "Minimize total salt mass (mg/L)" = "min_mass",
    "Minimize total salt moles (mmol/L)" = "min_moles"
  )
}

# Human-readable labels for sterilization and solvent codes in tables.
.tc_pretty_steril <- function(x, lang = "en") {
  map <- if (identical(lang, "tr")) {
    c(
      "autoclavable" = "Otoklavlanabilir",
      "partial_loss" = "K\u0131smi \u0131s\u0131 kayb\u0131 (0.22 um filtre \u00f6nerilir)",
      "filter_0.22um" = "0.22 um filtre sterilizasyonu"
    )
  } else {
    c(
      "autoclavable" = "Autoclavable",
      "partial_loss" = "Partial heat loss (0.22 um filter recommended)",
      "filter_0.22um" = "0.22 um filter-sterilize"
    )
  }
  out <- unname(map[as.character(x)])
  miss <- is.na(out)
  out[miss] <- as.character(x)[miss]
  out
}

.tc_pretty_solvent <- function(x, lang = "en") {
  s <- gsub("_", " ", as.character(x), fixed = TRUE)
  if (identical(lang, "tr")) {
    s <- gsub("\\bwater\\b", "su", s)
    s <- gsub("\\bthen\\b", "ard\u0131ndan", s)
    s <- gsub("\\bor\\b", "veya", s)
  }
  s
}

.tc_pretty_ion_cat <- function(x, lang = "en") {
  map <- if (identical(lang, "tr")) {
    c(
      "macro_cation" = "Makro katyon",
      "macro_anion" = "Makro anyon",
      "micro_or_chelate" = "Mikro / \u015felat"
    )
  } else {
    c(
      "macro_cation" = "Macro cation",
      "macro_anion" = "Macro anion",
      "micro_or_chelate" = "Micro / chelate"
    )
  }
  out <- unname(map[as.character(x)])
  miss <- is.na(out)
  out[miss] <- as.character(x)[miss]
  out
}

# Bilingual (EN/TR) UI string lookup for run_app() using pure ASCII escapes.
.tc_app_labels <- function(lang = "en") {
  if (identical(lang, "tr")) {
    return(list(
      title = "tcmedium",
      subtitle = "Bitki Doku K\u00fclt\u00fcr\u00fc Besin Ortamlar\u0131 \u0130\u00e7in \u0130yon Uzay\u0131 Form\u00fclasyon ve Stok Planlama",
      active_ctx_prefix = "Aktif re\u00e7ete:",
      ctx_no_pgr = "BBD yok",
      ctx_swaps = "hidrat ikamesi",
      tab_basal = "1. Bazal Ortam ve Hidratlar",
      tab_lp = "2. Ters LP \u00c7\u00f6z\u00fcc\u00fc",
      tab_stock = "3. BBD ve Stok Plan\u0131",
      tab_methods = "4. Y\u00f6ntem Metni",
      hint_basal = "Bazal ortam\u0131, g\u00fcc\u00fc, hacmi ve hidrat ikamelerini se\u00e7in; burada olu\u015fturulan re\u00e7ete Stok Plan\u0131 ve Y\u00f6ntem Metni sekmelerini otomatik besler.",
      hint_lp = "Hedef makro iyon deri\u015fimlerini (mM) girin veya mevcut bazal ortamdan tek t\u0131kla y\u00fckleyin; LP \u00e7\u00f6z\u00fcc\u00fc e\u015fde\u011fer tuz re\u00e7etesini hesaplar.",
      hint_stock = "BBD birim d\u00f6n\u00fc\u015f\u00fcm\u00fcn\u00fc yap\u0131n, \u00e7\u00f6kelme ve %70 \u00e7\u00f6z\u00fcn\u00fcrl\u00fck kontroll\u00fc stok \u015fi\u015felerini planlay\u0131n ve tezg\u00e2h f\u00f6y\u00fcn\u00fc indirin.",
      hint_methods = "Aktif re\u00e7ete, stok plan\u0131 veya LP \u00e7\u00f6z\u00fcm\u00fc i\u00e7in makalenin Materyal ve Y\u00f6ntem b\u00f6l\u00fcm\u00fcne do\u011frudan kopyalanabilir metin \u00fcretin.",
      basal_medium = "Bazal besin ortam\u0131",
      strength = "Ortam g\u00fcc\u00fc (x)",
      volume_l = "Hedef hacim (L)",
      sucrose = "S\u00fckroz (g/L)",
      plot_scope = "Grafik kapsam\u0131",
      scope_macro = "Makro iyonlar (9)",
      scope_all = "T\u00fcm aktif iyonlar (18)",
      hydrates_hdr = "Yayg\u0131n hidrat ikameleri (molar de\u011fi\u015fmez)",
      swap_ca = "CaCl2.2H2O -> CaCl2 (susuz)",
      swap_mg = "MgSO4.7H2O -> MgSO4 (susuz)",
      hyd_none = "Aktif hidrat ikamesi se\u00e7ilmedi.",
      hyd_applied = "Uygulanan ikame:",
      hyd_na = "Se\u00e7ili bazal ortamda bulunmad\u0131\u011f\u0131 i\u00e7in atlanan:",
      kpi_total_n = "Toplam Azot",
      kpi_n_ratio = "NO3- / NH4+ Oran\u0131",
      kpi_ionic_str = "\u0130yonik G\u00fc\u00e7",
      kpi_osm = "Toplam Ozmolarite",
      kpi_osm_sub = "\u0130yonik:",
      lp_preset_hdr = "H\u0131zl\u0131 Hedef Y\u00fckleme",
      lp_load_btn = "Aktif bazal ortamdan hedefleri y\u00fckle",
      lp_targets_hdr = "Hedef Makro \u0130yonlar (mM)",
      lp_mode = "LP \u00e7\u00f6z\u00fcm modu",
      lp_balance = "Y\u00fck dengeleme",
      lp_objective = "Ama\u00e7 fonksiyonu",
      lp_charge_ok = "Y\u00fck dengesi: 0.00 mEq/L (elektriksel n\u00f6tr)",
      lp_charge_cat = "Net katyon fazlas\u0131 (+%.2f mEq/L) -- 'Na_Cl' dengelemesi Cl- ekler.",
      lp_charge_an = "Net anyon fazlas\u0131 (%.2f mEq/L) -- 'Na_Cl' dengelemesi Na+ ekler.",
      lp_infeas_tip = "Uygun tam \u00e7\u00f6z\u00fcm bulunamad\u0131. Y\u00fck dengesizli\u011fi varsa 'Na_Cl' dengelemesini a\u00e7\u0131n veya 'En yak\u0131n L1 uyum (closest)' modunu deneyin.",
      kpi_lp_status = "LP Durumu",
      kpi_lp_salts = "Tuz Say\u0131s\u0131 / K\u00fctle",
      kpi_lp_res = "Maks |Art\u0131k|",
      pgr_sec_hdr = "Bitki B\u00fcy\u00fcme D\u00fczenleyicisi (BBD)",
      stock_sec_hdr = "Stok \u00c7\u00f6zelti Parametreleri",
      pgr_compound = "BBD bile\u015fi\u011fi (tuz formu d\u00e2hil)",
      pgr_value = "BBD deri\u015fimi",
      pgr_unit = "BBD birimi",
      pgr_add = "Se\u00e7ili BBD'yi aktif re\u00e7eteye ve stok plan\u0131na ekle",
      stock_macro = "Makro stok fakt\u00f6r\u00fc (x)",
      stock_iron = "Demir-\u015felat stok fakt\u00f6r\u00fc (x)",
      stock_micro = "Mikro stok fakt\u00f6r\u00fc (x)",
      stock_vitamin = "Vitamin stok fakt\u00f6r\u00fc (x)",
      stock_vol = "Stok \u015fi\u015fe hacmi (mL)",
      split_incompat = "Uyumsuz Ca ve SO4/PO4 stoklar\u0131n\u0131 ay\u0131r",
      dl_md = "Tezg\u00e2h F\u00f6y\u00fc (.md)",
      dl_csv = "Tezg\u00e2h F\u00f6y\u00fc (.csv)",
      methods_source = "Y\u00f6ntem metni kayna\u011f\u0131",
      methods_digits = "Ondal\u0131k basamak",
      copy_btn = "Panoya Kopyala",
      copied_msg = "Kopyaland\u0131!",
      dl_methods = "Metni \u0130ndir (.txt)",
      src_recipe = "Aktif Bazal Re\u00e7ete (tc_recipe)",
      src_stock = "Aktif Stok Plan\u0131 (tc_stock_plan)",
      src_lp = "Ters LP \u00c7\u00f6z\u00fcm\u00fc (tc_lp_solution)",
      ion_table_hdr = "Detayl\u0131 \u0130yon Profili (mM ve mg/L Element)",
      lp_salts_hdr = "\u00c7\u00f6z\u00fclen Tuz Re\u00e7etesi",
      lp_fit_hdr = "Hedef ve Elde Edilen \u0130yon Uyumu",
      pgr_conv_hdr = "BBD Birim D\u00f6n\u00fc\u015f\u00fcm\u00fc ve Pipetleme (1 mg/mL stok)",
      bottles_hdr = "Otoklav \u00d6ncesi Stok \u015ei\u015feleri",
      weighing_hdr = "Tart\u0131m Tablosu ve %70 \u00c7\u00f6z\u00fcn\u00fcrl\u00fck Kontrol\u00fc",
      post_hdr = "Otoklav Sonras\u0131 (0.22 um Filtre) \u0130laveleri",
      warnings_hdr = "G\u00fcvenlik ve \u00c7\u00f6z\u00fcn\u00fcrl\u00fck Kontrol\u00fc",
      no_warnings = "Uyar\u0131 yok; t\u00fcm stoklar %70 \u00e7\u00f6z\u00fcn\u00fcrl\u00fck e\u015fi\u011fi i\u00e7inde ve Fe:EDTA dengelidir.",
      no_post = "Otoklav sonras\u0131 filtre sterilizasyonu gerektiren bile\u015fen yok.",
      no_salts_lp = "Ge\u00e7erli tuz kombinasyonu \u00fcretilemedi."
    ))
  }

  list(
    title = "tcmedium",
    subtitle = "Ion-Space Formulation, Inverse LP Solver, and Stock Planning for Plant Tissue Culture Media",
    active_ctx_prefix = "Active recipe:",
    ctx_no_pgr = "No PGR",
    ctx_swaps = "hydrate swap(s)",
    tab_basal = "1. Basal Medium & Hydrates",
    tab_lp = "2. Inverse LP Solver",
    tab_stock = "3. PGR & Stock Plan",
    tab_methods = "4. Methods Text",
    hint_basal = "Configure the basal medium, strength, volume, and hydrate swaps; this active recipe automatically feeds the Stock Plan and Methods Text tabs.",
    hint_lp = "Enter target macro-ion concentrations (mM) or load them from the active basal medium; the LP solver finds an equivalent salt recipe.",
    hint_stock = "Convert PGR units (free acid vs salt form), plan precipitation- and 70% solubility-safe stock bottles, and download bench sheets.",
    hint_methods = "Generate publication-ready Materials and Methods prose directly from the active recipe, stock plan, or inverse LP solution.",
    basal_medium = "Basal medium",
    strength = "Strength multiplier (x)",
    volume_l = "Target volume (L)",
    sucrose = "Sucrose (g/L)",
    plot_scope = "Plot scope",
    scope_macro = "Macro ions (9)",
    scope_all = "All active ions (18)",
    hydrates_hdr = "Common hydrate substitutions (molar-invariant)",
    swap_ca = "CaCl2.2H2O -> CaCl2 (anhydrous)",
    swap_mg = "MgSO4.7H2O -> MgSO4 (anhydrous)",
    hyd_none = "No hydrate substitution selected.",
    hyd_applied = "Applied:",
    hyd_na = "Skipped (not in selected basal medium):",
    kpi_total_n = "Total Nitrogen",
    kpi_n_ratio = "NO3- / NH4+ Ratio",
    kpi_ionic_str = "Ionic Strength",
    kpi_osm = "Total Osmolarity",
    kpi_osm_sub = "Ionic:",
    lp_preset_hdr = "Quick Target Preset",
    lp_load_btn = "Load targets from active basal medium",
    lp_targets_hdr = "Target Macro Ions (mM)",
    lp_mode = "LP solver mode",
    lp_balance = "Charge balance",
    lp_objective = "Objective",
    lp_charge_ok = "Charge balance: 0.00 mEq/L (electroneutral)",
    lp_charge_cat = "Net cation excess (+%.2f mEq/L) -- 'Na_Cl' balance will add Cl-.",
    lp_charge_an = "Net anion excess (%.2f mEq/L) -- 'Na_Cl' balance will add Na+.",
    lp_infeas_tip = "No exact feasible salt combination exists. If charge is unbalanced, enable 'Na_Cl' charge balancing or switch to 'Closest weighted-L1 fit (closest)'.",
    kpi_lp_status = "LP Status",
    kpi_lp_salts = "Salts / Total Mass",
    kpi_lp_res = "Max |Residual|",
    pgr_sec_hdr = "Plant Growth Regulator (PGR)",
    stock_sec_hdr = "Stock Solution Parameters",
    pgr_compound = "PGR compound (salt-form aware)",
    pgr_value = "PGR concentration",
    pgr_unit = "PGR unit",
    pgr_add = "Include selected PGR in active recipe & stock plan",
    stock_macro = "Macro stock factor (x)",
    stock_iron = "Iron-chelate stock factor (x)",
    stock_micro = "Micro stock factor (x)",
    stock_vitamin = "Vitamin stock factor (x)",
    stock_vol = "Stock bottle volume (mL)",
    split_incompat = "Split incompatible Ca and SO4/PO4 stocks",
    dl_md = "Bench Sheet (.md)",
    dl_csv = "Bench Sheet (.csv)",
    methods_source = "Methods text source",
    methods_digits = "Decimal places",
    copy_btn = "Copy to Clipboard",
    copied_msg = "Copied!",
    dl_methods = "Download Text (.txt)",
    src_recipe = "Active Basal Recipe (tc_recipe)",
    src_stock = "Active Stock Plan (tc_stock_plan)",
    src_lp = "Inverse LP Solution (tc_lp_solution)",
    ion_table_hdr = "Detailed Ion Profile (mM and Elemental mg/L)",
    lp_salts_hdr = "Solved Salt Recipe",
    lp_fit_hdr = "Target vs Achieved Ion Fit",
    pgr_conv_hdr = "PGR Unit Conversion & Pipetting (1 mg/mL stock)",
    bottles_hdr = "Pre-Autoclave Stock Bottles",
    weighing_hdr = "Weighing Table & 70% Solubility Check",
    post_hdr = "Post-Autoclave (0.22 um Filter) Additions",
    warnings_hdr = "Safety & Solubility Check",
    no_warnings = "No warnings; all stocks are within the 70% solubility limit and Fe:EDTA is balanced.",
    no_post = "No post-autoclave filter-sterilized additions required.",
    no_salts_lp = "No valid salt combination returned."
  )
}

# Lightweight inline CSS and copy-to-clipboard JS (zero external dependencies).
.tc_app_css <- function() {
  paste(
    "body { background-color: #f8fafc; color: #1e293b; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; }",
    ".tc-header { background: linear-gradient(135deg, #0f4c5c 0%, #1d6f7a 100%); color: #ffffff; padding: 14px 20px; border-radius: 8px; margin: 12px 0 10px 0; }",
    ".tc-header h2 { margin: 0; font-size: 22px; font-weight: 700; letter-spacing: 0.3px; }",
    ".tc-header p { margin: 3px 0 0 0; font-size: 13px; color: #dbeafe; }",
    ".tc-lang-box { background: rgba(255,255,255,0.14); padding: 6px 12px; border-radius: 6px; margin-top: 4px; }",
    ".tc-lang-box label, .tc-lang-box .control-label { color: #ffffff; font-weight: 600; font-size: 12px; }",
    ".tc-ctx-bar { background: #e0f2fe; border: 1px solid #bae6fd; color: #0c4a6e; border-radius: 6px; padding: 8px 14px; margin-bottom: 12px; font-size: 13px; }",
    ".tc-hint { background: #ffffff; border-left: 4px solid #0284c7; padding: 8px 12px; margin: 10px 0 14px 0; font-size: 13px; color: #334155; border-radius: 0 6px 6px 0; }",
    ".tc-kpi-row { display: flex; flex-wrap: wrap; gap: 10px; margin-bottom: 14px; }",
    ".tc-kpi { flex: 1 1 150px; background: #ffffff; border: 1px solid #e2e8f0; border-top: 3px solid #0f766e; border-radius: 6px; padding: 10px 12px; }",
    ".tc-kpi-warn { border-top-color: #d97706; }",
    ".tc-kpi-err { border-top-color: #dc2626; }",
    ".tc-kpi-lbl { font-size: 11px; text-transform: uppercase; letter-spacing: 0.5px; color: #64748b; font-weight: 600; }",
    ".tc-kpi-val { font-size: 19px; font-weight: 700; color: #0f172a; margin-top: 2px; }",
    ".tc-kpi-sub { font-size: 11px; color: #64748b; margin-top: 2px; }",
    ".tc-card { background: #ffffff; border: 1px solid #e2e8f0; border-radius: 8px; padding: 14px 16px; margin-bottom: 14px; }",
    ".tc-card h4 { margin-top: 0; font-size: 15px; font-weight: 700; color: #0f4c5c; border-bottom: 1px solid #f1f5f9; padding-bottom: 6px; }",
    ".tc-alert-ok { background: #ecfdf5; border: 1px solid #a7f3d0; color: #065f46; padding: 10px 12px; border-radius: 6px; font-size: 13px; }",
    ".tc-alert-warn { background: #fffbeb; border: 1px solid #fde68a; color: #92400e; padding: 10px 12px; border-radius: 6px; font-size: 13px; }",
    ".tc-alert-err { background: #fef2f2; border: 1px solid #fecaca; color: #991b1b; padding: 10px 12px; border-radius: 6px; font-size: 13px; }",
    ".tc-hyd-note { font-size: 12px; color: #475569; background: #f1f5f9; padding: 6px 8px; border-radius: 4px; margin-top: 6px; }",
    ".tc-sec-lbl { font-size: 12px; text-transform: uppercase; letter-spacing: 0.4px; color: #0f4c5c; font-weight: 700; margin: 10px 0 6px 0; }",
    "#methods_text_out { white-space: pre-wrap; word-break: normal; font-family: Georgia, 'Times New Roman', serif; font-size: 15px; line-height: 1.65; background: #ffffff; border: 1px solid #cbd5e1; border-radius: 8px; padding: 16px 18px; color: #0f172a; }",
    ".tc-btn-row { display: flex; flex-wrap: wrap; gap: 8px; margin-bottom: 10px; }",
    ".well { background-color: #ffffff; border: 1px solid #e2e8f0; border-radius: 8px; box-shadow: none; }",
    ".table { font-size: 13px; margin-bottom: 0; }",
    sep = "\n"
  )
}

.tc_copy_js <- function() {
  paste(
    "function tcCopyMethods(btnId, copiedMsg) {",
    "  var el = document.getElementById('methods_text_out');",
    "  if (!el) return;",
    "  var txt = el.innerText || el.textContent || '';",
    "  var btn = document.getElementById(btnId);",
    "  var done = function() {",
    "    if (!btn) return;",
    "    var orig = btn.getAttribute('data-orig') || btn.innerText;",
    "    btn.setAttribute('data-orig', orig);",
    "    btn.innerText = copiedMsg;",
    "    setTimeout(function() { btn.innerText = orig; }, 1600);",
    "  };",
    "  if (navigator.clipboard && navigator.clipboard.writeText) {",
    "    navigator.clipboard.writeText(txt).then(done);",
    "  } else {",
    "    var ta = document.createElement('textarea');",
    "    ta.value = txt; document.body.appendChild(ta); ta.select();",
    "    try { document.execCommand('copy'); done(); } catch(e) {}",
    "    document.body.removeChild(ta);",
    "  }",
    "}",
    sep = "\n"
  )
}

# Build the lightweight bilingual Shiny application object without launching it.
.tc_create_shiny_app <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg shiny} is required to run the interactive tcmedium app.",
      "i" = "Install it with {.code install.packages(\"shiny\")}."
    ))
  }

  pgr_tbl <- .tc_pgrs[
    !.tc_pgrs$category %in% c("vitamin", "organic"), ,
    drop = FALSE
  ]
  pgr_choices <- stats::setNames(
    pgr_tbl$compound_id,
    paste0(pgr_tbl$common_name, " [", pgr_tbl$salt_form, " | ", pgr_tbl$mw_g_mol, " g/mol]")
  )
  init_lbl <- .tc_app_labels("en")

  ui <- shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$style(shiny::HTML(.tc_app_css())),
      shiny::tags$script(shiny::HTML(.tc_copy_js()))
    ),
    shiny::div(
      class = "tc-header",
      shiny::fluidRow(
        shiny::column(
          8,
          shiny::uiOutput("app_title_ui")
        ),
        shiny::column(
          4,
          shiny::div(
            class = "tc-lang-box",
            shiny::radioButtons(
              inputId = "app_lang",
              label = "Language / Dil",
              choices = c("English" = "en", "T\u00fcrk\u00e7e" = "tr"),
              selected = "en",
              inline = TRUE
            )
          )
        )
      )
    ),
    shiny::uiOutput("active_ctx_bar"),
    shiny::tabsetPanel(
      id = "main_tabs",
      shiny::tabPanel(
        title = shiny::uiOutput("tab_basal_title", inline = TRUE),
        value = "basal",
        shiny::uiOutput("hint_basal_ui"),
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 4,
            shiny::selectInput(
              "basal_base", init_lbl$basal_medium,
              choices = .tc_basal_choices("en"),
              selected = "MS"
            ),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::numericInput(
                  "basal_strength", init_lbl$strength,
                  value = 1, min = 0.1, max = 5, step = 0.25
                )
              ),
              shiny::column(
                6,
                shiny::numericInput(
                  "basal_volume", init_lbl$volume_l,
                  value = 1, min = 0.05, max = 100, step = 0.25
                )
              )
            ),
            shiny::numericInput(
              "basal_sucrose", init_lbl$sucrose,
              value = 30, min = 0, max = 200, step = 5
            ),
            shiny::radioButtons(
              "basal_plot_scope",
              label = init_lbl$plot_scope,
              choices = stats::setNames(
                c("macro", "all"),
                c(init_lbl$scope_macro, init_lbl$scope_all)
              ),
              selected = "macro",
              inline = TRUE
            ),
            shiny::hr(),
            shiny::uiOutput("hydrates_hdr_ui"),
            shiny::checkboxInput("swap_mn", "MnSO4.4H2O -> MnSO4.H2O", value = FALSE),
            shiny::checkboxInput("swap_ca", init_lbl$swap_ca, value = FALSE),
            shiny::checkboxInput("swap_mg", init_lbl$swap_mg, value = FALSE),
            shiny::uiOutput("hydrate_status_ui")
          ),
          shiny::mainPanel(
            width = 8,
            shiny::uiOutput("basal_kpi_ui"),
            shiny::div(
              class = "tc-card",
              shiny::plotOutput("basal_plot", height = "370px")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("ion_table_hdr_ui"),
              shiny::tableOutput("basal_ion_table")
            )
          )
        )
      ),
      shiny::tabPanel(
        title = shiny::uiOutput("tab_lp_title", inline = TRUE),
        value = "lp",
        shiny::uiOutput("hint_lp_ui"),
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 4,
            shiny::uiOutput("lp_preset_hdr_ui"),
            shiny::actionButton(
              "lp_load_basal",
              label = init_lbl$lp_load_btn,
              class = "btn-info btn-sm",
              style = "width: 100%; margin-bottom: 10px;"
            ),
            shiny::selectInput(
              "lp_mode", init_lbl$lp_mode,
              choices = .tc_lp_mode_choices("en"),
              selected = "exact"
            ),
            shiny::selectInput(
              "lp_balance", init_lbl$lp_balance,
              choices = .tc_lp_balance_choices("en"),
              selected = "none"
            ),
            shiny::selectInput(
              "lp_objective", init_lbl$lp_objective,
              choices = .tc_lp_obj_choices("en"),
              selected = "min_mass"
            ),
            shiny::hr(),
            shiny::uiOutput("lp_targets_hdr_ui"),
            shiny::uiOutput("lp_charge_badge_ui"),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::numericInput("lp_NO3", "NO3- (mM)", value = 40, min = 0, step = 1),
                shiny::numericInput("lp_NH4", "NH4+ (mM)", value = 20, min = 0, step = 1),
                shiny::numericInput("lp_K", "K+ (mM)", value = 20, min = 0, step = 1),
                shiny::numericInput("lp_Ca", "Ca2+ (mM)", value = 3, min = 0, step = 0.5),
                shiny::numericInput("lp_Mg", "Mg2+ (mM)", value = 1.5, min = 0, step = 0.25)
              ),
              shiny::column(
                6,
                shiny::numericInput("lp_SO4", "SO4^2- (mM)", value = 1.5, min = 0, step = 0.25),
                shiny::numericInput("lp_H2PO4", "H2PO4- (mM)", value = 1.25, min = 0, step = 0.25),
                shiny::numericInput("lp_Cl", "Cl- (mM)", value = 4.75, min = 0, step = 0.25),
                shiny::numericInput("lp_Na", "Na+ (mM)", value = 0, min = 0, step = 0.25)
              )
            )
          ),
          shiny::mainPanel(
            width = 8,
            shiny::uiOutput("lp_kpi_ui"),
            shiny::uiOutput("lp_infeas_alert_ui"),
            shiny::div(
              class = "tc-card",
              shiny::plotOutput("lp_plot", height = "360px")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("lp_salts_hdr_ui"),
              shiny::tableOutput("lp_salts_table")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("lp_fit_hdr_ui"),
              shiny::tableOutput("lp_fit_table")
            )
          )
        )
      ),
      shiny::tabPanel(
        title = shiny::uiOutput("tab_stock_title", inline = TRUE),
        value = "stock",
        shiny::uiOutput("hint_stock_ui"),
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 4,
            shiny::uiOutput("pgr_sec_hdr_ui"),
            shiny::selectInput(
              "pgr_id",
              label = init_lbl$pgr_compound,
              choices = pgr_choices,
              selected = pgr_choices[[1L]]
            ),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::numericInput("pgr_val", init_lbl$pgr_value, value = 1, min = 0.001, step = 0.5)
              ),
              shiny::column(
                6,
                shiny::selectInput(
                  "pgr_unit",
                  label = init_lbl$pgr_unit,
                  choices = c("mg/L", "uM", "mM"),
                  selected = "mg/L"
                )
              )
            ),
            shiny::checkboxInput("pgr_include", init_lbl$pgr_add, value = TRUE),
            shiny::hr(),
            shiny::uiOutput("stock_sec_hdr_ui"),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::numericInput("sf_macro", init_lbl$stock_macro, value = 10, min = 1, step = 5),
                shiny::numericInput("sf_micro", init_lbl$stock_micro, value = 100, min = 1, step = 10)
              ),
              shiny::column(
                6,
                shiny::numericInput("sf_iron", init_lbl$stock_iron, value = 100, min = 1, step = 10),
                shiny::numericInput("sf_vitamin", init_lbl$stock_vitamin, value = 100, min = 1, step = 10)
              )
            ),
            shiny::numericInput("stock_vol_ml", init_lbl$stock_vol, value = 1000, min = 50, step = 100),
            shiny::checkboxInput("split_incompat", init_lbl$split_incompat, value = TRUE),
            shiny::hr(),
            shiny::uiOutput("dl_buttons_ui")
          ),
          shiny::mainPanel(
            width = 8,
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("warnings_hdr_ui"),
              shiny::uiOutput("stock_warnings_ui")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("pgr_conv_hdr_ui"),
              shiny::tableOutput("pgr_conv_table")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("bottles_hdr_ui"),
              shiny::tableOutput("stock_bottles_table")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("post_hdr_ui"),
              shiny::tableOutput("stock_post_table")
            ),
            shiny::div(
              class = "tc-card",
              shiny::uiOutput("weighing_hdr_ui"),
              shiny::tableOutput("stock_weighing_table")
            )
          )
        )
      ),
      shiny::tabPanel(
        title = shiny::uiOutput("tab_methods_title", inline = TRUE),
        value = "methods",
        shiny::uiOutput("hint_methods_ui"),
        shiny::sidebarLayout(
          shiny::sidebarPanel(
            width = 4,
            shiny::selectInput(
              "methods_src",
              label = init_lbl$methods_source,
              choices = stats::setNames(
                c("recipe", "stock", "lp"),
                c(init_lbl$src_recipe, init_lbl$src_stock, init_lbl$src_lp)
              ),
              selected = "recipe"
            ),
            shiny::numericInput(
              "methods_digits",
              label = init_lbl$methods_digits,
              value = 2, min = 0, max = 6, step = 1
            ),
            shiny::hr(),
            shiny::uiOutput("methods_actions_ui")
          ),
          shiny::mainPanel(
            width = 8,
            shiny::verbatimTextOutput("methods_text_out")
          )
        )
      )
    )
  )

  server <- function(input, output, session) {
    cur_lang <- shiny::reactive({
      if (is.null(input$app_lang)) "en" else input$app_lang
    })
    lbl <- shiny::reactive({
      .tc_app_labels(cur_lang())
    })

    output$app_title_ui <- shiny::renderUI({
      l <- lbl()
      shiny::tagList(
        shiny::tags$h2(l$title),
        shiny::tags$p(l$subtitle)
      )
    })

    output$tab_basal_title <- shiny::renderUI(lbl()$tab_basal)
    output$tab_lp_title <- shiny::renderUI(lbl()$tab_lp)
    output$tab_stock_title <- shiny::renderUI(lbl()$tab_stock)
    output$tab_methods_title <- shiny::renderUI(lbl()$tab_methods)

    output$hint_basal_ui <- shiny::renderUI(shiny::div(class = "tc-hint", lbl()$hint_basal))
    output$hint_lp_ui <- shiny::renderUI(shiny::div(class = "tc-hint", lbl()$hint_lp))
    output$hint_stock_ui <- shiny::renderUI(shiny::div(class = "tc-hint", lbl()$hint_stock))
    output$hint_methods_ui <- shiny::renderUI(shiny::div(class = "tc-hint", lbl()$hint_methods))

    output$hydrates_hdr_ui <- shiny::renderUI(shiny::div(class = "tc-sec-lbl", lbl()$hydrates_hdr))
    output$lp_preset_hdr_ui <- shiny::renderUI(shiny::div(class = "tc-sec-lbl", lbl()$lp_preset_hdr))
    output$lp_targets_hdr_ui <- shiny::renderUI(shiny::div(class = "tc-sec-lbl", lbl()$lp_targets_hdr))
    output$pgr_sec_hdr_ui <- shiny::renderUI(shiny::div(class = "tc-sec-lbl", lbl()$pgr_sec_hdr))
    output$stock_sec_hdr_ui <- shiny::renderUI(shiny::div(class = "tc-sec-lbl", lbl()$stock_sec_hdr))

    output$dl_buttons_ui <- shiny::renderUI({
      l <- lbl()
      shiny::div(
        class = "tc-btn-row",
        shiny::downloadButton("dl_bench_md", l$dl_md, class = "btn-primary btn-sm"),
        shiny::downloadButton("dl_bench_csv", l$dl_csv, class = "btn-default btn-sm")
      )
    })

    output$methods_actions_ui <- shiny::renderUI({
      l <- lbl()
      js_call <- sprintf("tcCopyMethods('tc_copy_btn', '%s');", l$copied_msg)
      shiny::div(
        class = "tc-btn-row",
        shiny::tags$button(
          id = "tc_copy_btn",
          type = "button",
          class = "btn btn-primary btn-sm",
          onclick = js_call,
          l$copy_btn
        ),
        shiny::downloadButton("dl_methods_txt", l$dl_methods, class = "btn-default btn-sm")
      )
    })

    output$ion_table_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$ion_table_hdr))
    output$lp_salts_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$lp_salts_hdr))
    output$lp_fit_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$lp_fit_hdr))
    output$pgr_conv_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$pgr_conv_hdr))
    output$bottles_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$bottles_hdr))
    output$weighing_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$weighing_hdr))
    output$post_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$post_hdr))
    output$warnings_hdr_ui <- shiny::renderUI(shiny::h4(lbl()$warnings_hdr))

    # Update all static widget labels/choices in-place on language change without DOM rebuild.
    shiny::observeEvent(input$app_lang, {
      lng <- cur_lang()
      l <- lbl()

      cur_base <- shiny::isolate(if (is.null(input$basal_base)) "MS" else input$basal_base)
      shiny::updateSelectInput(
        session, "basal_base",
        label = l$basal_medium,
        choices = .tc_basal_choices(lng),
        selected = cur_base
      )
      shiny::updateNumericInput(session, "basal_strength", label = l$strength)
      shiny::updateNumericInput(session, "basal_volume", label = l$volume_l)
      shiny::updateNumericInput(session, "basal_sucrose", label = l$sucrose)
      cur_scope <- shiny::isolate(if (is.null(input$basal_plot_scope)) "macro" else input$basal_plot_scope)
      shiny::updateRadioButtons(
        session, "basal_plot_scope",
        label = l$plot_scope,
        choices = stats::setNames(c("macro", "all"), c(l$scope_macro, l$scope_all)),
        selected = cur_scope,
        inline = TRUE
      )
      shiny::updateCheckboxInput(session, "swap_ca", label = l$swap_ca)
      shiny::updateCheckboxInput(session, "swap_mg", label = l$swap_mg)

      shiny::updateActionButton(session, "lp_load_basal", label = l$lp_load_btn)
      cur_mode <- shiny::isolate(if (is.null(input$lp_mode)) "exact" else input$lp_mode)
      shiny::updateSelectInput(
        session, "lp_mode",
        label = l$lp_mode,
        choices = .tc_lp_mode_choices(lng),
        selected = cur_mode
      )
      cur_bal <- shiny::isolate(if (is.null(input$lp_balance)) "none" else input$lp_balance)
      shiny::updateSelectInput(
        session, "lp_balance",
        label = l$lp_balance,
        choices = .tc_lp_balance_choices(lng),
        selected = cur_bal
      )
      cur_obj <- shiny::isolate(if (is.null(input$lp_objective)) "min_mass" else input$lp_objective)
      shiny::updateSelectInput(
        session, "lp_objective",
        label = l$lp_objective,
        choices = .tc_lp_obj_choices(lng),
        selected = cur_obj
      )

      shiny::updateSelectInput(session, "pgr_id", label = l$pgr_compound)
      shiny::updateNumericInput(session, "pgr_val", label = l$pgr_value)
      shiny::updateSelectInput(session, "pgr_unit", label = l$pgr_unit)
      shiny::updateCheckboxInput(session, "pgr_include", label = l$pgr_add)
      shiny::updateNumericInput(session, "sf_macro", label = l$stock_macro)
      shiny::updateNumericInput(session, "sf_iron", label = l$stock_iron)
      shiny::updateNumericInput(session, "sf_micro", label = l$stock_micro)
      shiny::updateNumericInput(session, "sf_vitamin", label = l$stock_vitamin)
      shiny::updateNumericInput(session, "stock_vol_ml", label = l$stock_vol)
      shiny::updateCheckboxInput(session, "split_incompat", label = l$split_incompat)

      cur_src <- shiny::isolate(if (is.null(input$methods_src)) "recipe" else input$methods_src)
      shiny::updateSelectInput(
        session, "methods_src",
        label = l$methods_source,
        choices = stats::setNames(
          c("recipe", "stock", "lp"),
          c(l$src_recipe, l$src_stock, l$src_lp)
        ),
        selected = cur_src
      )
      shiny::updateNumericInput(session, "methods_digits", label = l$methods_digits)
    })

    # One-click loader: copy macro-only ion profile of active basal recipe into LP target boxes.
    shiny::observeEvent(input$lp_load_basal, {
      prof <- salt_to_ions(active_recipe(), include_micro_counterions = FALSE)
      ion_vals <- stats::setNames(prof$ions$concentration_mM, prof$ions$ion)
      for (ion in .tc_macro_ions()) {
        shiny::updateNumericInput(
          session,
          inputId = paste0("lp_", ion),
          value = round(unname(ion_vals[[ion]]), 4)
        )
      }
    })

    active_recipe <- shiny::reactive({
      base_id <- if (is.null(input$basal_base)) "MS" else input$basal_base
      str_val <- .tc_safe_num(input$basal_strength, 1, allow_zero = FALSE)
      vol_val <- .tc_safe_num(input$basal_volume, 1, allow_zero = FALSE)
      suc_val <- .tc_safe_num(input$basal_sucrose, 30, allow_zero = TRUE)

      base_salts <- .tc_media$component_id[.tc_media$medium_id == base_id]
      swaps <- character()
      if (isTRUE(input$swap_mn) && "MnSO4_4H2O" %in% base_salts) {
        swaps <- c(swaps, MnSO4_4H2O = "MnSO4_H2O")
      }
      if (isTRUE(input$swap_ca) && "CaCl2_2H2O" %in% base_salts) {
        swaps <- c(swaps, CaCl2_2H2O = "CaCl2_anhydrous")
      }
      if (isTRUE(input$swap_mg) && "MgSO4_7H2O" %in% base_salts) {
        swaps <- c(swaps, MgSO4_7H2O = "MgSO4_anhydrous")
      }
      if (length(swaps) == 0L) swaps <- NULL

      pgr_df <- NULL
      pgr_val_clean <- .tc_safe_num(input$pgr_val, NA_real_, allow_zero = FALSE)
      if (isTRUE(input$pgr_include) && !is.null(input$pgr_id) &&
          is.finite(pgr_val_clean)) {
        pgr_df <- data.frame(
          compound_id = input$pgr_id,
          value = pgr_val_clean,
          unit = if (is.null(input$pgr_unit)) "mg/L" else input$pgr_unit,
          stringsAsFactors = FALSE
        )
      }

      suppressMessages(
        medium_recipe(
          base = base_id,
          volume_l = vol_val,
          strength = str_val,
          hydrates = swaps,
          pgrs = pgr_df,
          sucrose_g_l = suc_val
        )
      )
    })

    active_profile <- shiny::reactive({
      salt_to_ions(active_recipe(), include_micro_counterions = TRUE)
    })

    output$active_ctx_bar <- shiny::renderUI({
      rec <- active_recipe()
      l <- lbl()
      pgr_rows <- rec$components[rec$components$component_group == "pgr", , drop = FALSE]
      pgr_txt <- if (nrow(pgr_rows) > 0L) {
        sprintf("%s (%.2f mg/L)", pgr_rows$component_id[[1L]], pgr_rows$mg_per_l[[1L]])
      } else {
        l$ctx_no_pgr
      }
      suc_txt <- if (is.null(rec$sucrose_g_l)) "0 g/L" else sprintf("%.1f g/L", rec$sucrose_g_l)
      n_sw <- nrow(rec$hydrate_swaps)
      shiny::div(
        class = "tc-ctx-bar",
        shiny::tags$strong(l$active_ctx_prefix), " ",
        sprintf(
          "%s %.2gx | %.2f L | %s %s | %s | %d %s",
          rec$base, rec$strength, rec$volume_l,
          l$sucrose, suc_txt, pgr_txt, n_sw, l$ctx_swaps
        )
      )
    })

    output$hydrate_status_ui <- shiny::renderUI({
      l <- lbl()
      rec <- active_recipe()
      base_salts <- .tc_media$component_id[.tc_media$medium_id == rec$base]
      skipped <- character()
      if (isTRUE(input$swap_mn) && !"MnSO4_4H2O" %in% base_salts) skipped <- c(skipped, "MnSO4.4H2O")
      if (isTRUE(input$swap_ca) && !"CaCl2_2H2O" %in% base_salts) skipped <- c(skipped, "CaCl2.2H2O")
      if (isTRUE(input$swap_mg) && !"MgSO4_7H2O" %in% base_salts) skipped <- c(skipped, "MgSO4.7H2O")

      lines <- character()
      if (nrow(rec$hydrate_swaps) > 0L) {
        sw <- vapply(seq_len(nrow(rec$hydrate_swaps)), function(i) {
          sprintf(
            "%s (%.1f -> %.1f mg/L)",
            rec$hydrate_swaps$to_salt[[i]],
            rec$hydrate_swaps$old_mg_per_l[[i]],
            rec$hydrate_swaps$new_mg_per_l[[i]]
          )
        }, character(1))
        lines <- c(lines, paste(l$hyd_applied, paste(sw, collapse = "; ")))
      }
      if (length(skipped) > 0L) {
        lines <- c(lines, paste(l$hyd_na, paste(skipped, collapse = ", ")))
      }
      if (length(lines) == 0L) {
        lines <- l$hyd_none
      }
      shiny::div(class = "tc-hyd-note", paste(lines, collapse = " | "))
    })

    output$basal_kpi_ui <- shiny::renderUI({
      l <- lbl()
      prof <- active_profile()
      m <- prof$summary_metrics
      no3 <- prof$ions$concentration_mM[match("NO3", prof$ions$ion)]
      nh4 <- prof$ions$concentration_mM[match("NH4", prof$ions$ion)]
      ratio_val <- if (is.finite(nh4) && nh4 > 0 && is.finite(no3) && no3 > 0) {
        sprintf("%.2f : 1", no3 / nh4)
      } else {
        .tc_format_n_ratio_short(no3, nh4, 2L)
      }
      tot_osm <- if (is.na(m$total_ideal_osmolarity_mOsm_l)) {
        sprintf("%.1f mOsm/L", m$ionic_osmolarity_mOsm_l)
      } else {
        sprintf("%.1f mOsm/L", m$total_ideal_osmolarity_mOsm_l)
      }
      shiny::div(
        class = "tc-kpi-row",
        shiny::div(
          class = "tc-kpi",
          shiny::div(class = "tc-kpi-lbl", l$kpi_total_n),
          shiny::div(class = "tc-kpi-val", sprintf("%.2f mM", m$total_N_mM)),
          shiny::div(class = "tc-kpi-sub", sprintf("NO3- %.1f | NH4+ %.1f", no3, nh4))
        ),
        shiny::div(
          class = "tc-kpi",
          shiny::div(class = "tc-kpi-lbl", l$kpi_n_ratio),
          shiny::div(class = "tc-kpi-val", ratio_val),
          shiny::div(class = "tc-kpi-sub", sprintf("%s (molar)", prof$source))
        ),
        shiny::div(
          class = "tc-kpi",
          shiny::div(class = "tc-kpi-lbl", l$kpi_ionic_str),
          shiny::div(class = "tc-kpi-val", sprintf("%.2f mM", m$ionic_strength_mM)),
          shiny::div(class = "tc-kpi-sub", sprintf("%.4f M", m$ionic_strength_M))
        ),
        shiny::div(
          class = "tc-kpi",
          shiny::div(class = "tc-kpi-lbl", l$kpi_osm),
          shiny::div(class = "tc-kpi-val", tot_osm),
          shiny::div(class = "tc-kpi-sub", sprintf("%s %.1f mOsm/L", l$kpi_osm_sub, m$ionic_osmolarity_mOsm_l))
        )
      )
    })

    output$basal_plot <- shiny::renderPlot({
      scope <- if (is.null(input$basal_plot_scope)) "macro" else input$basal_plot_scope
      p <- plot(active_profile(), include = scope, engine = "auto")
      if (inherits(p, "ggplot")) {
        print(p)
      }
    })

    output$basal_ion_table <- shiny::renderTable({
      lng <- cur_lang()
      df <- active_profile()$ions
      out <- data.frame(
        ion = df$ion,
        cat = .tc_pretty_ion_cat(df$category, lng),
        tot = df$concentration_mM,
        mac = df$macro_only_mM,
        el = df$mg_per_l_element,
        stringsAsFactors = FALSE
      )
      names(out) <- if (identical(lng, "tr")) {
        c("\u0130yon", "Grup", "Toplam (mM)", "Makro (mM)", "Element (mg/L)")
      } else {
        c("Ion", "Group", "Total (mM)", "Macro only (mM)", "Element (mg/L)")
      }
      out
    }, digits = 3, striped = TRUE, hover = TRUE, width = "100%")

    lp_target_vec <- shiny::reactive({
      vals <- c(
        NO3 = .tc_safe_num(input$lp_NO3, 0, allow_zero = TRUE),
        NH4 = .tc_safe_num(input$lp_NH4, 0, allow_zero = TRUE),
        K = .tc_safe_num(input$lp_K, 0, allow_zero = TRUE),
        Ca = .tc_safe_num(input$lp_Ca, 0, allow_zero = TRUE),
        Mg = .tc_safe_num(input$lp_Mg, 0, allow_zero = TRUE),
        SO4 = .tc_safe_num(input$lp_SO4, 0, allow_zero = TRUE),
        H2PO4 = .tc_safe_num(input$lp_H2PO4, 0, allow_zero = TRUE),
        Cl = .tc_safe_num(input$lp_Cl, 0, allow_zero = TRUE),
        Na = .tc_safe_num(input$lp_Na, 0, allow_zero = TRUE)
      )
      if (!any(vals > 0)) {
        vals[["K"]] <- 1
        vals[["NO3"]] <- 1
      }
      vals
    })

    output$lp_charge_badge_ui <- shiny::renderUI({
      l <- lbl()
      vals <- lp_target_vec()
      z <- .tc_ion_charges()[names(vals)]
      dq <- sum(z * vals)
      if (abs(dq) <= 1e-4) {
        return(shiny::div(class = "tc-alert-ok", style = "margin-bottom: 10px;", l$lp_charge_ok))
      }
      msg <- if (dq > 0) sprintf(l$lp_charge_cat, dq) else sprintf(l$lp_charge_an, dq)
      shiny::div(class = "tc-alert-warn", style = "margin-bottom: 10px;", msg)
    })

    active_lp <- shiny::reactive({
      suppressWarnings(
        solve_ion_recipe(
          target_ions = lp_target_vec(),
          mode = if (is.null(input$lp_mode)) "exact" else input$lp_mode,
          balance_charge = if (is.null(input$lp_balance)) "none" else input$lp_balance,
          objective = if (is.null(input$lp_objective)) "min_mass" else input$lp_objective
        )
      )
    })

    output$lp_kpi_ui <- shiny::renderUI({
      l <- lbl()
      sol <- active_lp()
      d <- sol$diagnostics
      status_cls <- if (identical(sol$status, "exact")) {
        "tc-kpi"
      } else if (identical(sol$status, "approximate")) {
        "tc-kpi tc-kpi-warn"
      } else {
        "tc-kpi tc-kpi-err"
      }
      max_res_txt <- if (is.na(d$max_abs_residual_mM)) {
        "NA"
      } else {
        sprintf("%.2e mM", d$max_abs_residual_mM)
      }
      mode_sub <- if (identical(cur_lang(), "tr")) {
        sprintf("Mod: %s | Denge: %s", sol$mode, sol$balance_charge)
      } else {
        sprintf("Mode: %s | Balance: %s", sol$mode, sol$balance_charge)
      }
      shiny::div(
        class = "tc-kpi-row",
        shiny::div(
          class = status_cls,
          shiny::div(class = "tc-kpi-lbl", l$kpi_lp_status),
          shiny::div(class = "tc-kpi-val", toupper(sol$status)),
          shiny::div(class = "tc-kpi-sub", mode_sub)
        ),
        shiny::div(
          class = "tc-kpi",
          shiny::div(class = "tc-kpi-lbl", l$kpi_lp_salts),
          shiny::div(class = "tc-kpi-val", sprintf("%d | %.1f mg/L", nrow(sol$salts), d$total_salt_mg_l)),
          shiny::div(class = "tc-kpi-sub", sprintf("%.2f mmol/L", d$total_salt_mmol_l))
        ),
        shiny::div(
          class = "tc-kpi",
          shiny::div(class = "tc-kpi-lbl", l$kpi_lp_res),
          shiny::div(class = "tc-kpi-val", max_res_txt),
          shiny::div(
            class = "tc-kpi-sub",
            if (is.na(d$l1_residual_mM)) "L1: NA" else sprintf("L1: %.3f mM", d$l1_residual_mM)
          )
        )
      )
    })

    output$lp_infeas_alert_ui <- shiny::renderUI({
      sol <- active_lp()
      if (!identical(sol$status, "infeasible")) {
        return(NULL)
      }
      shiny::div(
        class = "tc-alert-err",
        style = "margin-bottom: 12px;",
        lbl()$lp_infeas_tip
      )
    })

    output$lp_plot <- shiny::renderPlot({
      p <- plot(active_lp(), engine = "auto")
      if (inherits(p, "ggplot")) {
        print(p)
      }
    })

    output$lp_salts_table <- shiny::renderTable({
      lng <- cur_lang()
      s <- active_lp()$salts
      if (nrow(s) == 0L) {
        return(data.frame(Status = lbl()$no_salts_lp, stringsAsFactors = FALSE))
      }
      out <- s[, c("salt_id", "formula", "mg_per_l", "mmol_per_l", "mw_g_mol"), drop = FALSE]
      names(out) <- if (identical(lng, "tr")) {
        c("Tuz ID", "Form\u00fcl", "K\u00fctle (mg/L)", "Mol (mmol/L)", "MA (g/mol)")
      } else {
        c("Salt ID", "Formula", "Mass (mg/L)", "Moles (mmol/L)", "MW (g/mol)")
      }
      out
    }, digits = 3, striped = TRUE, hover = TRUE, width = "100%")

    output$lp_fit_table <- shiny::renderTable({
      lng <- cur_lang()
      f <- active_lp()$ion_fit
      out <- f[, c("ion", "target_balanced_mM", "achieved_mM", "residual_mM"), drop = FALSE]
      names(out) <- if (identical(lng, "tr")) {
        c("\u0130yon", "Hedef (mM)", "Elde Edilen (mM)", "Art\u0131k (mM)")
      } else {
        c("Ion", "Target (mM)", "Achieved (mM)", "Residual (mM)")
      }
      out
    }, digits = 4, striped = TRUE, hover = TRUE, width = "100%")

    active_pgr_conv <- shiny::reactive({
      cid <- if (is.null(input$pgr_id)) pgr_choices[[1L]] else input$pgr_id
      val <- .tc_safe_num(input$pgr_val, 1, allow_zero = TRUE)
      unit <- if (is.null(input$pgr_unit)) "mg/L" else input$pgr_unit
      to_unit <- if (identical(unit, "mg/L")) "uM" else "mg/L"
      vol_ml <- .tc_safe_num(input$basal_volume, 1, allow_zero = FALSE) * 1000
      pgr_convert(
        compound = cid,
        value = val,
        from = unit,
        to = to_unit,
        stock_conc = 1,
        stock_unit = "mg/mL",
        target_volume_ml = vol_ml
      )
    })

    output$pgr_conv_table <- shiny::renderTable({
      lng <- cur_lang()
      conv <- active_pgr_conv()
      out <- data.frame(
        mg_l = conv$table$mg_per_l,
        um = conv$table$uM,
        mm = conv$table$mM,
        pip = conv$table$pipet_ul,
        mw = conv$mw_g_mol,
        steril = .tc_pretty_steril(conv$sterilization, lng),
        solv = .tc_pretty_solvent(conv$default_solvent, lng),
        stringsAsFactors = FALSE
      )
      names(out) <- if (identical(lng, "tr")) {
        c("mg/L", "uM", "mM", "Pipet (uL)", "MA (g/mol)", "Sterilizasyon", "\u00c7\u00f6z\u00fcc\u00fc")
      } else {
        c("mg/L", "uM", "mM", "Pipet (uL)", "MW (g/mol)", "Sterilization", "Solvent")
      }
      out
    }, digits = 3, striped = TRUE, hover = TRUE, width = "100%")

    active_plan <- shiny::reactive({
      sf <- c(
        macro = .tc_safe_num(input$sf_macro, 10, allow_zero = FALSE),
        iron = .tc_safe_num(input$sf_iron, 100, allow_zero = FALSE),
        micro = .tc_safe_num(input$sf_micro, 100, allow_zero = FALSE),
        vitamin = .tc_safe_num(input$sf_vitamin, 100, allow_zero = FALSE)
      )
      svol <- .tc_safe_num(input$stock_vol_ml, 1000, allow_zero = FALSE)
      suppressWarnings(
        stock_plan(
          recipe = active_recipe(),
          stock_factors = sf,
          stock_volume_ml = svol,
          split_incompatible = isTRUE(input$split_incompat)
        )
      )
    })

    output$stock_warnings_ui <- shiny::renderUI({
      w <- active_plan()$warnings
      if (length(w) == 0L) {
        return(shiny::div(class = "tc-alert-ok", lbl()$no_warnings))
      }
      shiny::div(
        class = "tc-alert-warn",
        shiny::tags$ul(
          style = "margin: 0; padding-left: 18px;",
          lapply(w, shiny::tags$li)
        )
      )
    })

    output$stock_bottles_table <- shiny::renderTable({
      lng <- cur_lang()
      b <- active_plan()$bottles
      out <- data.frame(
        bottle = b$label,
        fac = b$stock_factor_x,
        aliq = b$aliquot_ml_for_recipe,
        stor = b$storage,
        ok = ifelse(b$solubility_ok, "OK", "EXCEEDS"),
        stringsAsFactors = FALSE
      )
      names(out) <- if (identical(lng, "tr")) {
        c("Stok \u015ei\u015fesi", "Fakt\u00f6r (x)", "Alikot (mL)", "Saklama", "\u00c7\u00f6z\u00fcn\u00fcrl\u00fck")
      } else {
        c("Stock Bottle", "Factor (x)", "Aliquot (mL)", "Storage", "Solubility")
      }
      out
    }, digits = 2, striped = TRUE, hover = TRUE, width = "100%")

    output$stock_weighing_table <- shiny::renderTable({
      lng <- cur_lang()
      w <- active_plan()$weighing_table
      out <- data.frame(
        bottle = w$bottle_id,
        comp = w$formula_or_name,
        weigh_g = w$weigh_g_for_stock,
        weigh_mg = w$weigh_mg_for_stock,
        pct = w$pct_of_solubility,
        status = w$solubility_status,
        stringsAsFactors = FALSE
      )
      names(out) <- if (identical(lng, "tr")) {
        c("\u015ei\u015fe", "Bile\u015fen", "Tart\u0131m (g)", "Tart\u0131m (mg)", "% \u00c7\u00f6z\u00fcn\u00fcrl\u00fck", "Durum")
      } else {
        c("Bottle", "Component", "Weigh (g)", "Weigh (mg)", "% Solubility", "Status")
      }
      out
    }, digits = 3, striped = TRUE, hover = TRUE, width = "100%")

    output$stock_post_table <- shiny::renderTable({
      lng <- cur_lang()
      pa <- active_plan()$post_autoclave
      if (nrow(pa) == 0L) {
        return(data.frame(Note = lbl()$no_post, stringsAsFactors = FALSE))
      }
      out <- data.frame(
        comp = pa$common_name,
        steril = .tc_pretty_steril(pa$sterilization, lng),
        mg = pa$mg_for_recipe,
        ul = pa$aliquot_ul_for_recipe,
        solv = .tc_pretty_solvent(pa$default_solvent, lng),
        stringsAsFactors = FALSE
      )
      names(out) <- if (identical(lng, "tr")) {
        c("Bile\u015fen", "Sterilizasyon", "K\u00fctle (mg)", "Pipet (uL)", "\u00c7\u00f6z\u00fcc\u00fc")
      } else {
        c("Component", "Sterilization", "Mass (mg)", "Pipet (uL)", "Solvent")
      }
      out
    }, digits = 2, striped = TRUE, hover = TRUE, width = "100%")

    output$dl_bench_md <- shiny::downloadHandler(
      filename = function() {
        paste0("tcmedium_bench_sheet_", active_plan()$recipe_base, ".md")
      },
      content = function(file) {
        txt <- export_bench_sheet(active_plan(), format = "markdown", include_notes = TRUE)
        writeLines(txt, con = file)
      }
    )

    output$dl_bench_csv <- shiny::downloadHandler(
      filename = function() {
        paste0("tcmedium_bench_sheet_", active_plan()$recipe_base, ".csv")
      },
      content = function(file) {
        txt <- export_bench_sheet(active_plan(), format = "csv", include_notes = TRUE)
        writeLines(txt, con = file)
      }
    )

    active_methods_text <- shiny::reactive({
      src <- if (is.null(input$methods_src)) "recipe" else input$methods_src
      lng <- cur_lang()
      dig_raw <- .tc_safe_num(input$methods_digits, 2, allow_zero = TRUE)
      dig <- as.integer(max(0, min(6, floor(dig_raw))))
      obj <- switch(
        src,
        "recipe" = active_recipe(),
        "stock" = active_plan(),
        "lp" = active_lp(),
        active_recipe()
      )
      generate_methods_text(obj, lang = lng, digits = dig)
    })

    output$methods_text_out <- shiny::renderText({
      active_methods_text()
    })

    output$dl_methods_txt <- shiny::downloadHandler(
      filename = function() {
        src <- if (is.null(input$methods_src)) "recipe" else input$methods_src
        paste0("tcmedium_methods_", src, "_", cur_lang(), ".txt")
      },
      content = function(file) {
        writeLines(active_methods_text(), con = file)
      }
    )
  }

  shiny::shinyApp(ui = ui, server = server)
}

#' Launch the interactive tcmedium Shiny application
#'
#' @description
#' Launches a lightweight, bilingual (English/Turkish) \pkg{shiny} application
#' covering basal media and molar-invariant hydrate substitutions, inverse LP
#' formulation, PGR unit conversion and precipitation-safe stock planning with
#' bench-sheet downloads, and copy-ready Materials and Methods text generation.
#'
#' @param launch.browser Logical. Passed to \code{\link[shiny]{runApp}} to
#'   control whether the system web browser is opened automatically (defaults
#'   to \code{interactive()}).
#' @param ... Additional arguments forwarded to \code{\link[shiny]{runApp}}.
#'
#' @return Runs the \pkg{shiny} application (returns the value from
#'   \code{\link[shiny]{runApp}}).
#'
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#'
#' @export
run_app <- function(launch.browser = interactive(), ...) {
  check_flag(launch.browser, "launch.browser")
  app <- .tc_create_shiny_app()
  shiny::runApp(app, launch.browser = launch.browser, ...)
}
